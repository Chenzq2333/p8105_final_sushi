# Both challengers model the probability of rating a dish at least 3. The
# existing logistic model contributes a fixed logit offset. An earlier screen
# used validation dish Brier outside Set A: k in {2, 4, 8}, latent penalty in
# {3, 8} and rank-mapping penalty in {50, 200}. The dish-specific comparison
# screened numeric ranks or pair orders and penalties {8, 32, 128, 512}.
# This benchmark holds those choices fixed when evaluating three-dish baskets.

# One penalized logistic Newton step for each person's (or dish's) parameters.
catalog_logit_step = function(coef, prior, design, group, rows, offset, like, lambda) {
  probability = plogis(offset + rowSums(coef[group, , drop = FALSE] * design))
  weight = probability * (1 - probability)
  penalty = diag(lambda, ncol(coef))
  for (j in which(lengths(rows) > 0L)) {
    idx = rows[[j]]
    x = design[idx, , drop = FALSE]
    score = crossprod(x, like[idx] - probability[idx]) + lambda * (prior[j, ] - coef[j, ])
    information = crossprod(x, weight[idx] * x) + penalty
    coef[j, ] = coef[j, ] + solve(information, score)[, 1]
  }
  coef
}

fit_bernoulli_rank_mf = function(data, pair_features, offset) {
  k = 8L
  lambda = 8
  rank_penalty = 200
  people = sort(unique(data$respondent_row))
  item = as.integer(data$item_id) + 1L
  person = match(data$respondent_row, people)
  like = as.integer(data$rating >= 3)
  x = pair_features[as.character(people), , drop = FALSE]
  center = colMeans(x)
  x = sweep(x, 2, center)
  projection = solve(crossprod(x) + diag(rank_penalty, ncol(x)), t(x))
  by_person = split(seq_along(person), factor(person, levels = seq_along(people)))
  by_item = split(seq_along(item), factor(item, levels = 1:100))
  user = matrix(0, length(people), k)
  dish = withr::with_seed(8105L, matrix(rnorm(100L * k, sd = .15), nrow = 100L))
  zero = matrix(0, nrow(dish), k)
  dish[lengths(by_item) == 0L, ] = 0
  mapping = matrix(0, ncol(x), k)
  prior = x %*% mapping
  previous = Inf
  for (iteration in 1:60) {
    user = catalog_logit_step(user, prior, dish[item, , drop = FALSE], person,
                              by_person, offset, like, lambda)
    mapping = projection %*% user
    prior = x %*% mapping
    dish = catalog_logit_step(dish, zero, user[person, , drop = FALSE], item,
                              by_item, offset, like, lambda)
    eta = offset + rowSums(user[person, , drop = FALSE] * dish[item, , drop = FALSE])
    nll = sum(pmax(eta, 0) + log1p(exp(-abs(eta))) - like * eta)
    objective = nll + lambda / 2 * (sum((user - prior)^2) + sum(dish^2) +
                                      rank_penalty * sum(mapping^2))
    if (iteration > 5L && abs(previous - objective) < 3e-6 * max(1, abs(previous))) break
    previous = objective
  }
  list(dish = dish, mapping = mapping, center = center, lambda = lambda)
}

predict_bernoulli_rank_mf = function(model, pair_features, visible, targets,
                                     visible_offset, target_offset) {
  people = unique(targets$respondent_row)
  prior = sweep(pair_features[as.character(people), , drop = FALSE], 2, model$center) %*%
    model$mapping
  person = match(visible$respondent_row, people)
  stopifnot(!anyNA(person))
  rows = split(seq_along(person), factor(person, levels = seq_along(people)))
  x = model$dish[as.integer(visible$item_id) + 1L, , drop = FALSE]
  user = prior
  for (iteration in 1:12) {
    next_user = catalog_logit_step(user, prior, x, person, rows, visible_offset,
                                   as.integer(visible$rating >= 3), model$lambda)
    change = max(abs(next_user - user))
    user = next_user
    if (change < 1e-7) break
  }
  plogis(target_offset + rowSums(user[match(targets$respondent_row, people), , drop = FALSE] *
                                  model$dish[as.integer(targets$item_id) + 1L, , drop = FALSE]))
}

catalog_challengers = function(train_data, ranks, val_visible, val_data,
                               test_visible, test_data, selection) {
  fit = selection$fit
  rank_features = rank_mf_features(ranks)
  # rank_mf_features assigns larger values to dishes the diner ranks higher.
  pairs = combn(ncol(rank_features), 2)
  pair_features = 1 * (rank_features[, pairs[1, ]] > rank_features[, pairs[2, ]])
  training_people = as.character(sort(unique(train_data$respondent_row)))
  training_ranks = rank_features[training_people, , drop = FALSE]
  center = colMeans(training_ranks)
  scale = sqrt(colMeans(sweep(training_ranks, 2, center)^2))
  stopifnot(all(scale > 0))
  standardized = sweep(sweep(rank_features, 2, center), 2, scale, "/")
  offset = function(data) as.numeric(predict(fit$logistic, newdata = data, type = "link"))
  train_offset = offset(train_data)
  mf = fit_bernoulli_rank_mf(train_data, pair_features, train_offset)

  # Simpler comparison: each dish has its own ten ranking slopes, with the
  # same logistic offset and a ridge penalty of 128 on standardized features.
  design = standardized[as.character(train_data$respondent_row), , drop = FALSE]
  item = as.integer(train_data$item_id) + 1L
  rows = split(seq_along(item), factor(item, levels = 1:100))
  zero = matrix(0, 100L, ncol(design))
  slopes = zero
  for (iteration in 1:16) {
    next_slopes = catalog_logit_step(slopes, zero, design, item, rows, train_offset,
                                     as.integer(train_data$rating >= 3), 128)
    change = max(abs(next_slopes - slopes))
    slopes = next_slopes
    if (change < 1e-7) break
  }

  evaluate = function(split_name, visible, targets, rank_prob) {
    target_offset = offset(targets)
    logistic = plogis(target_offset)
    blend = catalog_blend(logistic, rank_prob, .5)
    bernoulli = predict_bernoulli_rank_mf(mf, pair_features, visible, targets,
                                          offset(visible), target_offset)
    # Fixed weights: 1/2 Bernoulli MF, 1/4 direct logistic, 1/4 calibrated rating MF.
    three_component = catalog_blend(blend, bernoulli, .5)
    preferences = standardized[as.character(targets$respondent_row), , drop = FALSE]
    dish_slopes = slopes[as.integer(targets$item_id) + 1L, , drop = FALSE]
    ridge = plogis(target_offset + rowSums(preferences * dish_slopes))
    predictions = list("Logistic" = logistic, "50% rank MF" = blend,
                       "Bernoulli rank MF" = bernoulli, "Dish-specific logistic ridge" = ridge,
                       "Three-component blend" = three_component)
    reference = catalog_basket_losses(targets, blend)
    imap_dfr(predictions, function(probability, model) {
      difference = catalog_basket_losses(targets, probability) - reference
      # Resample whole diners, keeping all ten overlapping triples together.
      interval = withr::with_seed(8111L, {
        means = replicate(2000, mean(sample(difference, replace = TRUE)))
        unname(quantile(means, c(.025, .975)))
      })
      bind_cols(tibble(split = split_name, model = model),
                catalog_probability_metrics(targets, probability, unique(ranks$item_id)),
                tibble(diff_vs_blend = mean(difference), lower = interval[1], upper = interval[2]))
    })
  }

  cv = selection$validation_scores
  stopifnot(identical(cv$respondent_row, val_data$respondent_row),
            identical(cv$item_id, val_data$item_id), !is.null(cv$crossfit_rank_prob))
  validation = evaluate("Validation", val_visible, val_data, cv$crossfit_rank_prob)
  test_score = predict_rank_mf(fit$rank_model, test_visible, test_data)
  test = evaluate("Test", test_visible, test_data, catalog_rank_prob(test_score, fit$config))
  bind_rows(validation, test)
}
