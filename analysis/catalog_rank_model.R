# A diner's complete Set A ranking anchors their latent preferences. Individual
# Set B ratings can then move those preferences away from the ranking-based fit.
rank_mf_features = function(ranks) {
  people = sort(unique(ranks$respondent_row))
  dishes = sort(unique(ranks$item_id))
  positions = matrix(NA_real_, length(people), length(dishes),
                     dimnames = list(people, dishes))
  positions[cbind(match(ranks$respondent_row, people), match(ranks$item_id, dishes))] = ranks$rank
  stopifnot(!anyNA(positions), ncol(positions) == 10L)
  (5.5 - positions) / sqrt(8.25)
}

# Each respondent has their own intercept and factors. Only the factors are
# pulled towards the Set A prediction; the intercept is shrunk towards zero.
rank_mf_people = function(item_design, item, residual, person, prior, penalty) {
  rows = split(seq_along(item), factor(person, levels = seq_len(nrow(prior))))
  result = cbind(0, prior)
  for (u in which(lengths(rows) > 0L)) {
    idx = rows[[u]]
    design = item_design[item[idx], , drop = FALSE]
    rhs = crossprod(design, residual[idx])
    rhs[-1] = rhs[-1] + penalty[2, 2] * prior[u, ]
    result[u, ] = solve(crossprod(design) + penalty, rhs)
  }
  result
}

fit_rank_mf = function(data, ranks, k = 8L, lam_b = 2, lam_f = 20,
                       lam_rank = 100, n_iter = 20L) {
  people = sort(unique(data$respondent_row))
  person = match(data$respondent_row, people)
  item = as.integer(data$item_id) + 1L
  stopifnot(all(item %in% 1:100), all(data$rating %in% 0:4), k >= 1L,
            lam_b > 0, lam_f > 0, lam_rank > 0, n_iter >= 1L)
  features = rank_mf_features(ranks)
  train_ranks = features[as.character(people), , drop = FALSE]
  rank_center = colMeans(train_ranks)
  train_ranks = sweep(train_ranks, 2, rank_center)
  # The design and ridge penalty are fixed across all ALS updates.
  rank_projection = solve(crossprod(train_ranks) + diag(lam_rank, ncol(train_ranks)),
                          t(train_ranks))
  rank_map = matrix(0, ncol(train_ranks), k)
  direct = as.matrix(data[c("exact_rank", "family_rank")])
  # Initial rank slopes are estimated after removing dish-specific means.
  centered = apply(direct, 2, function(x) x - ave(x, item, FUN = mean))
  beta = qr.solve(centered, data$rating - ave(data$rating, item, FUN = mean))
  direct_gram = crossprod(direct)

  global_mean = mean(data$rating)
  item_bias = numeric(100L)
  # Use the published ALS initialization without changing the caller's RNG.
  old_seed = .GlobalEnv$.Random.seed
  on.exit({
    if (is.null(old_seed)) rm(".Random.seed", envir = .GlobalEnv)
    else assign(".Random.seed", old_seed, envir = .GlobalEnv)
  })
  set.seed(8105)
  invisible(rnorm(length(people) * k, sd = 0.1))
  item_factors = matrix(rnorm(100L * k, sd = 0.1), nrow = 100L)
  rows = split(seq_along(item), factor(item, levels = 1:100))
  item_factors[lengths(rows) == 0L, ] = 0
  penalty = diag(c(lam_b, rep(lam_f, k)))
  for (iter in seq_len(n_iter)) {
    residual = as.vector(data$rating - global_mean - direct %*% beta)
    users = rank_mf_people(cbind(1, item_factors), item, residual - item_bias[item],
                           person, train_ranks %*% rank_map, penalty)
    user_factors = users[, -1, drop = FALSE]
    rank_map = rank_projection %*% user_factors
    user_design = cbind(1, user_factors)
    target = residual - users[person, 1]
    for (j in which(lengths(rows) > 0L)) {
      idx = rows[[j]]
      design = user_design[person[idx], , drop = FALSE]
      coef = solve(crossprod(design) + penalty, crossprod(design, target[idx]))
      item_bias[j] = coef[1]
      item_factors[j, ] = coef[-1]
    }
    interaction = rowSums(user_factors[person, , drop = FALSE] *
                            item_factors[item, , drop = FALSE])
    target = data$rating - global_mean - users[person, 1] - item_bias[item] - interaction
    beta = solve(direct_gram, crossprod(direct, target))
  }
  list(mu = global_mean, b_i = item_bias, Q = item_factors, beta = beta,
       rank_features = features, rank_center = rank_center, rank_map = rank_map,
       penalty = penalty)
}

predict_rank_mf = function(model, visible, targets) {
  if (!nrow(targets)) return(numeric())
  people = unique(targets$respondent_row)
  features = model$rank_features[as.character(people), , drop = FALSE]
  prior = sweep(features, 2, model$rank_center) %*% model$rank_map
  visible = visible[visible$respondent_row %in% people, , drop = FALSE]
  vi = as.integer(visible$item_id) + 1L
  rank_effect = function(data) {
    model$beta[1] * data$exact_rank + model$beta[2] * data$family_rank
  }
  item_design = cbind(1, model$Q)
  residual = visible$rating - model$mu - model$b_i[vi] - rank_effect(visible)
  users = rank_mf_people(item_design, vi, residual, match(visible$respondent_row, people),
                         prior, model$penalty)
  # Score within person to avoid two 500,000-row factor matrices for the catalog.
  ti = as.integer(targets$item_id) + 1L
  predictions = model$mu + model$b_i[ti] + rank_effect(targets)
  rows = split(seq_len(nrow(targets)), factor(match(targets$respondent_row, people),
                                              levels = seq_along(people)))
  for (u in seq_along(rows)) {
    idx = rows[[u]]
    predictions[idx] = predictions[idx] + item_design[ti[idx], , drop = FALSE] %*% users[u, ]
  }
  stopifnot(all(is.finite(predictions)))
  pmin(4, pmax(0, predictions))
}

# Compare the factor model with a regression given the same ten rankings.
# Each dish gets its own intercept and ten ridge slopes. The four original
# regression coefficients are shared across dishes and left unpenalized.
rank_ridge_penalties = c(10, 30, 100, 300, 1000, 3000)

fit_rank_ridge = function(data, ranks, lambda) {
  features = rank_mf_features(ranks)
  people = unique(data$respondent_row)
  center = colMeans(features[as.character(people), , drop = FALSE])
  features = cbind(intercept = 1, sweep(features, 2, center))
  predictors = c("other_mean", "group_mean", "exact_rank", "family_rank")
  common = as.matrix(data[predictors])
  responses = cbind(rating = data$rating, common)
  penalty = diag(c(0, rep(lambda, ncol(features) - 1L)))
  stopifnot(lambda > 0, all(data$rating %in% 0:4))

  # Eliminate the dish coefficients first so the shared regression is just
  # four by four. This gives the joint ridge solution at the specified lambda.
  rows = split(seq_len(nrow(data)), data$item_id)
  by_dish = lapply(rows, function(idx) {
    design = features[as.character(data$respondent_row[idx]), , drop = FALSE]
    response = responses[idx, , drop = FALSE]
    coef = solve(crossprod(design) + penalty, crossprod(design, response))
    list(coef = coef, cross = crossprod(common[idx, , drop = FALSE], response - design %*% coef))
  })
  pooled = Reduce(`+`, lapply(by_dish, function(dish) dish$cross))
  beta = solve(pooled[, predictors, drop = FALSE], pooled[, "rating"])
  dish_coef = vapply(by_dish, function(dish) {
    as.vector(dish$coef[, "rating"] - dish$coef[, predictors, drop = FALSE] %*% beta)
  }, numeric(ncol(features)))
  list(features = features, beta = beta, dish_coef = dish_coef, predictors = predictors)
}

predict_rank_ridge = function(model, targets) {
  common = as.matrix(targets[model$predictors])
  ranks = model$features[as.character(targets$respondent_row), , drop = FALSE]
  slopes = model$dish_coef[, as.character(targets$item_id), drop = FALSE]
  predictions = as.vector(common %*% model$beta) + rowSums(ranks * t(slopes))
  stopifnot(all(is.finite(predictions)))
  pmin(4, pmax(0, predictions))
}

# Use the same held-out diners as the probability challengers. Both the ridge
# penalty and the score-to-like calibration are chosen without their ratings.
catalog_crossfit_ridge_prob = function(train_data, ranks, validation, folds) {
  stopifnot(length(folds) == nrow(validation),
            all(vapply(split(folds, validation$respondent_row),
                       function(f) length(unique(f)) == 1L, logical(1))))
  scores = vapply(rank_ridge_penalties, function(lambda) {
    predict_rank_ridge(fit_rank_ridge(train_data, ranks, lambda), validation)
  }, numeric(nrow(validation)))
  outside = !validation$item_id %in% ranks$item_id
  probability = numeric(nrow(validation))
  for (fold in sort(unique(folds))) {
    held = folds == fold
    tune = !held & outside
    best = which.min(colMeans((scores[tune, , drop = FALSE] - validation$rating[tune])^2))
    cal = data.frame(like = validation$rating >= 3, score = scores[, best])
    fit = glm(like ~ score, family = binomial(), data = cal[!held, ])
    probability[held] = predict(fit, newdata = cal[held, ], type = "response")
  }
  probability
}
