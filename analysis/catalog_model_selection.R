# The catalog needs a probability of a recorded like (rating 3 or 4).
# Compare the direct logistic fit with calibrated rank-informed MF and mixtures.
source("analysis/catalog_rank_model.R", local = TRUE)

fit_catalog_model = function(data, ranks, config) {
  logistic = glm(I(rating >= 3) ~ factor(item_id) + other_mean + group_mean +
                   family_rank + exact_rank, family = binomial(), data = data)
  stopifnot(logistic$converged)
  rank_model = fit_rank_mf(data, ranks, k = config$k, lam_b = config$lam_b,
                           lam_f = config$lam_f, lam_rank = config$lam_rank,
                           n_iter = config$n_iter)
  list(logistic = logistic, rank_model = rank_model, config = config)
}

catalog_logistic_prob = function(fit, targets) {
  # Limit the size of the model matrix for the 450,000 unrated pairs.
  p = numeric(nrow(targets))
  for (idx in split(seq_len(nrow(targets)), targets$item_id)) {
    p[idx] = predict(fit, newdata = targets[idx, ], type = "response")
  }
  p
}

catalog_blend = function(logistic, rank_prob, weight) {
  (1 - weight) * logistic + weight * rank_prob
}

catalog_rank_prob = function(score, config) {
  plogis(config$calibration_intercept + config$calibration_slope * score)
}

predict_catalog_model = function(fit, visible, targets) {
  logistic = catalog_logistic_prob(fit$logistic, targets)
  if (fit$config$mf_weight == 0) return(logistic)
  rank_score = predict_rank_mf(fit$rank_model, visible, targets)
  catalog_blend(logistic, catalog_rank_prob(rank_score, fit$config), fit$config$mf_weight)
}

# With five hidden ratings per person, evaluate every one of the ten possible
# three-dish baskets, then average the ten squared errors for each diner.
catalog_basket_losses = function(data, probability) {
  rows = order(data$respondent_row, data$item_id)
  stopifnot(length(probability) == nrow(data), all(table(data$respondent_row) == 5),
            all(is.finite(probability)), all(probability >= 0 & probability <= 1))
  likes = data$rating >= 3
  y = matrix(likes[rows], ncol = 5, byrow = TRUE)
  p = matrix(probability[rows], ncol = 5, byrow = TRUE)
  errors = combn(seq_len(5), 3, function(j) {
    actual = y[, j[1]] | y[, j[2]] | y[, j[3]]
    expected = 1 - (1 - p[, j[1]]) * (1 - p[, j[2]]) * (1 - p[, j[3]])
    (actual - expected)^2
  })
  rowMeans(errors)
}

catalog_probability_metrics = function(data, probability, shared) {
  likes = data$rating >= 3
  dish_errors = (likes - probability)^2
  tibble(basket_brier = mean(catalog_basket_losses(data, probability)), dish_brier = mean(dish_errors),
         outside_brier = mean(dish_errors[!data$item_id %in% shared]))
}

compare_catalog_probabilities = function(data, logistic, rank_prob, shared) {
  tibble(model = c("Logistic", "25% rank MF", "50% rank MF", "75% rank MF",
                   "Calibrated rank MF"),
         mf_weight = c(0, .25, .5, .75, 1)) |>
    mutate(metrics = map(mf_weight, function(weight) {
      catalog_probability_metrics(data, catalog_blend(logistic, rank_prob, weight), shared)
    })) |>
    unnest(metrics)
}

select_catalog_model = function(train_data, ranks, visible, validation) {
  # These rating-model settings were fixed before the probability comparison.
  config = tibble(k = 8L, lam_b = 2, lam_f = 20, lam_rank = 100, n_iter = 20L)
  fit = fit_catalog_model(train_data, ranks, config)
  score = predict_rank_mf(fit$rank_model, visible, validation)
  logistic = catalog_logistic_prob(fit$logistic, validation)
  cal_data = tibble(like = validation$rating >= 3, score = score)
  people = sort(unique(validation$respondent_row))
  set.seed(8106)
  folds = sample(rep_len(1:5, length(people)))[match(validation$respondent_row, people)]
  rank_prob = numeric(nrow(validation))
  for (fold in 1:5) {
    held = folds == fold
    model = glm(like ~ score, family = binomial(), data = cal_data[!held, ])
    rank_prob[held] = predict(model, newdata = cal_data[held, ], type = "response")
  }
  candidates = compare_catalog_probabilities(validation, logistic, rank_prob, unique(ranks$item_id))
  winner = candidates |> arrange(basket_brier, dish_brier, mf_weight) |> slice_head(n = 1)
  calibration = glm(like ~ score, family = binomial(), data = cal_data)
  fit$config = bind_cols(winner |> select(model, mf_weight), config) |>
    mutate(calibration_intercept = unname(coef(calibration)[1]),
           calibration_slope = unname(coef(calibration)[2]))
  list(fit = fit, candidates = candidates,
       validation_scores = validation |>
         transmute(respondent_row, item_id, rank_score = score, crossfit_rank_prob = rank_prob,
                   calibration_fold = folds))
}

write_catalog_model_evaluation = function(selection, visible, test, users, ranks, tables) {
  fit = selection$fit
  score = predict_rank_mf(fit$rank_model, visible, test)
  logistic = catalog_logistic_prob(fit$logistic, test)
  rank_prob = catalog_rank_prob(score, fit$config)
  selected = catalog_blend(logistic, rank_prob, fit$config$mf_weight)
  # A change to the hidden target score must not alter any prediction.
  changed = mutate(test, rating = 4 - rating)
  stopifnot(isTRUE(all.equal(unname(selected), unname(predict_catalog_model(fit, visible, changed)))))

  test_models = compare_catalog_probabilities(test, logistic, rank_prob, unique(ranks$item_id))
  # The test interval keeps each diner's ten overlapping baskets together.
  difference = catalog_basket_losses(test, selected) - catalog_basket_losses(test, logistic)
  set.seed(8111)
  boot = replicate(2000, mean(sample(difference, replace = TRUE)))
  test_models = test_models |>
    mutate(diff_vs_logistic = if_else(mf_weight == fit$config$mf_weight, mean(difference), NA_real_),
           diff_lower = if_else(mf_weight == fit$config$mf_weight, unname(quantile(boot, .025)), NA_real_),
           diff_upper = if_else(mf_weight == fit$config$mf_weight, unname(quantile(boot, .975)), NA_real_))
  bind_rows("Validation (cross-fitted)" = selection$candidates, "Test" = test_models,
            .id = "split") |>
    mutate(selected = mf_weight == fit$config$mf_weight) |>
    write_csv(file.path(tables, "catalog_probability_models.csv"))
  write_csv(fit$config, file.path(tables, "catalog_probability_spec.csv"))

  # Reuse the published sequence of one to five hidden dishes for each test diner.
  set.seed(8110)
  baskets = test |>
    transmute(respondent_row, item_id, like = rating >= 3,
              logistic = logistic, rank_mf = rank_prob, selected = selected) |>
    left_join(select(users, respondent_row, user_id), by = "respondent_row") |>
    arrange(user_id, item_id) |> group_by(user_id) |> slice_sample(prop = 1) |>
    mutate(size = row_number(), actual = cumany(like),
           across(c(logistic, rank_mf, selected), ~ 1 - cumprod(1 - .x))) |>
    group_by(size) |>
    summarize(diners = n(), actual_n = sum(actual), logistic_expected = sum(logistic),
              rank_mf_expected = sum(rank_mf), selected_expected = sum(selected),
              selected_brier = mean((selected - actual)^2), .groups = "drop") |>
    rename(actual = actual_n)
  write_csv(baskets, file.path(tables, "catalog_probability_baskets.csv"))
  list(validation = selection$validation_scores,
       test = test |> transmute(respondent_row, item_id, rank_score = score))
}
