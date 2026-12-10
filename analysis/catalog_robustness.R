# Repeat the entire selection procedure within each split. These results describe
# sensitivity to the split; they do not select the model used in the planners.
catalog_split_sensitivity = function(users, ratings, ranks, rating_features) {
  shared = unique(ranks$item_id)
  map_dfr(c(8105L, 18105L, 28105L, 41017L), function(seed) {
    assigned = catalog_split(users, ratings, seed)$assigned
    training = filter(assigned, split == "Training")
    train_data = rating_features(training, training, omit_self = TRUE)
    make_features = function(label) {
      visible = filter(assigned, split == label, position <= 5)
      hidden = filter(assigned, split == label, position > 5)
      list(visible = rating_features(visible, visible, omit_self = TRUE),
           hidden = rating_features(hidden, visible))
    }
    validation = make_features("Validation")
    test = make_features("Test")
    fit = select_catalog_model(train_data, ranks, validation$visible, validation$hidden)$fit
    ols = lm(rating ~ factor(item_id) + other_mean + group_mean + family_rank + exact_rank,
             data = train_data)
    ols_score = pmin(4, pmax(0, predict(ols, newdata = test$hidden)))
    rank_score = predict_rank_mf(fit$rank_model, test$visible, test$hidden)
    logistic = catalog_logistic_prob(fit$logistic, test$hidden)
    selected = catalog_blend(logistic, catalog_rank_prob(rank_score, fit$config), fit$config$mf_weight)
    logistic_metrics = catalog_probability_metrics(test$hidden, logistic, shared)
    selected_metrics = catalog_probability_metrics(test$hidden, selected, shared)
    outside = !test$hidden$item_id %in% shared
    outside_rmse = function(score) sqrt(mean((test$hidden$rating[outside] - score[outside])^2))
    tibble(seed = seed, model = fit$config$model, mf_weight = fit$config$mf_weight,
           n_outside = sum(outside), ols_rmse = outside_rmse(ols_score),
           rank_rmse = outside_rmse(rank_score),
           logistic_brier = logistic_metrics$outside_brier,
           selected_brier = selected_metrics$outside_brier,
           logistic_menu_brier = logistic_metrics$basket_brier,
           selected_menu_brier = selected_metrics$basket_brier)
  })
}

# The published planner has ten visible ratings. With nine we can still
# test one new dish; with seven we can test an entire three-dish basket.
catalog_visible_sensitivity = function(fit, assigned, ranks, rating_features) {
  test = filter(assigned, split == "Test")
  shared = unique(ranks$item_id)
  map_dfr(c(7L, 9L), function(n_visible) {
    visible = filter(test, position <= n_visible)
    hidden = rating_features(filter(test, position > n_visible), visible)
    visible_data = rating_features(visible, visible, omit_self = TRUE)
    logistic = catalog_logistic_prob(fit$logistic, hidden)
    score = predict_rank_mf(fit$rank_model, visible_data, hidden)
    selected = catalog_blend(logistic, catalog_rank_prob(score, fit$config), fit$config$mf_weight)
    likes = hidden$rating >= 3
    outside = !hidden$item_id %in% shared
    n_hidden = 10L - n_visible
    stopifnot(all(table(hidden$respondent_row) == n_hidden))
    summary = tibble(n_visible = n_visible, n_hidden = n_hidden,
                     n_people = n_distinct(hidden$respondent_row), n_ratings = nrow(hidden),
                     n_outside = sum(outside), logistic_dish_brier = mean((logistic - likes)^2),
                     selected_dish_brier = mean((selected - likes)^2),
                     logistic_outside_brier = mean((logistic[outside] - likes[outside])^2),
                     selected_outside_brier = mean((selected[outside] - likes[outside])^2))
    if (n_hidden == 1L) return(summary)

    baskets = tibble(respondent_row = hidden$respondent_row, like = likes,
                     logistic = logistic, selected = selected) |>
      group_by(respondent_row) |>
      summarize(actual = any(like), logistic = 1 - prod(1 - logistic),
                selected = 1 - prod(1 - selected), .groups = "drop")
    direct_error = (baskets$logistic - baskets$actual)^2
    selected_error = (baskets$selected - baskets$actual)^2
    difference = selected_error - direct_error
    draws = withr::with_seed(8107, replicate(2000L, mean(sample(difference, replace = TRUE))))
    interval = quantile(draws, c(.025, .975), names = FALSE)
    summary |>
      mutate(actual_menu_n = sum(baskets$actual), logistic_expected = sum(baskets$logistic),
             selected_expected = sum(baskets$selected), logistic_menu_brier = mean(direct_error),
             selected_menu_brier = mean(selected_error), diff_lower = interval[1],
             diff_upper = interval[2])
  })
}
