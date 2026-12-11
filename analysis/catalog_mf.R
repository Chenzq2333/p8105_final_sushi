library(tidyverse)
source("analysis/catalog_model_selection.R", local = TRUE)

tables = "results/tables"
dir.create(tables, recursive = TRUE, showWarnings = FALSE)

items = read_csv(
  "clean_data/items.csv",
  show_col_types = FALSE
) |>
  arrange(item_id)

users = read_csv(
  "clean_data/users.csv",
  show_col_types = FALSE
) |>
  arrange(respondent_row)

groups = read_tsv(
  "raw/sushi3-2016/sushi3.idata",
  col_names = FALSE,
  show_col_types = FALSE
) |>
  transmute(
    item_id = X1,
    major = X4,
    ingredient = X5
  )

ratings = read_csv(
  "clean_data/ratings.csv",
  show_col_types = FALSE
) |>
  select(respondent_row, item_id, rating) |>
  left_join(groups, by = "item_id")

ranks = read_csv(
  "clean_data/rankings.csv",
  show_col_types = FALSE
) |>
  select(respondent_row, item_id, rank) |>
  left_join(groups, by = "item_id")

shared = unique(ranks$item_id)

stopifnot(
  nrow(users) == 5000,
  nrow(items) == 100,
  nrow(ratings) == 50000,
  nrow(ranks) == 50000,
  all(ratings$rating %in% 0:4),
  all(items$item_id == 0:99),
  length(shared) == 10,
  !anyNA(ratings),
  !anyNA(ranks)
)

stopifnot(
  all(count(ratings, respondent_row)$n == 10)
)

source("analysis/catalog_split.R", local = TRUE)
partition = catalog_split(users, ratings)
assigned = partition$assigned

training = assigned |>
  filter(split == "Training")

validation_visible = assigned |>
  filter(split == "Validation", position <= 5)

validation_hidden = assigned |>
  filter(split == "Validation", position > 5)

test_visible = assigned |>
  filter(split == "Test", position <= 5)

test_hidden = assigned |>
  filter(split == "Test", position > 5)

stopifnot(
  n_distinct(training$respondent_row) == 3500,
  n_distinct(validation_hidden$respondent_row) == 500,
  n_distinct(test_hidden$respondent_row) == 1000,
  nrow(training) == 35000,
  nrow(validation_visible) == 2500,
  nrow(validation_hidden) == 2500,
  nrow(test_visible) == 5000,
  nrow(test_hidden) == 5000,
  sum(!validation_hidden$item_id %in% shared) == 1829,
  sum(test_hidden$item_id %in% shared) == 1284,
  sum(!test_hidden$item_id %in% shared) == 3716
)

ingredient_ranks = ranks |>
  group_by(respondent_row, ingredient) |>
  summarize(
    ingredient_rank = mean(rank),
    .groups = "drop"
  )

major_ranks = ranks |>
  group_by(respondent_row, major) |>
  summarize(
    major_rank = mean(rank),
    .groups = "drop"
  )

rating_features = function(targets, visible, omit_self = FALSE) {
  
  person = visible |>
    group_by(respondent_row) |>
    summarize(
      person_sum = sum(rating),
      person_n = n(),
      .groups = "drop"
    )
  
  ingredient = visible |>
    group_by(respondent_row, ingredient) |>
    summarize(
      group_sum = sum(rating),
      group_n = n(),
      .groups = "drop"
    )
  
  targets |>
    left_join(person, by = "respondent_row") |>
    left_join(
      ingredient,
      by = c("respondent_row", "ingredient")
    ) |>
    mutate(
      removed = if (omit_self) rating else 0,
      other_mean =
        (person_sum - removed) / (person_n - omit_self),
      group_mean = if_else(
        coalesce(group_n, 0L) > omit_self,
        (group_sum - removed) / (group_n - omit_self),
        other_mean
      )
    ) |>
    left_join(
      select(ranks, respondent_row, item_id, rank),
      by = c("respondent_row", "item_id")
    ) |>
    left_join(
      ingredient_ranks,
      by = c("respondent_row", "ingredient")
    ) |>
    left_join(
      major_ranks,
      by = c("respondent_row", "major")
    ) |>
    mutate(
      exact_rank = coalesce(rank, 5.5) - 5.5,
      family_rank =
        coalesce(ingredient_rank, major_rank) - 5.5
    ) |>
    select(
      respondent_row,
      item_id,
      rating,
      other_mean,
      group_mean,
      exact_rank,
      family_rank
    )
}

train_data = rating_features(
  training,
  training,
  omit_self = TRUE
)

val_data = rating_features(
  validation_hidden,
  validation_visible
)

test_data = rating_features(
  test_hidden,
  test_visible
)

stopifnot(
  !anyNA(train_data),
  !anyNA(val_data),
  !anyNA(test_data)
)

# Part 2: Biased ALS matrix factorization
fit_mf = function(data, k, lam_b, lam_f, n_iter = 20) {
  
  set.seed(8105)
  
  user_ids = sort(unique(data$respondent_row))
  n_users = length(user_ids)
  n_items = 100L
  
  u = match(data$respondent_row, user_ids)
  i = as.integer(data$item_id) + 1L
  r = data$rating
  
  mu = mean(r)
  
  b_u = numeric(n_users)
  b_i = numeric(n_items)
  
  P = matrix(
    rnorm(n_users * k, sd = 0.1),
    nrow = n_users,
    ncol = k
  )
  
  Q = matrix(
    rnorm(n_items * k, sd = 0.1),
    nrow = n_items,
    ncol = k
  )
  
  penalty = diag(c(lam_b, rep(lam_f, k)))
  
  by_user = split(seq_along(r), u)
  by_item = split(seq_along(r), i)
  
  for (iter in seq_len(n_iter)) {
    for (j in seq_len(n_users)) {
      
      idx = by_user[[as.character(j)]]
      item_idx = i[idx]
      
      X = cbind(
        1,
        Q[item_idx, , drop = FALSE]
      )
      
      y = r[idx] - mu - b_i[item_idx]
      
      coef = solve(
        crossprod(X) + penalty,
        crossprod(X, y)
      )
      
      b_u[j] = coef[1]
      P[j, ] = coef[-1]
    }
    
    for (j in seq_len(n_items)) {
      
      idx = by_item[[as.character(j)]]
      
      if (length(idx) == 0) next
      
      user_idx = u[idx]
      
      X = cbind(
        1,
        P[user_idx, , drop = FALSE]
      )
      
      y = r[idx] - mu - b_u[user_idx]
      
      coef = solve(
        crossprod(X) + penalty,
        crossprod(X, y)
      )
      
      b_i[j] = coef[1]
      Q[j, ] = coef[-1]
    }
  }
  
  list(
    mu = mu,
    b_u = b_u,
    b_i = b_i,
    P = P,
    Q = Q,
    user_ids = user_ids,
    k = k,
    lam_b = lam_b,
    lam_f = lam_f
  )
}

predict_mf = function(model, visible, targets) {
  
  predictions = rep(NA_real_, nrow(targets))
  
  penalty = diag(
    c(model$lam_b, rep(model$lam_f, model$k))
  )
  
  visible_rows = split(
    seq_len(nrow(visible)),
    visible$respondent_row
  )
  
  target_rows = split(
    seq_len(nrow(targets)),
    targets$respondent_row
  )
  
  for (person in names(target_rows)) {
    
    v = visible_rows[[person]]
    t = target_rows[[person]]
    
    item_vis = as.integer(visible$item_id[v]) + 1L
    
    X = cbind(
      1,
      model$Q[item_vis, , drop = FALSE]
    )
    
    y = visible$rating[v] -
      model$mu -
      model$b_i[item_vis]
    
    coef = solve(
      crossprod(X) + penalty,
      crossprod(X, y)
    )
    
    user_bias = coef[1]
    user_factors = coef[-1]
    
    item_target =
      as.integer(targets$item_id[t]) + 1L
    
    predictions[t] =
      model$mu +
      user_bias +
      model$b_i[item_target] +
      as.vector(
        model$Q[item_target, , drop = FALSE] %*%
          user_factors
      )
  }
  
  predictions = pmin(4, pmax(0, predictions))
  
  stopifnot(
    !anyNA(predictions),
    all(is.finite(predictions))
  )
  
  predictions
}

rmse = function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

mae = function(actual, predicted) {
  mean(abs(actual - predicted))
}

evaluate_mf = function(data, predicted) {
  
  actual_like = data$rating >= 3
  predicted_like = predicted >= 3
  
  tibble(
    n_ratings = nrow(data),
    n_people = n_distinct(data$respondent_row),
    rmse = rmse(data$rating, predicted),
    mae = mae(data$rating, predicted),
    accuracy = mean(actual_like == predicted_like),
    sensitivity = mean(predicted_like[actual_like]),
    specificity = mean(!predicted_like[!actual_like])
  )
}

# Part 3: Hyperparameter tuning
mf_grid = expand_grid(
  k = c(2, 4, 8),
  lam_b = c(1, 2, 5),
  lam_f = c(10, 20, 30)
)

val_outside = !validation_hidden$item_id %in% shared

stopifnot(
  nrow(mf_grid) == 27,
  sum(val_outside) == 1829
)

tune_mf = function(k, lam_b, lam_f) {
  
  model = fit_mf(
    data = training,
    k = k,
    lam_b = lam_b,
    lam_f = lam_f,
    n_iter = 20
  )
  
  predicted = predict_mf(
    model = model,
    visible = validation_visible,
    targets = validation_hidden
  )
  
  tibble(
    val_outside_rmse = rmse(
      validation_hidden$rating[val_outside],
      predicted[val_outside]
    ),
    val_all_rmse = rmse(
      validation_hidden$rating,
      predicted
    )
  )
}

mf_tuning = mf_grid |>
  mutate(
    metrics = pmap(
      list(k, lam_b, lam_f),
      tune_mf
    )
  ) |>
  unnest(metrics) |>
  arrange(val_outside_rmse)

stopifnot(
  nrow(mf_tuning) == 27,
  !anyNA(mf_tuning),
  all(is.finite(mf_tuning$val_outside_rmse)),
  all(is.finite(mf_tuning$val_all_rmse))
)

write_csv(
  mf_tuning,
  file.path(tables, "catalog_mf_tuning.csv")
)

best_params = mf_tuning |>
  slice_min(
    order_by = val_outside_rmse,
    n = 1,
    with_ties = FALSE
  )

mf_best = fit_mf(
  data = training,
  k = best_params$k,
  lam_b = best_params$lam_b,
  lam_f = best_params$lam_f,
  n_iter = 20
)

mf_val_pred = predict_mf(
  model = mf_best,
  visible = validation_visible,
  targets = validation_hidden
)

mf_test_pred = predict_mf(
  model = mf_best,
  visible = test_visible,
  targets = test_hidden
)

stopifnot(
  length(mf_val_pred) == 2500,
  length(mf_test_pred) == 5000,
  !anyNA(mf_val_pred),
  !anyNA(mf_test_pred),
  isTRUE(all.equal(
    rmse(
      validation_hidden$rating[val_outside],
      mf_val_pred[val_outside]
    ),
    best_params$val_outside_rmse
  ))
)

# Part 4: Model comparison and hybrid model
dish_fit = lm(
  rating ~ factor(item_id),
  data = train_data
)

b_only_fit = lm(
  rating ~ factor(item_id) + other_mean + group_mean,
  data = train_data
)

pers_fit = lm(
  rating ~ factor(item_id) + other_mean + group_mean +
    family_rank + exact_rank,
  data = train_data
)

predict_score = function(fit, newdata) {
  pmin(4, pmax(0, predict(fit, newdata = newdata)))
}

dish_val_pred = predict_score(dish_fit, val_data)
b_val_pred = predict_score(b_only_fit, val_data)
pers_val_pred = predict_score(pers_fit, val_data)
dish_test_pred = predict_score(dish_fit, test_data)
b_test_pred = predict_score(b_only_fit, test_data)
pers_test_pred = predict_score(pers_fit, test_data)

stopifnot(
  identical(
    val_data$respondent_row,
    validation_hidden$respondent_row
  ),
  identical(
    val_data$item_id,
    validation_hidden$item_id
  ),
  identical(
    test_data$respondent_row,
    test_hidden$respondent_row
  ),
  identical(
    test_data$item_id,
    test_hidden$item_id
  ),
  !anyNA(pers_val_pred),
  !anyNA(pers_test_pred)
)

hybrid_val_data = val_data |>
  mutate(
    pers_pred = pers_val_pred,
    mf_pred = mf_val_pred
  )

hybrid_test_data = test_data |>
  mutate(
    pers_pred = pers_test_pred,
    mf_pred = mf_test_pred
  )

hybrid_fit = lm(
  rating ~ pers_pred + mf_pred,
  data = hybrid_val_data
)

hybrid_val_pred = predict_score(
  hybrid_fit,
  hybrid_val_data
)

hybrid_test_pred = predict_score(
  hybrid_fit,
  hybrid_test_data
)

stopifnot(
  length(hybrid_val_pred) == 2500,
  length(hybrid_test_pred) == 5000,
  !anyNA(hybrid_val_pred),
  !anyNA(hybrid_test_pred)
)

evaluate_subsets = function(data, predicted,
                            split_name, model_name) {
  
  subsets = list(
    "All dishes" = rep(TRUE, nrow(data)),
    "Shared dishes" = data$item_id %in% shared,
    "Outside Set A" = !data$item_id %in% shared
  )
  
  imap_dfr(subsets, function(idx, subset_name) {
    
    evaluate_mf(
      data = data[idx, ],
      predicted = predicted[idx]
    ) |>
      mutate(
        split = split_name,
        subset = subset_name,
        model = model_name,
        .before = 1
      )
  })
}

# These scores were produced by the rank-informed rating fit in catalog_menus.R.
# Check the respondent/item keys before appending them to the original comparison.
rank_benchmark = readRDS("clean_data/catalog_development.rds")$rank_benchmark
stopifnot(
  identical(rank_benchmark$validation$respondent_row, val_data$respondent_row),
  identical(rank_benchmark$validation$item_id, val_data$item_id),
  identical(rank_benchmark$test$respondent_row, test_data$respondent_row),
  identical(rank_benchmark$test$item_id, test_data$item_id)
)
rank_val_pred = rank_benchmark$validation$rank_score
rank_test_pred = rank_benchmark$test$rank_score

# Give a regression the same ten rankings, with dish-specific rank slopes.
# Select its ridge penalty using only the validation scores outside Set A.
ridge_tuning = map_dfr(rank_ridge_penalties, function(lambda) {
  fit = fit_rank_ridge(train_data, ranks, lambda)
  predicted = predict_rank_ridge(fit, val_data)
  tibble(lambda = lambda,
         val_outside_rmse = rmse(val_data$rating[val_outside], predicted[val_outside]))
})
ridge_lambda = ridge_tuning |> arrange(val_outside_rmse, lambda) |> slice_head(n = 1) |> pull(lambda)
ridge_model = fit_rank_ridge(train_data, ranks, ridge_lambda)
ridge_val_pred = predict_rank_ridge(ridge_model, val_data)
ridge_test_pred = predict_rank_ridge(ridge_model, test_data)
write_csv(mutate(ridge_tuning, selected = lambda == ridge_lambda),
          file.path(tables, "catalog_rank_ridge_tuning.csv"))

mf_validation = bind_rows(
  
  evaluate_subsets(
    validation_hidden,
    mf_val_pred,
    "Validation",
    "MF (Biased ALS)"
  ),
  
  evaluate_subsets(
    test_hidden,
    mf_test_pred,
    "Test",
    "MF (Biased ALS)"
  ),
  
  evaluate_subsets(
    validation_hidden,
    hybrid_val_pred,
    "Validation",
    "Hybrid (Personalized + MF)"
  ),
  
  evaluate_subsets(
    test_hidden,
    hybrid_test_pred,
    "Test",
    "Hybrid (Personalized + MF)"
  ),

  evaluate_subsets(validation_hidden, rank_val_pred, "Validation", "Rank-informed MF"),
  evaluate_subsets(test_hidden, rank_test_pred, "Test", "Rank-informed MF"),
  evaluate_subsets(validation_hidden, ridge_val_pred, "Validation", "Full-rank ridge"),
  evaluate_subsets(test_hidden, ridge_test_pred, "Test", "Full-rank ridge")
  
) |>
  mutate(selected = FALSE)

baseline_validation = read_csv(
  file.path(tables, "catalog_validation.csv"),
  show_col_types = FALSE
)

mf_validation = mf_validation |>
  select(all_of(names(baseline_validation)))

model_comparison = bind_rows(
  baseline_validation,
  mf_validation
)

best_rating_model = model_comparison |>
  filter(split == "Validation", subset == "Outside Set A") |>
  arrange(rmse, model) |> slice_head(n = 1) |> pull(model)
model_comparison = model_comparison |> mutate(selected = model == best_rating_model)
mf_validation = mf_validation |> mutate(selected = model == best_rating_model)
stopifnot(
  nrow(mf_validation) == 24,
  nrow(model_comparison) == 42,
  n_distinct(model_comparison$model) == 7,
  identical(
    names(mf_validation),
    names(baseline_validation)
  ),
  !anyNA(mf_validation)
)

reproduced_baselines = bind_rows(
  
  evaluate_subsets(
    test_hidden,
    dish_test_pred,
    "Test",
    "Dish mean"
  ),
  
  evaluate_subsets(
    test_hidden,
    b_test_pred,
    "Test",
    "B-only rating"
  ),
  
  evaluate_subsets(
    test_hidden,
    pers_test_pred,
    "Test",
    "Personalized rating"
  )
  
) |>
  select(split, subset, model, rmse) |>
  left_join(
    baseline_validation |>
      select(split, subset, model, rmse),
    by = c("split", "subset", "model"),
    suffix = c("_new", "_original")
  )

stopifnot(
  nrow(reproduced_baselines) == 9,
  all(
    abs(
      reproduced_baselines$rmse_new -
        reproduced_baselines$rmse_original
    ) < 1e-8
  )
)

write_csv(
  mf_validation,
  file.path(tables, "catalog_mf_validation.csv")
)

write_csv(
  model_comparison,
  file.path(tables, "catalog_mf_comparison.csv")
)

# Part 5: Logistic regression and probability calibration
logistic_fit = glm(
  I(rating >= 3) ~ factor(item_id) +
    other_mean + group_mean +
    family_rank + exact_rank,
  family = binomial(),
  data = train_data
)

# Repeat the planner's validation comparison with the full-ranking regression
# as a third candidate. Only validation outcomes enter this sensitivity check.
validation_people = sort(unique(val_data$respondent_row))
set.seed(8106)
folds = sample(rep_len(1:5, length(validation_people)))[match(val_data$respondent_row, validation_people)]
ridge_prob = catalog_crossfit_ridge_prob(train_data, ranks, val_data, folds)
logistic_prob = catalog_logistic_prob(logistic_fit, val_data)
calibration_data = tibble(like = val_data$rating >= 3, score = rank_val_pred)
mf_prob = numeric(nrow(val_data))
for (fold in 1:5) {
  held = folds == fold
  calibration = glm(like ~ score, family = binomial(), data = calibration_data[!held, ])
  mf_prob[held] = predict(calibration, newdata = calibration_data[held, ], type = "response")
}
ridge_probability_grid = expand_grid(logistic_weight = 0:4 / 4, mf_weight = 0:4 / 4) |>
  mutate(ridge_weight = 1 - logistic_weight - mf_weight) |>
  filter(ridge_weight >= 0) |>
  mutate(metrics = pmap(list(logistic_weight, mf_weight, ridge_weight), function(logistic, mf, ridge) {
    catalog_probability_metrics(val_data, logistic * logistic_prob + mf * mf_prob + ridge * ridge_prob,
                                shared)
  })) |>
  unnest(metrics) |>
  arrange(basket_brier)
write_csv(ridge_probability_grid, file.path(tables, "catalog_ridge_probability_grid.csv"))

logistic_test_pred = predict(
  logistic_fit,
  newdata = test_data,
  type = "response"
)

stopifnot(
  logistic_fit$converged,
  length(logistic_test_pred) == 5000,
  !anyNA(logistic_test_pred),
  all(logistic_test_pred >= 0),
  all(logistic_test_pred <= 1)
)

calibration_test = test_data |>
  mutate(
    predicted = pers_test_pred,
    p_hat = logistic_test_pred
  ) |>
  left_join(
    users |>
      select(respondent_row, user_id),
    by = "respondent_row"
  )

set.seed(8110)

baskets_calibrated = calibration_test |>
  arrange(user_id, item_id) |>
  group_by(user_id) |>
  slice_sample(prop = 1) |>
  mutate(
    size = row_number(),
    actual = cumany(rating >= 3),
    hard_lm_estimated = cumany(predicted >= 3),
    logistic_expected = 1 - cumprod(1 - p_hat)
  ) |>
  group_by(size) |>
  summarize(
    diners = n(),
    actual = sum(actual),
    hard_lm_estimated = sum(hard_lm_estimated),
    logistic_expected = sum(logistic_expected),
    .groups = "drop"
  )

stopifnot(
  nrow(baskets_calibrated) == 5,
  all(baskets_calibrated$diners == 1000),
  all(baskets_calibrated$logistic_expected >= 0),
  all(baskets_calibrated$logistic_expected <= 1000)
)

original_baskets = read_csv(
  file.path(tables, "catalog_baskets.csv"),
  show_col_types = FALSE
) |>
  arrange(size)

stopifnot(
  all(baskets_calibrated$size ==
        original_baskets$size),
  all(baskets_calibrated$diners ==
        original_baskets$diners),
  all(baskets_calibrated$actual ==
        original_baskets$actual),
  all(baskets_calibrated$hard_lm_estimated ==
        original_baskets$estimated)
)

write_csv(
  baskets_calibrated,
  file.path(tables, "catalog_baskets_calibrated.csv")
)

zero_items = read_csv(
  file.path(tables, "catalog_items.csv"),
  show_col_types = FALSE
) |>
  mutate(predicted_only = hard_predicted_only) |>
  filter(predicted_only == 0) |>
  select(
    item_id,
    sushi,
    rated,
    observed,
    predicted_only,
    observed_like_share
  ) |>
  arrange(observed_like_share)

item_calibration = calibration_test |>
  group_by(item_id) |>
  summarize(
    n_hidden = n(),
    actual_like_share = mean(rating >= 3),
    hard_like_share = mean(predicted >= 3),
    logistic_like_share = mean(p_hat),
    .groups = "drop"
  )

cold_item_diagnostics = zero_items |>
  left_join(item_calibration, by = "item_id")

write_csv(
  cold_item_diagnostics,
  file.path(tables, "catalog_mf_cold_items.csv")
)

# Part 6: Paired bootstrap confidence intervals
bootstrap_data = test_data |>
  mutate(
    pers_pred = pers_test_pred,
    mf_pred = mf_test_pred,
    rank_pred = rank_test_pred,
    ridge_pred = ridge_test_pred,
    b_pred = b_test_pred
  ) |>
  filter(!item_id %in% shared) |>
  mutate(
    se_pers = (rating - pers_pred)^2,
    se_mf = (rating - mf_pred)^2,
    se_rank = (rating - rank_pred)^2,
    se_ridge = (rating - ridge_pred)^2,
    se_b = (rating - b_pred)^2
  )

person_errors = bootstrap_data |>
  group_by(respondent_row) |>
  summarize(
    n_ratings = n(),
    se_pers = sum(se_pers),
    se_mf = sum(se_mf),
    se_rank = sum(se_rank),
    se_ridge = sum(se_ridge),
    se_b = sum(se_b),
    .groups = "drop"
  )

person_errors = test_data |>
  distinct(respondent_row) |>
  left_join(
    person_errors,
    by = "respondent_row"
  ) |>
  mutate(
    across(
      c(n_ratings, se_pers, se_mf, se_rank, se_ridge, se_b),
      ~ replace_na(.x, 0)
    )
  ) |>
  arrange(respondent_row)

stopifnot(
  nrow(bootstrap_data) == 3716,
  nrow(person_errors) == 1000,
  sum(person_errors$n_ratings) == 3716
)

rmse_differences = function(data) {
  
  n = sum(data$n_ratings)
  
  rmse_pers = sqrt(sum(data$se_pers) / n)
  rmse_mf = sqrt(sum(data$se_mf) / n)
  rmse_rank = sqrt(sum(data$se_rank) / n)
  rmse_ridge = sqrt(sum(data$se_ridge) / n)
  rmse_b = sqrt(sum(data$se_b) / n)
  
  c(
    pers_vs_mf = rmse_pers - rmse_mf,
    mf_vs_b = rmse_mf - rmse_b,
    rank_vs_pers = rmse_rank - rmse_pers,
    rank_vs_ridge = rmse_rank - rmse_ridge
  )
}

observed_differences = rmse_differences(
  person_errors
)

set.seed(8111)

bootstrap_results = replicate(
  2000,
  {
    sampled_rows = sample.int(
      nrow(person_errors),
      size = nrow(person_errors),
      replace = TRUE
    )
    
    rmse_differences(
      person_errors[sampled_rows, ]
    )
  }
)

bootstrap_results = as_tibble(
  t(bootstrap_results)
)

mf_intervals = tibble(
  comparison = c(
    "Personalized vs MF",
    "MF vs B-only",
    "Rank-informed MF vs personalized",
    "Rank-informed MF vs full-rank ridge"
  ),
  rmse_diff = unname(observed_differences),
  lower = c(
    quantile(bootstrap_results$pers_vs_mf, 0.025),
    quantile(bootstrap_results$mf_vs_b, 0.025),
    quantile(bootstrap_results$rank_vs_pers, 0.025),
    quantile(bootstrap_results$rank_vs_ridge, 0.025)
  ),
  upper = c(
    quantile(bootstrap_results$pers_vs_mf, 0.975),
    quantile(bootstrap_results$mf_vs_b, 0.975),
    quantile(bootstrap_results$rank_vs_pers, 0.975),
    quantile(bootstrap_results$rank_vs_ridge, 0.975)
  )
)

stopifnot(
  nrow(bootstrap_results) == 2000,
  nrow(mf_intervals) == 4,
  !anyNA(mf_intervals),
  all(mf_intervals$lower <= mf_intervals$upper)
)

write_csv(
  mf_intervals,
  file.path(tables, "catalog_mf_intervals.csv")
)

# Part 7: Personal flavor preference analysis
flavor_items = read_tsv(
  "raw/sushi3-2016/sushi3.idata",
  col_names = c(
    "item_id", "japanese", "style",
    "major", "minor", "heaviness",
    "eat_freq", "price", "shop_freq"
  ),
  show_col_types = FALSE
) |>
  select(item_id, heaviness)

stopifnot(
  nrow(flavor_items) == 100,
  n_distinct(flavor_items$item_id) == 100,
  !anyNA(flavor_items$heaviness)
)

make_flavor_features = function(
    targets, visible, leave_one_out = FALSE) {
  
  visible_flavor = visible |>
    left_join(flavor_items, by = "item_id") |>
    mutate(rich = heaviness < 2)
  
  flavor_summary = visible_flavor |>
    group_by(respondent_row) |>
    summarize(
      rich_sum = sum(rating * rich),
      rich_n = sum(rich),
      light_sum = sum(rating * !rich),
      light_n = sum(!rich),
      .groups = "drop"
    )
  
  output = targets |>
    left_join(flavor_items, by = "item_id") |>
    left_join(flavor_summary, by = "respondent_row") |>
    mutate(
      rich = heaviness < 2,
      richness = 4 - heaviness
    )

  if (leave_one_out) {
    
    output = output |>
      mutate(
        rich_sum = rich_sum - rating * rich,
        rich_n = rich_n - rich,
        light_sum = light_sum - rating * !rich,
        light_n = light_n - !rich
      )
  }
  
  output |>
    mutate(
      flavor_pref = if_else(
        rich_n > 0 & light_n > 0,
        rich_sum / pmax(rich_n, 1) -
          light_sum / pmax(light_n, 1),
        0
      ),
      flavor_interaction = flavor_pref * richness
    ) |>
    select(
      -rich_sum, -rich_n,
      -light_sum, -light_n, -rich
    )
}

flavor_train = make_flavor_features(
  targets = train_data,
  visible = training,
  leave_one_out = TRUE
)

flavor_val = make_flavor_features(
  targets = val_data,
  visible = validation_visible
)

flavor_test = make_flavor_features(
  targets = test_data,
  visible = test_visible
)

stopifnot(
  nrow(flavor_train) == nrow(train_data),
  nrow(flavor_val) == 2500,
  nrow(flavor_test) == 5000,
  !anyNA(flavor_train$flavor_interaction),
  !anyNA(flavor_val$flavor_interaction),
  !anyNA(flavor_test$flavor_interaction)
)

flavor_fit = lm(
  rating ~ factor(item_id) +
    other_mean + group_mean +
    family_rank + exact_rank +
    flavor_pref + flavor_interaction,
  data = flavor_train
)

flavor_val_pred = predict_score(
  flavor_fit,
  flavor_val
)

flavor_test_pred = predict_score(
  flavor_fit,
  flavor_test
)

stopifnot(
  !anyNA(flavor_val_pred),
  !anyNA(flavor_test_pred)
)

flavor_comparison = bind_rows(
  
  evaluate_subsets(
    validation_hidden,
    pers_val_pred,
    "Validation",
    "Personalized rating"
  ),
  
  evaluate_subsets(
    validation_hidden,
    flavor_val_pred,
    "Validation",
    "Personalized + Flavor"
  ),
  
  evaluate_subsets(
    test_hidden,
    pers_test_pred,
    "Test",
    "Personalized rating"
  ),
  
  evaluate_subsets(
    test_hidden,
    flavor_test_pred,
    "Test",
    "Personalized + Flavor"
  )
)

cold_idx = test_hidden$item_id %in%
  zero_items$item_id &
  !test_hidden$item_id %in% shared

flavor_cold_comparison = bind_rows(
  
  evaluate_mf(
    test_hidden[cold_idx, ],
    pers_test_pred[cold_idx]
  ) |>
    mutate(model = "Personalized rating", .before = 1),
  
  evaluate_mf(
    test_hidden[cold_idx, ],
    flavor_test_pred[cold_idx]
  ) |>
    mutate(model = "Personalized + Flavor", .before = 1)
) |>
  mutate(
    split = "Test",
    subset = "Cold dishes outside Set A"
  )

flavor_comparison = bind_rows(
  flavor_comparison,
  flavor_cold_comparison
) |>
  select(split, subset, model, everything())

write_csv(
  flavor_comparison,
  file.path(tables, "catalog_mf_flavor.csv")
)
