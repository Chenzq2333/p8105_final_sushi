library(tidyverse)
source("analysis/catalog_search.R", local = TRUE)
source("analysis/catalog_model_selection.R", local = TRUE)
source("analysis/catalog_split.R", local = TRUE)

tables = "results/tables"

# Survey ratings and ingredient groups
items = read_csv("clean_data/items.csv", show_col_types = FALSE) |>
  mutate(sushi = case_when(
    item_id == 36 ~ "Flounder Fin Meat",
    item_id == 37 ~ "Minced Fatty Tuna with Scallions",
    item_id == 61 ~ "Minced Fatty Tuna and Scallion Roll",
    .default = sushi
  )) |>
  arrange(item_id)
users = read_csv("clean_data/users.csv", show_col_types = FALSE) |> arrange(respondent_row)
groups = read_tsv("raw/sushi3-2016/sushi3.idata", col_names = FALSE, show_col_types = FALSE) |>
  transmute(item_id = X1, major = X4, ingredient = X5)
ratings = read_csv("clean_data/ratings.csv", show_col_types = FALSE) |>
  select(respondent_row, item_id, rating) |>
  left_join(groups, by = "item_id")
ranks = read_csv("clean_data/rankings.csv", show_col_types = FALSE) |>
  select(respondent_row, item_id, rank) |>
  left_join(groups, by = "item_id")
ingredient_ranks = ranks |> group_by(respondent_row, ingredient) |>
  summarize(ingredient_rank = mean(rank), .groups = "drop")
major_ranks = ranks |> group_by(respondent_row, major) |>
  summarize(major_rank = mean(rank), .groups = "drop")

# Exclude the target rating when computing training averages.
rating_features = function(targets, visible, omit_self = FALSE) {
  person = visible |> group_by(respondent_row) |>
    summarize(person_sum = sum(rating), person_n = n(), .groups = "drop")
  ingredient = visible |> group_by(respondent_row, ingredient) |>
    summarize(group_sum = sum(rating), group_n = n(), .groups = "drop")
  targets |>
    left_join(person, by = "respondent_row") |>
    left_join(ingredient, by = c("respondent_row", "ingredient")) |>
    mutate(
      removed = if (omit_self) rating else 0,
      other_mean = (person_sum - removed) / (person_n - omit_self),
      group_mean = if_else(coalesce(group_n, 0L) > omit_self,
                           (group_sum - removed) / (group_n - omit_self), other_mean)
    ) |>
    left_join(select(ranks, respondent_row, item_id, rank), by = c("respondent_row", "item_id")) |>
    left_join(ingredient_ranks, by = c("respondent_row", "ingredient")) |>
    left_join(major_ranks, by = c("respondent_row", "major")) |>
    mutate(
      # An unranked dish gets zero for its own centered rank.
      exact_rank = coalesce(rank, 5.5) - 5.5,
      family_rank = coalesce(ingredient_rank, major_rank) - 5.5
    ) |>
    select(respondent_row, item_id, rating, other_mean, group_mean, exact_rank, family_rank)
}

# Rating models and held-out predictions
formulas = list(
  "Dish mean" = rating ~ factor(item_id),
  "B-only rating" = rating ~ factor(item_id) + other_mean + group_mean,
  "Personalized rating" = rating ~ factor(item_id) + other_mean + group_mean + family_rank + exact_rank
)
predict_score = function(fit, newdata) pmin(4, pmax(0, predict(fit, newdata = newdata)))

stopifnot(nrow(users) == 5000, all(count(ratings, respondent_row)$n == 10))
partitions = catalog_split(users, ratings)
split_people = partitions$people
assigned = partitions$assigned
training = assigned |> filter(split == "Training")
train_data = rating_features(training, training, omit_self = TRUE)
fits = map(formulas, ~ lm(.x, data = train_data))
shared = unique(ranks$item_id)

predict_ratings = function(split_name, number_visible) {
  pool = filter(assigned, split == split_name)
  targets = filter(pool, position > number_visible)
  visible = filter(pool, position <= number_visible)
  predictors = rating_features(targets, visible)
  imap_dfr(fits, function(fit, label) {
    predictors |>
      transmute(respondent_row, item_id, rating, model = label,
                prediction = predict_score(fit, predictors))
  })
}

check_scores = function(split_name, number_visible, predictions = predict_ratings(split_name, number_visible)) {
  scores = predictions |>
    mutate(error = rating - prediction, liked = rating >= 3, predicted_like = prediction >= 3)
  bind_rows(
    mutate(scores, subset = "All dishes"),
    mutate(scores, subset = if_else(item_id %in% shared, "Shared dishes", "Outside Set A"))
  ) |>
    group_by(subset, model) |>
    summarize(
      n_ratings = n(), n_people = n_distinct(respondent_row),
      rmse = sqrt(mean(error^2)), mae = mean(abs(error)),
      accuracy = mean(liked == predicted_like),
      sensitivity = sum(liked & predicted_like) / sum(liked),
      specificity = sum(!liked & !predicted_like) / sum(!liked), .groups = "drop"
    ) |>
    mutate(split = split_name, visible = number_visible, hidden = 10 - number_visible, .before = 1)
}

# Select the model on validation diners with five visible ratings.
validation_five = check_scores("Validation", 5L)
chosen = validation_five |>
  filter(subset == "Outside Set A") |> arrange(rmse) |> slice_head(n = 1) |> pull(model)
test_predictions = predict_ratings("Test", 5L)
five_visible = bind_rows(validation_five, check_scores("Test", 5L, test_predictions))
masks = bind_rows(five_visible, map_dfr(c(3L, 7L), function(visible) {
  bind_rows(check_scores("Validation", visible), check_scores("Test", visible))
})) |>
  mutate(selected = model == chosen)
masks |> filter(visible == 5L) |> select(-visible, -hidden) |>
  write_csv(file.path(tables, "catalog_validation.csv"))
write_csv(masks, file.path(tables, "catalog_masks.csv"))

# Select one probability model for all catalog strategies and ingredient filters.
validation = filter(assigned, split == "Validation")
test = filter(assigned, split == "Test")
val_visible = filter(validation, position <= 5)
test_visible = filter(test, position <= 5)
val_inputs = rating_features(val_visible, val_visible, omit_self = TRUE)
test_inputs = rating_features(test_visible, test_visible, omit_self = TRUE)
val_targets = rating_features(filter(validation, position > 5), val_visible)
test_targets = rating_features(filter(test, position > 5), test_visible)
selection = select_catalog_model(train_data, ranks, val_inputs, val_targets)
rank_benchmark = write_catalog_model_evaluation(selection, test_inputs, test_targets,
                                                users, ranks, tables)

# Compare direct binary models and a three-component blend on the same diners.
source("analysis/catalog_probability_challengers.R", local = TRUE)
challengers = catalog_challengers(train_data, ranks, val_inputs, val_targets,
                                  test_inputs, test_targets, selection)
write_csv(challengers, file.path(tables, "catalog_probability_challengers.csv"))

# Use the selected model only for missing ratings. Observed likes and dislikes
# remain exactly one and zero. Retain the former threshold rule for comparisons.
complete_likes = function(people, visible, visible_features, fit, previous_fit) {
  grid = expand_grid(respondent_row = people$respondent_row, item_id = items$item_id) |>
    left_join(groups, by = "item_id") |>
    left_join(select(visible, respondent_row, item_id, rating), by = c("respondent_row", "item_id"))
  missing_rows = which(is.na(grid$rating))
  missing = rating_features(grid[missing_rows, ], visible)
  stopifnot(identical(missing$item_id, grid$item_id[missing_rows]),
            identical(missing$respondent_row, grid$respondent_row[missing_rows]))
  probability = as.numeric(grid$rating >= 3)
  probability[missing_rows] = predict_catalog_model(fit, visible_features, missing)
  previous = grid$rating >= 3
  for (idx in split(seq_len(nrow(missing)), missing$item_id)) {
    previous[missing_rows[idx]] = predict_score(previous_fit, missing[idx, ]) >= 3
  }
  to_matrix = function(x) matrix(x, nrow = nrow(people), byrow = TRUE,
                                 dimnames = list(as.character(people$user_id), as.character(items$item_id)))
  rated = !is.na(grid$rating)
  observed = rated & grid$rating >= 3
  stopifnot(all(is.finite(probability)), all(between(probability, 0, 1)),
            all(probability[rated] == as.numeric(observed[rated])))
  list(probability = to_matrix(probability), observed = to_matrix(observed),
       rated = to_matrix(rated), previous = to_matrix(previous))
}

development = complete_likes(filter(split_people, split == "Training"), training,
                             train_data, selection$fit, fits[[chosen]])
development_menus = catalog_select_menus(development$probability)
previous_columns = catalog_small_menus(1 - development$previous, 3L)[[3]]
previous_three = items$item_id[previous_columns]
hidden_test = test_predictions |>
  pivot_wider(names_from = model, values_from = prediction) |>
  transmute(respondent_row, item_id, rating, predicted = .data[[chosen]],
            dish_mean = `Dish mean`, B_only = `B-only rating`) |>
  left_join(select(users, respondent_row, user_id), by = "respondent_row") |>
  select(user_id, item_id, rating, predicted, dish_mean, B_only)
saveRDS(list(probability = development$probability, menus = development_menus,
             previous_three = previous_three, hidden_test = hidden_test, rank_benchmark = rank_benchmark,
             model_config = selection$fit$config,
             test_ids = split_people$user_id[split_people$split == "Test"]),
        "clean_data/catalog_development.rds")

# Refit the same selected specification on all available ratings for the planner.
all_features = rating_features(ratings, ratings, omit_self = TRUE)
final_fit = fit_catalog_model(all_features, ranks, selection$fit$config)
previous_fit = lm(formulas[[chosen]], data = all_features)
complete = complete_likes(users, ratings, all_features, final_fit, previous_fit)
probability = complete$probability
observed = complete$observed
rated = complete$rated
saveRDS(c(complete[c("probability", "observed", "rated")], list(model_config = final_fit$config)),
        "clean_data/catalog_likes.rds")

# Catalog menus and single-dish replacements
recorded_ratings = read_csv(file.path(tables, "item_ratings.csv"), show_col_types = FALSE) |>
  select(item_id, rated = n_ratings, observed = n_liked)
item_stats = items |>
  left_join(recorded_ratings, by = "item_id") |>
  mutate(covered = unname(colSums(probability)), predicted_only = covered - observed,
         observed_like_share = observed / rated,
         hard_predicted_only = unname(colSums(complete$previous)) - observed) |>
  select(item_id, sushi, rated, observed, predicted_only, covered, observed_like_share, hard_predicted_only)
write_csv(item_stats, file.path(tables, "catalog_items.csv"))

menu_summary = function(ids) {
  columns = match(ids, items$item_id)
  reached = sum(catalog_reached(probability, columns))
  recorded = rowSums(observed[, columns, drop = FALSE]) > 0
  all_rated = rowSums(rated[, columns, drop = FALSE]) == length(ids)
  confirmed_uncovered = sum(all_rated & !recorded)
  tibble(item_ids = paste(ids, collapse = " "), dishes = paste(items$sushi[columns], collapse = " | "),
         observed = sum(recorded), predicted_only = reached - observed, covered = reached,
         total = nrow(probability), upper = total - confirmed_uncovered, unknown = upper - observed,
         confirmed_uncovered = confirmed_uncovered)
}

summarize_menus = function(menus) {
  bind_cols(select(menus, -ids), map_dfr(menus$ids, menu_summary))
}

menus = catalog_select_menus(probability)
menus_out = summarize_menus(menus)
stopifnot(all(menus_out$covered >= menus_out$observed - 1e-8),
          all(menus_out$covered <= menus_out$upper + 1e-8))
write_csv(menus_out, file.path(tables, "catalog_menus.csv"))
popularity_ids = menus |> filter(strategy == "Popularity") |> pull(ids)
joint_ids = menus |> filter(strategy == "Joint coverage") |> pull(ids)

# Check whether shared tastes within a fine ingredient class change the best triple.
source("analysis/catalog_ingredient_dependence.R", local = TRUE)
dependence = catalog_dependence_test(selection, val_targets, test_targets, rank_benchmark$test$rank_score, groups)
write_csv(dependence, file.path(tables, "catalog_dependence_test.csv"))
write_csv(catalog_dependence_menus(probability, items, groups, joint_ids[[3]], dependence$gamma),
          file.path(tables, "catalog_dependence_menus.csv"))

turnover = map_dfr(1:10, function(size) {
  joint = match(joint_ids[[size]], items$item_id)
  popular = match(popularity_ids[[size]], items$item_id)
  change = catalog_change(probability, before = popular, after = joint)
  both = sum(catalog_reached(probability, joint)) - change[["gained"]]
  tibble(size = size, both = both, joint_only = change[["gained"]], popular_only = change[["lost"]],
         neither = nrow(probability) - both - joint_only - popular_only)
})
write_csv(turnover, file.path(tables, "catalog_turnover.csv"))
observed_order = item_stats |> arrange(desc(observed_like_share), desc(rated), item_id) |> pull(item_id)
sensitivity = tibble(strategy = "Observed like share", size = 1:10,
                     ids = map(size, ~ head(observed_order, .x)),
                     method = "Like share among raters")
sensitivity = summarize_menus(sensitivity) |>
  left_join(menus_out |> filter(strategy == "Joint coverage") |>
              select(size, coverage_ceiling, certificate), by = "size") |>
  mutate(exact = abs(covered - coverage_ceiling) < 1e-9,
         certificate = if_else(exact, certificate, "Not certified"))
write_csv(sensitivity, file.path(tables, "catalog_sensitivity.csv"))

# A swap can change coverage only if every retained dish is disliked. Reusing
# the same outcomes for shared dishes lets gains and losses sum to the net.
known_dislike = rated & !observed
swaps = function(strategy, size, ids) {
  columns = match(ids, items$item_id)
  starting_reach = sum(catalog_reached(probability, columns))
  map_dfr(columns, function(remove) {
    kept = setdiff(columns, remove)
    options = setdiff(seq_len(ncol(probability)), kept)
    kept_miss = catalog_miss(probability, kept)
    outgoing = probability[, remove]
    incoming = probability[, options, drop = FALSE]
    gained = drop(crossprod(kept_miss * (1 - outgoing), incoming))
    lost = drop(crossprod(kept_miss * outgoing, 1 - incoming))
    gained[options == remove] = lost[options == remove] = 0
    kept_observed = rowSums(observed[, kept, drop = FALSE]) > 0
    kept_low = rowSums(known_dislike[, kept, drop = FALSE]) == length(kept)
    recorded = sum(kept_observed) + colSums(observed[!kept_observed, options, drop = FALSE])
    upper = nrow(probability) - colSums(known_dislike[kept_low, options, drop = FALSE])
    reached = starting_reach + gained - lost
    tibble(strategy = strategy, size = size, remove_id = items$item_id[remove],
           add_id = items$item_id[options], observed = unname(recorded), upper = unname(upper),
           predicted_only = unname(reached - recorded), covered = unname(reached),
           gained = unname(gained), lost = unname(lost))
  })
}
swap_table = pmap_dfr(select(menus, strategy, size, ids), swaps)
stopifnot(all(swap_table$covered >= swap_table$observed - 1e-8),
          all(swap_table$covered <= swap_table$upper + 1e-8))
write_csv(swap_table, file.path(tables, "catalog_swaps.csv"))

# Rerun the validation-only selection rule on alternate partitions as a sensitivity analysis.
source("analysis/catalog_robustness.R", local = TRUE)
write_csv(catalog_split_sensitivity(users, ratings, ranks, rating_features),
          file.path(tables, "catalog_split_sensitivity.csv"))
write_csv(catalog_visible_sensitivity(selection$fit, assigned, ranks, rating_features),
          file.path(tables, "catalog_visible_sensitivity.csv"))
