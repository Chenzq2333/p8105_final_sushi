library(tidyverse)
source("analysis/catalog_search.R", local = TRUE)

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

set.seed(8105)
stopifnot(nrow(users) == 5000, all(count(ratings, respondent_row)$n == 10))
split_people = users |>
  mutate(split = sample(rep(c("Training", "Validation", "Test"), c(3500, 500, 1000))))
assigned = ratings |>
  arrange(respondent_row, item_id) |>
  group_by(respondent_row) |>
  mutate(position = sample.int(n())) |>
  ungroup() |>
  left_join(select(split_people, respondent_row, split), by = "respondent_row")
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

# Keep observed scores and estimate the remaining preferences.
complete_likes = function(people, visible, fit) {
  grid = expand_grid(respondent_row = people$respondent_row, item_id = items$item_id) |>
    left_join(groups, by = "item_id") |>
    left_join(select(visible, respondent_row, item_id, rating), by = c("respondent_row", "item_id"))
  missing = rating_features(filter(grid, is.na(rating)), visible)
  # Predict one dish at a time to keep the 100-level model matrix small.
  predicted = missing |>
    group_split(item_id) |>
    map_dfr(function(dish) {
      dish |> transmute(respondent_row, item_id, score = predict_score(fit, dish))
    })
  grid = left_join(grid, predicted, by = c("respondent_row", "item_id"))
  to_matrix = function(x) matrix(x, nrow = nrow(people), byrow = TRUE,
                                 dimnames = list(as.character(people$user_id), as.character(items$item_id)))
  stopifnot(all(is.na(grid$score) == !is.na(grid$rating)))
  list(liked = to_matrix(coalesce(grid$rating, grid$score) >= 3),
       observed = to_matrix(!is.na(grid$rating) & grid$rating >= 3),
       rated = to_matrix(!is.na(grid$rating)))
}

dev_likes = complete_likes(filter(split_people, split == "Training"), training, fits[[chosen]])$liked
hidden_test = test_predictions |>
  pivot_wider(names_from = model, values_from = prediction) |>
  transmute(respondent_row, item_id, rating, predicted = .data[[chosen]],
            dish_mean = `Dish mean`, B_only = `B-only rating`) |>
  left_join(select(users, respondent_row, user_id), by = "respondent_row") |>
  select(user_id, item_id, rating, predicted, dish_mean, B_only)
saveRDS(list(liked = dev_likes, menus = catalog_select_menus(dev_likes),
             hidden_test = hidden_test,
             test_ids = split_people$user_id[split_people$split == "Test"]),
        "clean_data/catalog_development.rds")
final_fit = lm(formulas[[chosen]], data = rating_features(ratings, ratings, omit_self = TRUE))
complete = complete_likes(users, ratings, final_fit)
liked = complete$liked
observed = complete$observed
rated = complete$rated
saveRDS(complete[c("observed", "liked")], "clean_data/catalog_likes.rds")

# Catalog menus and single-dish replacements
recorded_ratings = read_csv(file.path(tables, "item_ratings.csv"), show_col_types = FALSE) |>
  select(item_id, rated = n_ratings, observed = n_liked)
item_stats = items |>
  left_join(recorded_ratings, by = "item_id") |>
  mutate(covered = as.integer(colSums(liked)), predicted_only = covered - observed,
         observed_like_share = observed / rated) |>
  select(item_id, sushi, rated, observed, predicted_only, covered, observed_like_share)
write_csv(item_stats, file.path(tables, "catalog_items.csv"))

menu_summary = function(ids) {
  columns = match(ids, items$item_id)
  reached = catalog_reached(liked, columns)
  recorded = catalog_reached(observed, columns)
  all_rated = rowSums(rated[, columns, drop = FALSE]) == length(ids)
  confirmed_uncovered = sum(all_rated & !recorded)
  tibble(item_ids = paste(ids, collapse = " "), dishes = paste(items$sushi[columns], collapse = " | "),
         observed = sum(recorded), predicted_only = sum(reached & !recorded), covered = sum(reached),
         total = nrow(liked), upper = total - confirmed_uncovered, unknown = upper - observed,
         confirmed_uncovered = confirmed_uncovered)
}

summarize_menus = function(menus) {
  bind_cols(select(menus, -ids), map_dfr(menus$ids, menu_summary))
}

menus = catalog_select_menus(liked)
menus_out = summarize_menus(menus)
write_csv(menus_out, file.path(tables, "catalog_menus.csv"))
popularity_ids = menus |> filter(strategy == "Popularity") |> pull(ids)
joint_ids = menus |> filter(strategy == "Joint coverage") |> pull(ids)
turnover = map_dfr(1:10, function(size) {
  joint = catalog_reached(liked, match(joint_ids[[size]], items$item_id))
  popular = catalog_reached(liked, match(popularity_ids[[size]], items$item_id))
  tibble(size = size, both = sum(joint & popular), joint_only = sum(joint & !popular),
         popular_only = sum(popular & !joint), neither = sum(!joint & !popular))
})
write_csv(turnover, file.path(tables, "catalog_turnover.csv"))
observed_order = item_stats |> arrange(desc(observed_like_share), desc(rated), item_id) |> pull(item_id)
sensitivity = tibble(strategy = "Observed like share", size = 1:10,
                     ids = map(size, ~ head(observed_order, .x)),
                     method = "Like share among raters")
sensitivity = summarize_menus(sensitivity) |>
  left_join(menus_out |> filter(strategy == "Joint coverage") |>
              select(size, coverage_ceiling, certificate), by = "size") |>
  mutate(exact = covered == coverage_ceiling, certificate = if_else(exact, certificate, "Not certified"))
write_csv(sensitivity, file.path(tables, "catalog_sensitivity.csv"))

# Only diners losing their last like or gaining their first can change groups.
swaps = function(strategy, size, ids) {
  columns = match(ids, items$item_id)
  start = catalog_reached(liked, columns)
  map_dfr(columns, function(remove) {
    kept = setdiff(columns, remove)
    options = setdiff(seq_len(ncol(liked)), kept)
    kept_like = catalog_reached(liked, kept)
    kept_obs = catalog_reached(observed, kept)
    at_risk = start & !kept_like
    gained = colSums(liked[!start, options, drop = FALSE])
    lost = sum(at_risk) - colSums(liked[at_risk, options, drop = FALSE])
    recorded = sum(kept_obs) + colSums(observed[!kept_obs, options, drop = FALSE])
    reached = sum(start) + gained - lost
    tibble(strategy = strategy, size = size, remove_id = items$item_id[remove],
           add_id = items$item_id[options], observed = unname(recorded),
           predicted_only = unname(reached - recorded), covered = unname(reached),
           gained = unname(gained), lost = unname(lost))
  })
}
swap_table = pmap_dfr(select(menus, strategy, size, ids), swaps)
write_csv(swap_table, file.path(tables, "catalog_swaps.csv"))
