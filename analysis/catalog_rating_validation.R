library(tidyverse)

hidden = readRDS("clean_data/catalog_development.rds")$hidden_test
shared_ids = read_csv("results/tables/item_popularity.csv", show_col_types = FALSE) |>
  pull(item_id)
stopifnot(all(count(hidden, user_id)$n == 5), !anyNA(hidden))

# Within each test diner, build baskets from one to five of their hidden dishes.
set.seed(8110)
baskets = hidden |>
  arrange(user_id, item_id) |>
  group_by(user_id) |>
  slice_sample(prop = 1) |>
  mutate(size = row_number(), actual = cumany(rating >= 3), estimated = cumany(predicted >= 3)) |>
  group_by(size) |>
  summarize(diners = n(), actual = sum(actual), estimated = sum(estimated),
            .groups = "drop")
write_csv(baskets, "results/tables/catalog_baskets.csv")

# Resample whole test diners to compare prediction errors.
errors = hidden |>
  filter(!item_id %in% shared_ids) |>
  group_by(user_id) |>
  summarize(n_ratings = n(), selected = sum((rating - predicted)^2),
            dish_mean = sum((rating - dish_mean)^2), b_only = sum((rating - B_only)^2)) |>
  right_join(distinct(hidden, user_id), by = "user_id") |>
  mutate(across(c(n_ratings, selected, dish_mean, b_only), ~ replace_na(.x, 0))) |>
  arrange(user_id)

set.seed(8111)
samples = replicate(2000, sample.int(nrow(errors), replace = TRUE), simplify = FALSE)
rmse_gain = function(baseline) {
  difference = function(rows) {
    n = sum(errors$n_ratings[rows])
    sqrt(sum(baseline[rows]) / n) - sqrt(sum(errors$selected[rows]) / n)
  }
  draws = map_dbl(samples, difference)
  interval = quantile(draws, c(.025, .975), names = FALSE)
  tibble(improvement = difference(seq_len(nrow(errors))), lower = interval[1], upper = interval[2])
}
bind_rows("Dish mean" = rmse_gain(errors$dish_mean), "B-only rating" = rmse_gain(errors$b_only),
          .id = "compared_with") |>
  write_csv("results/tables/catalog_rmse_intervals.csv")
