library(tidyverse)

favorites = read_csv("clean_data/rankings.csv", show_col_types = FALSE) |>
  filter(rank <= 3) |>
  select(user_id, item_id)
items = read_csv("clean_data/items.csv", show_col_types = FALSE) |>
  semi_join(favorites, by = "item_id")

# Diners with the same three favorites count together for every menu.
diners = favorites |>
  arrange(user_id, item_id) |>
  group_by(user_id) |>
  summarize(pattern = str_c(item_id, collapse = ","))
pattern_items = favorites |>
  inner_join(diners, by = "user_id") |>
  distinct(pattern, item_id)

# Enumerate all menus in catalog order to break ties consistently.
menu_items = expand_grid(
  item_0 = 1:0, item_1 = 1:0, item_2 = 1:0, item_3 = 1:0, item_4 = 1:0,
  item_6 = 1:0, item_7 = 1:0, item_8 = 1:0, item_26 = 1:0, item_29 = 1:0
) |>
  mutate(menu_id = row_number()) |>
  pivot_longer(starts_with("item_"), names_to = "item_id", names_prefix = "item_",
               values_to = "included") |>
  filter(included == 1) |>
  mutate(item_id = as.integer(item_id)) |>
  select(menu_id, item_id)

stopifnot(setequal(menu_items$item_id, favorites$item_id))

menu_reach = menu_items |>
  inner_join(pattern_items, by = "item_id", relationship = "many-to-many") |>
  distinct(menu_id, pattern) |>
  mutate(hit = TRUE) |>
  complete(menu_id = unique(menu_items$menu_id), pattern = unique(diners$pattern), fill = list(hit = FALSE))

menu_details = menu_items |>
  left_join(items, by = "item_id") |>
  arrange(menu_id, item_id) |>
  group_by(menu_id) |>
  summarize(size = n(), dishes = str_c(sushi, collapse = ", "))

# Apply the same two selection rules to the full survey and the training diners.
rank_dishes = function(pattern_counts) {
  pattern_items |>
    inner_join(pattern_counts, by = "pattern") |>
    group_by(item_id) |>
    summarize(top_three = sum(diners)) |>
    arrange(desc(top_three), item_id)
}

score_menus = function(pattern_counts, popularity) {
  coverage = menu_reach |>
    inner_join(pattern_counts, by = "pattern") |>
    group_by(menu_id) |>
    summarize(covered = sum(diners[hit]))
  last_ranks = menu_items |>
    left_join(mutate(popularity, popularity_rank = row_number()), by = "item_id") |>
    group_by(menu_id) |>
    summarize(last_popularity_rank = max(popularity_rank))

  menu_details |>
    left_join(coverage, by = "menu_id") |>
    left_join(last_ranks, by = "menu_id") |>
    mutate(total = sum(pattern_counts$diners), coverage = covered / total)
}

choose_menus = function(scores) {
  popular = scores |>
    filter(last_popularity_rank == size) |>
    select(size, popular_menu_id = menu_id, popular_covered = covered,
           popular_coverage = coverage)

  scores |>
    group_by(size) |>
    filter(covered == max(covered)) |>
    mutate(tied_best = n()) |>
    filter(menu_id == min(menu_id)) |>
    ungroup() |>
    select(size, optimized_menu_id = menu_id, optimized_covered = covered,
           total, optimized_coverage = coverage, tied_best) |>
    left_join(popular, by = "size") |>
    mutate(additional_people = optimized_covered - popular_covered) |>
    select(size, optimized_menu_id, popular_menu_id, optimized_covered, popular_covered,
           total, optimized_coverage, popular_coverage, additional_people, tied_best)
}

pattern_counts = count(diners, pattern, name = "diners")
item_popularity = rank_dishes(pattern_counts) |>
  left_join(items, by = "item_id") |>
  mutate(total = nrow(diners), top_three_share = top_three / total) |>
  select(item_id, sushi, top_three, total, top_three_share)
menus = score_menus(pattern_counts, item_popularity)
comparison = choose_menus(menus)

# Overlap between pairs of dishes
pair_choices = crossing(first_id = items$item_id, second_id = items$item_id) |>
  filter(first_id < second_id)
item_reach = menu_items |>
  inner_join(filter(menus, size == 1) |> select(menu_id), by = "menu_id") |>
  inner_join(menu_reach, by = "menu_id") |>
  select(item_id, pattern, hit)
pairs = pair_choices |>
  inner_join(rename(item_reach, first_id = item_id, first_hit = hit),
             by = "first_id", relationship = "many-to-many") |>
  inner_join(rename(item_reach, second_id = item_id, second_hit = hit),
             by = c("second_id", "pattern")) |>
  left_join(pattern_counts, by = "pattern") |>
  group_by(first_id, second_id) |>
  summarize(first_only = sum(diners[first_hit & !second_hit]),
            both = sum(diners[first_hit & second_hit]),
            second_only = sum(diners[!first_hit & second_hit]),
            neither = sum(diners[!first_hit & !second_hit]), .groups = "drop") |>
  left_join(rename(items, first_id = item_id, first = sushi), by = "first_id") |>
  left_join(rename(items, second_id = item_id, second = sushi), by = "second_id") |>
  select(first_id, first, second_id, second, first_only, both, second_only, neither)

# Gains and losses for custom menus
reference = comparison |>
  select(size, recommended = optimized_menu_id, popular = popular_menu_id) |>
  pivot_longer(-size, names_to = "strategy", values_to = "menu_id") |>
  inner_join(menu_reach, by = "menu_id", relationship = "many-to-many") |>
  select(size, strategy, pattern, reference_hit = hit)
custom = menu_reach |>
  left_join(select(menus, menu_id, size), by = "menu_id") |>
  left_join(pattern_counts, by = "pattern") |>
  inner_join(reference, by = c("size", "pattern"), relationship = "many-to-many") |>
  group_by(menu_id, size, strategy) |>
  summarize(both = sum(diners[hit & reference_hit]),
            gained = sum(diners[hit & !reference_hit]),
            lost = sum(diners[!hit & reference_hit]),
            neither = sum(diners[!hit & !reference_hit]), .groups = "drop")
turnover = custom |>
  inner_join(select(comparison, size, menu_id = optimized_menu_id), by = c("size", "menu_id")) |>
  filter(strategy == "popular") |>
  select(size, both, recommended_only = gained, popular_only = lost, neither) |>
  arrange(size)

# Select both menus on 4,000 diners and evaluate them on the remaining 1,000.
set.seed(8105)
train_diners = sample_frac(diners, size = 0.8)
test_diners = anti_join(diners, train_diners, by = "user_id")
train_counts = count(train_diners, pattern, name = "diners")
train_menus = score_menus(train_counts, rank_dishes(train_counts))
chosen = choose_menus(train_menus) |>
  select(size, recommended_menu_id = optimized_menu_id, popular_menu_id) |>
  left_join(select(menu_details, recommended_menu_id = menu_id, recommended = dishes),
            by = "recommended_menu_id") |>
  left_join(select(menu_details, popular_menu_id = menu_id, popular = dishes),
            by = "popular_menu_id") |>
  select(size, recommended_menu_id, recommended, popular_menu_id, popular)
test_results = chosen |>
  select(size, recommended_menu_id, popular_menu_id) |>
  inner_join(rename(menu_reach, recommended_menu_id = menu_id, recommended_hit = hit),
             by = "recommended_menu_id") |>
  inner_join(rename(menu_reach, popular_menu_id = menu_id, popular_hit = hit),
             by = c("popular_menu_id", "pattern")) |>
  inner_join(test_diners, by = "pattern", relationship = "many-to-many") |>
  arrange(size, user_id)

# Resample test diners with their two menu outcomes paired.
set.seed(8106)
bootstrap_rows = replicate(2000, sample.int(nrow(test_diners), replace = TRUE), simplify = FALSE)
bootstrap_difference = function(difference) {
  draws = map_dbl(bootstrap_rows, function(rows) mean(difference[rows]) * 100)
  interval = quantile(draws, c(.025, .975), names = FALSE)
  tibble(lower_pp = interval[1], upper_pp = interval[2])
}
holdout = test_results |>
  group_by(size) |>
  summarize(train_n = nrow(train_diners), test_n = n(),
            recommended_covered = sum(recommended_hit), popular_covered = sum(popular_hit),
            recommended_coverage = mean(recommended_hit), popular_coverage = mean(popular_hit),
            both = sum(recommended_hit & popular_hit), gained = sum(recommended_hit & !popular_hit),
            lost = sum(!recommended_hit & popular_hit), neither = sum(!recommended_hit & !popular_hit),
            difference_pp = 100 * mean(recommended_hit - popular_hit),
            bootstrap_difference(recommended_hit - popular_hit)) |>
  left_join(chosen, by = "size") |>
  relocate(recommended_menu_id, recommended, popular_menu_id, popular, .after = test_n)

stopifnot(
  nrow(pairs) == choose(nrow(items), 2),
  all(with(pairs, first_only + both + second_only + neither) == nrow(diners)),
  nrow(custom) == 2 * nrow(menus),
  all(with(custom, both + gained + lost + neither) == nrow(diners)),
  all(with(left_join(custom, menus, by = c("menu_id", "size")), both + gained == covered)),
  all(with(left_join(turnover, comparison, by = "size"), recommended_only - popular_only == additional_people)),
  all(holdout$test_n == nrow(test_diners)), nrow(holdout) == 10,
  all(with(holdout, both + gained + lost + neither == test_n))
)

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
menus |>
  select(menu_id, size, covered, total, coverage, dishes) |>
  write_csv("results/tables/menus.csv")
write_csv(menu_items, "results/tables/menu_items.csv")
write_csv(comparison, "results/tables/menu_comparison.csv")
write_csv(item_popularity, "results/tables/item_popularity.csv")
write_csv(pairs, "results/tables/shared_pairs.csv")
write_csv(turnover, "results/tables/shared_turnover.csv")
write_csv(holdout, "results/tables/shared_holdout.csv")
write_csv(custom, "results/tables/shared_custom.csv")
