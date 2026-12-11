library(tidyverse)

development = readRDS("clean_data/catalog_development.rds")
items = read_csv("results/tables/catalog_items.csv", show_col_types = FALSE) |>
  select(item_id, sushi)
test_ratings = read_csv("clean_data/ratings.csv", show_col_types = FALSE) |>
  select(user_id, item_id, rating) |>
  filter(user_id %in% development$test_ids)
stopifnot(!anyDuplicated(development$test_ids),
          !any(as.character(development$test_ids) %in% rownames(development$probability)),
          setequal(test_ratings$user_id, development$test_ids),
          !anyDuplicated(select(test_ratings, user_id, item_id)),
          all(test_ratings$rating %in% 0:4))

test_scores = expand_grid(user_id = development$test_ids, item_id = items$item_id) |>
  left_join(test_ratings, by = c("user_id", "item_id"))

# An unrated dish may still be liked.
catalog_bounds = function(recommended_ids, popular_ids) {
  test_scores |>
    filter(item_id %in% union(recommended_ids, popular_ids)) |>
    mutate(
      recommended = item_id %in% recommended_ids,
      popular = item_id %in% popular_ids,
      liked = !is.na(rating) & rating >= 3,
      could_like = is.na(rating) | liked
    ) |>
    group_by(user_id) |>
    summarize(
      rec_all_rated = all(!is.na(rating[recommended])),
      pop_all_rated = all(!is.na(rating[popular])),
      rec_hit = any(recommended & liked), rec_possible = any(recommended & could_like),
      pop_hit = any(popular & liked), pop_possible = any(popular & could_like),
      rec_exclusive_possible = any(recommended & !popular & could_like),
      pop_exclusive_possible = any(popular & !recommended & could_like)
    ) |>
    mutate(
      # Only a dish exclusive to one menu can change the paired outcome.
      possible_gain = !pop_hit & rec_exclusive_possible,
      possible_loss = !rec_hit & pop_exclusive_possible,
      certain_gain = rec_hit & !pop_possible,
      certain_loss = pop_hit & !rec_possible,
      lower = certain_gain - possible_loss,
      upper = possible_gain - certain_loss
    ) |>
    summarize(
      test_n = n(),
      recommended_all_rated_n = sum(rec_all_rated), popular_all_rated_n = sum(pop_all_rated),
      recommended_lower_n = sum(rec_hit), recommended_upper_n = sum(rec_possible),
      recommended_known_miss_n = sum(!rec_possible),
      recommended_unknown_n = sum(!rec_hit & rec_possible),
      popular_lower_n = sum(pop_hit), popular_upper_n = sum(pop_possible),
      popular_known_miss_n = sum(!pop_possible), popular_unknown_n = sum(!pop_hit & pop_possible),
      difference_lower_n = sum(lower), difference_upper_n = sum(upper),
      difference_lower_pp = 100 * mean(lower), difference_upper_pp = 100 * mean(upper),
      certain_gain_n = sum(certain_gain), certain_loss_n = sum(certain_loss),
      certain_tie_n = sum(lower == 0 & upper == 0), uncertain_difference_n = sum(lower != upper)
    )
}

menu_names = function(ids) str_c(items$sushi[match(ids, items$item_id)], collapse = ", ")
menu_codes = function(ids) str_c(ids, collapse = "|")
fixed_menus = development$menus |>
  select(size, strategy, ids, method, exact) |>
  mutate(strategy = recode(strategy, "Joint coverage" = "recommended", "Popularity" = "popular")) |>
  pivot_wider(names_from = strategy, values_from = c(ids, method, exact)) |>
  arrange(size)
stopifnot(identical(as.integer(fixed_menus$size), 1:10),
          all(lengths(fixed_menus$ids_recommended) == fixed_menus$size),
          all(lengths(fixed_menus$ids_popular) == fixed_menus$size),
          all(unlist(fixed_menus$ids_recommended) %in% items$item_id),
          all(unlist(fixed_menus$ids_popular) %in% items$item_id))

heldout_menus = fixed_menus |>
  mutate(
    train_n = nrow(development$probability),
    recommended = map_chr(ids_recommended, menu_names),
    popular = map_chr(ids_popular, menu_names),
    recommended_ids = map_chr(ids_recommended, menu_codes),
    popular_ids = map_chr(ids_popular, menu_codes),
    counts = map2(ids_recommended, ids_popular, catalog_bounds)
  ) |>
  select(size, train_n, recommended, recommended_ids, popular, popular_ids,
         recommended_method = method_recommended, recommended_exact = exact_recommended, counts) |>
  unnest(counts) |>
  relocate(test_n, .after = train_n)

with(heldout_menus, stopifnot(
  test_n == length(development$test_ids),
  recommended_lower_n + recommended_unknown_n + recommended_known_miss_n == test_n,
  popular_lower_n + popular_unknown_n + popular_known_miss_n == test_n,
  certain_gain_n + certain_loss_n + certain_tie_n + uncertain_difference_n == test_n,
  difference_lower_n <= difference_upper_n,
  difference_lower_n >= recommended_lower_n - popular_upper_n,
  difference_upper_n <= recommended_upper_n - popular_lower_n
))
write_csv(heldout_menus, "results/tables/catalog_heldout_menus.csv")

# Compare the new and previous decision rules on the same independent diners.
# Only the two fixed menus enter this calculation; no missing rating is imputed.
three = filter(fixed_menus, size == 3L)
previous_ids = development$previous_three
model_comparison = bind_cols(
  tibble(train_n = nrow(development$probability),
         recommended = menu_names(three$ids_recommended[[1]]),
         previous = menu_names(previous_ids),
         recommended_ids = menu_codes(three$ids_recommended[[1]]),
         previous_ids = menu_codes(previous_ids)),
  catalog_bounds(three$ids_recommended[[1]], previous_ids) |>
    rename_with(~ sub("^popular_", "previous_", .x), starts_with("popular_"))
)
write_csv(model_comparison, "results/tables/catalog_menu_model_comparison.csv")
