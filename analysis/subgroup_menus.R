library(tidyverse)

# Load cleaned data
rankings = read_csv("clean_data/rankings.csv", show_col_types = FALSE)
users = read_csv("clean_data/users.csv", show_col_types = FALSE)
items = read_csv("clean_data/items.csv", show_col_types = FALSE)
# Prepare demographic groups
users = users |>
  mutate(
    region = case_when(
      current_east_west == 0 ~ "East Japan",
      current_east_west == 1 ~ "West Japan"
    ),
    age = case_when(
      age_group %in% c("15-19", "20-29") ~ "Under 30",
      age_group %in% c("30-39", "40-49") ~ "30-49",
      age_group %in% c("50-59", "60+") ~ "50+"
    ),
    gender = str_to_title(gender)
  )

# Combine rankings and demographic data
subgroup_data = rankings |>
  left_join(
    users |> select(user_id, region, gender, age),
    by = "user_id"
  ) |>
  left_join(items, by = "item_id") |>
  mutate(liked = rank <= 3)
# Test differences in sushi preferences across demographic groups
dish_tests = subgroup_data |>
  pivot_longer(
    cols = c(region, gender, age),
    names_to = "dimension",
    values_to = "subgroup"
  ) |>
  mutate(dimension = str_to_title(dimension)) |>
  group_by(dimension, item_id, sushi) |>
  group_modify(\(.x, .y) {
    
    test = chisq.test(
      table(.x$subgroup, .x$liked),
      correct = FALSE
    )
    
    group_rates = .x |>
      group_by(subgroup) |>
      summarize(
        like_share = mean(liked),
        .groups = "drop"
      )
    
    tibble(
      group_summary = paste(
        group_rates$subgroup,
        sprintf("%.1f%%", 100 * group_rates$like_share),
        collapse = "; "
      ),
      max_diff_pp = 100 * (
        max(group_rates$like_share) -
          min(group_rates$like_share)
      ),
      chisq_stat = unname(test$statistic),
      df = unname(test$parameter),
      p_value = test$p.value
    )
  }) |>
  ungroup() |>
  group_by(dimension) |>
  mutate(q_value = p.adjust(p_value, method = "BH")) |>
  ungroup() |>
  mutate(dataset = "Set A", .before = 1) |>
  arrange(dimension, q_value)

# Save results
stopifnot(nrow(dish_tests) == 30)

write_csv(
  dish_tests,
  "results/tables/subgroup_dish_tests.csv"
)
# Create a user-level preference table
subgroup_wide = subgroup_data |>
  select(user_id, item_id, liked) |>
  pivot_wider(
    names_from = item_id,
    names_prefix = "item_",
    values_from = liked
  ) |>
  arrange(user_id)

# Split data into training and testing sets
set.seed(8105)

sub_train = sample_frac(subgroup_wide, size = 0.8)

sub_test = anti_join(
  subgroup_wide,
  sub_train,
  by = "user_id"
)

# Generate all possible three-dish menus
dish_ids_sub = sort(unique(subgroup_data$item_id))

menu_combinations = combn(
  dish_ids_sub,
  3,
  simplify = FALSE
)

# Check whether each diner is covered by a menu
menu_hit = function(data, menu) {
  
  selected = data |>
    select(all_of(paste0("item_", menu)))
  
  rowSums(selected) > 0
}

# Find the menu with the highest coverage
best_menu = function(data) {
  
  coverage = map_dbl(
    menu_combinations,
    \(menu) mean(menu_hit(data, menu))
  )
  
  menu_combinations[[which.max(coverage)]]
}

# Select the optimal general menu
general_menu = best_menu(sub_train)

general_menu_names = items |>
  filter(item_id %in% general_menu) |>
  arrange(item_id) |>
  pull(sushi)

# Add demographic information to training and testing sets
sub_train = sub_train |>
  left_join(
    users |> select(user_id, region, gender, age),
    by = "user_id"
  )

sub_test = sub_test |>
  left_join(
    users |> select(user_id, region, gender, age),
    by = "user_id"
  )

# Define demographic subgroups
subgroups = tibble(
  dimension = c(
    "Region", "Region",
    "Gender", "Gender",
    "Age", "Age", "Age"
  ),
  subgroup = c(
    "East Japan", "West Japan",
    "Male", "Female",
    "Under 30", "30-49", "50+"
  )
)

# Paired bootstrap confidence interval
bootstrap_ci = function(local_hit, general_hit) {
  
  differences = as.numeric(local_hit) -
    as.numeric(general_hit)
  
  boot_diff = replicate(2000, {
    mean(
      sample(
        differences,
        size = length(differences),
        replace = TRUE
      )
    ) * 100
  })
  
  quantile(
    boot_diff,
    probs = c(0.025, 0.975),
    names = FALSE
  )
}

# Convert menu IDs into sushi names
menu_label = function(menu) {
  items |>
    filter(item_id %in% menu) |>
    arrange(item_id) |>
    pull(sushi) |>
    paste(collapse = ", ")
}

# Evaluate subgroup-specific menus
set.seed(8106)

menu_eval = map2_dfr(
  subgroups$dimension,
  subgroups$subgroup,
  function(dimension, subgroup) {
    
    group_var = str_to_lower(dimension)
    
    train_group = sub_train |>
      filter(.data[[group_var]] == subgroup)
    
    test_group = sub_test |>
      filter(.data[[group_var]] == subgroup)
    
    local_menu = best_menu(train_group)
    
    local_hit = menu_hit(test_group, local_menu)
    general_hit = menu_hit(test_group, general_menu)
    
    ci = bootstrap_ci(local_hit, general_hit)
    
    tibble(
      dimension = dimension,
      subgroup = subgroup,
      train_n = nrow(train_group),
      test_n = nrow(test_group),
      local_menu = menu_label(local_menu),
      general_menu = menu_label(general_menu),
      same_as_general = local_menu == general_menu,
      local_covered = sum(local_hit),
      general_covered = sum(general_hit),
      local_coverage = mean(local_hit),
      general_coverage = mean(general_hit),
      diff_vs_general_pp = 100 * (
        mean(local_hit) - mean(general_hit)
      ),
      lower_pp = ci[1],
      upper_pp = ci[2]
    )
  }
)
# Check subgroup results
stopifnot(
  nrow(menu_eval) == 7,
  sum(menu_eval$test_n[
    menu_eval$dimension == "Region"
  ]) == 1000,
  sum(menu_eval$test_n[
    menu_eval$dimension == "Gender"
  ]) == 1000,
  sum(menu_eval$test_n[
    menu_eval$dimension == "Age"
  ]) == 1000,
  all(menu_eval$same_as_general[
    menu_eval$dimension == "Region"
  ])
)

# Save subgroup menu evaluation
write_csv(
  menu_eval,
  "results/tables/subgroup_menu_eval.csv"
)

# Sensitivity analysis for different preference thresholds

popular_menu = subgroup_data |>
  filter(user_id %in% sub_train$user_id) |>
  group_by(item_id) |>
  summarize(
    n_liked = sum(liked),
    .groups = "drop"
  ) |>
  arrange(desc(n_liked), item_id) |>
  slice_head(n = 3) |>
  pull(item_id)

threshold_coverage = function(data, menu, threshold) {
  data |>
    group_by(user_id) |>
    summarize(
      covered = any(
        item_id %in% menu & rank <= threshold
      ),
      .groups = "drop"
    ) |>
    summarize(coverage = mean(covered)) |>
    pull(coverage)
}

sensitivity_results = map_dfr(2:4, function(k) {
  
  test_data = subgroup_data |>
    filter(user_id %in% sub_test$user_id)
  
  tibble(
    threshold = k,
    optimized_coverage = threshold_coverage(
      subgroup_data, general_menu, k
    ),
    popular_coverage = threshold_coverage(
      subgroup_data, popular_menu, k
    ),
    test_optimized = threshold_coverage(
      test_data, general_menu, k
    ),
    test_popular = threshold_coverage(
      test_data, popular_menu, k
    )
  )
}) |>
  mutate(
    improvement_pp = 100 * (
      optimized_coverage - popular_coverage
    ),
    test_improvement_pp = 100 * (
      test_optimized - test_popular
    )
  )

stopifnot(nrow(sensitivity_results) == 3)

write_csv(
  sensitivity_results,
  "results/tables/subgroup_sensitivity.csv"
)

# Regional preference differences in Set B
ratings = read_csv(
  "clean_data/ratings.csv",
  show_col_types = FALSE
)

regional_ratings = ratings |>
  filter(rating %in% 0:4) |>
  left_join(
    users |> select(user_id, region),
    by = "user_id"
  ) |>
  left_join(items, by = "item_id") |>
  mutate(liked = rating >= 3)

# Calculate regional rating counts and preference rates
regional_summary = regional_ratings |>
  group_by(item_id, sushi, region) |>
  summarize(
    n_ratings = n(),
    n_liked = sum(liked),
    like_share = mean(liked),
    .groups = "drop"
  ) |>
  group_by(item_id, sushi) |>
  filter(
    n_distinct(region) == 2,
    all(n_ratings >= 40)
  ) |>
  ungroup()

# Chi-square tests for regional differences
set_b_tests = regional_summary |>
  group_by(item_id, sushi) |>
  group_modify(\(.x, .y) {
    
    test = chisq.test(
      cbind(
        .x$n_liked,
        .x$n_ratings - .x$n_liked
      ),
      correct = FALSE
    )
    
    tibble(
      group_summary = paste(
        .x$region,
        sprintf("%.1f%%", 100 * .x$like_share),
        collapse = "; "
      ),
      max_diff_pp = 100 * (
        max(.x$like_share) -
          min(.x$like_share)
      ),
      chisq_stat = unname(test$statistic),
      df = unname(test$parameter),
      p_value = test$p.value
    )
  }) |>
  ungroup() |>
  mutate(
    q_value = p.adjust(p_value, method = "BH"),
    dataset = "Set B",
    dimension = "Region"
  ) |>
  arrange(p_value, item_id) |>
  slice_head(n = 5) |>
  select(all_of(names(dish_tests)))

# Combine Set A and Set B results
dish_tests_all = bind_rows(
  dish_tests,
  set_b_tests
)

stopifnot(
  nrow(set_b_tests) == 5,
  nrow(dish_tests_all) == 35
)

write_csv(
  dish_tests_all,
  "results/tables/subgroup_dish_tests.csv"
)

# Migration analysis
migration_users = users |>
  mutate(
    migration_group = case_when(
      childhood_east_west == 0 &
        current_east_west == 0 ~ "Stayed East",
      childhood_east_west == 1 &
        current_east_west == 1 ~ "Stayed West",
      childhood_east_west == 1 &
        current_east_west == 0 ~ "West to East",
      childhood_east_west == 0 &
        current_east_west == 1 ~ "East to West"
    )
  ) |>
  select(user_id, migration_group)

# Number of respondents in each migration group
migration_counts = migration_users |>
  count(migration_group, name = "n_users")

# Set A preferences and general menu coverage
migration_rankings = subgroup_data |>
  left_join(migration_users, by = "user_id") |>
  group_by(user_id, migration_group) |>
  summarize(
    salmon_roe = any(
      sushi == "Salmon Roe" & liked
    ),
    squid = any(
      sushi == "Squid" & liked
    ),
    covered = any(
      item_id %in% general_menu & liked
    ),
    .groups = "drop"
  ) |>
  group_by(migration_group) |>
  summarize(
    salmon_roe_share = mean(salmon_roe),
    squid_share = mean(squid),
    general_coverage = mean(covered),
    .groups = "drop"
  )

# Set B fermented bean preferences
migration_ratings = regional_ratings |>
  filter(sushi %in% c(
    "Fermented Bean",
    "Fermented Bean Roll"
  )) |>
  left_join(migration_users, by = "user_id") |>
  group_by(migration_group) |>
  summarize(
    fermented_bean_n = n(),
    fermented_bean_share = mean(liked),
    .groups = "drop"
  )

# Combine migration results
migration_results = migration_counts |>
  left_join(
    migration_rankings,
    by = "migration_group"
  ) |>
  left_join(
    migration_ratings,
    by = "migration_group"
  ) |>
  mutate(
    migration_group = factor(
      migration_group,
      levels = c(
        "Stayed East",
        "Stayed West",
        "West to East",
        "East to West"
      )
    )
  ) |>
  arrange(migration_group)

# Check results
stopifnot(
  nrow(migration_results) == 4,
  sum(migration_results$n_users) == 5000,
  identical(
    as.integer(migration_results$n_users),
    c(3145L, 1439L, 303L, 113L)
  ),
  !anyNA(migration_results)
)

# Save migration analysis
write_csv(
  migration_results,
  "results/tables/subgroup_migration.csv"
)
# Load sushi attributes for constrained menu analysis
sushi_attributes = read_tsv(
  "raw/sushi3-2016/sushi3.idata",
  col_names = FALSE,
  show_col_types = FALSE
) |>
  select(
    item_id = X1,
    major = X4,
    minor = X5,
    price = X8
  )

subgroup_attributes = items |>
  left_join(sushi_attributes, by = "item_id") |>
  filter(item_id %in% dish_ids_sub)

stopifnot(
  nrow(subgroup_attributes) == 10,
  !anyNA(subgroup_attributes)
)

# Evaluate all three-dish menus under different constraints
constrained_candidates = map_dfr(
  menu_combinations,
  function(menu_ids) {
    
    attributes = subgroup_attributes |>
      filter(item_id %in% menu_ids)
    
    tibble(
      menu = menu_label(menu_ids),
      total_price = sum(attributes$price),
      covered = sum(menu_hit(subgroup_wide, menu_ids)),
      coverage = mean(menu_hit(subgroup_wide, menu_ids)),
      shellfish_free = !any(
        attributes$minor %in% c(4, 6)
      ),
      has_non_seafood = any(attributes$major == 1),
      within_budget = sum(attributes$price) <= 6
    )
  }
)

stopifnot(nrow(constrained_candidates) == 120)

# Select the highest-coverage menu for each scenario
select_best = function(data, scenario_name) {
  data |>
    arrange(desc(coverage), total_price) |>
    slice_head(n = 1) |>
    mutate(scenario = scenario_name, .before = 1)
}

constrained_results = bind_rows(
  
  select_best(
    constrained_candidates,
    "Unconstrained"
  ),
  
  select_best(
    constrained_candidates |>
      filter(menu == menu_label(popular_menu)),
    "Popularity-based"
  ),
  
  select_best(
    constrained_candidates |>
      filter(shellfish_free),
    "Shellfish exclusion"
  ),
  
  select_best(
    constrained_candidates |>
      filter(has_non_seafood),
    "At least one non-seafood dish"
  ),
  
  select_best(
    constrained_candidates |>
      filter(within_budget),
    "Budget <= 6"
  )
) |>
  select(
    scenario,
    menu,
    total_price,
    covered,
    coverage
  ) |>
  mutate(
    coverage_change_pp = 100 * (
      coverage - first(coverage)
    )
  )

stopifnot(nrow(constrained_results) == 5)

write_csv(
  constrained_results,
  "results/tables/subgroup_constrained_menus.csv"
)

# Identify Pareto-optimal menus
pareto_results = constrained_candidates |>
  mutate(
    pareto_optimal = map2_lgl(
      total_price,
      covered,
      function(p, n) {
        !any(
          constrained_candidates$total_price <= p &
            constrained_candidates$covered >= n &
            (
              constrained_candidates$total_price < p |
                constrained_candidates$covered > n
            )
        )
      }
    )
  ) |>
  arrange(total_price)

write_csv(
  pareto_results,
  "results/tables/subgroup_pareto.csv"
)
