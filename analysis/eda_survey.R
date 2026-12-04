
# ============================================================
# EDA: Rating Distribution and 100-Sushi Item Features
# File: analysis/eda_survey.R
# Branch: feat/eda
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. Set up directories
# ------------------------------------------------------------

table_dir <- "results/tables"

if (!dir.exists(table_dir)) {
  dir.create(table_dir, recursive = TRUE)
}

# ------------------------------------------------------------
# 2. Read cleaned data
# ------------------------------------------------------------

ratings <- read_csv(
  "clean_data/ratings.csv",
  show_col_types = FALSE
)

rankings <- read_csv(
  "clean_data/rankings.csv",
  show_col_types = FALSE
)

items <- read_csv(
  "clean_data/items.csv",
  show_col_types = FALSE
)

users <- read_csv(
  "clean_data/users.csv",
  show_col_types = FALSE
)

# Existing item-level rating summary, used for cross-checking
item_ratings <- read_csv(
  file.path(table_dir, "item_ratings.csv"),
  show_col_types = FALSE
)

# Original sushi attributes: 100 rows, 9 columns, no header
sushi_attributes <- read_tsv(
  "raw/sushi3-2016/sushi3.idata",
  col_names = FALSE,
  show_col_types = FALSE
)

names(sushi_attributes) <- c(
  "item_id",
  "japanese",
  "style",
  "major",
  "minor",
  "heaviness",
  "eat_freq",
  "price",
  "shop_freq"
)

# ------------------------------------------------------------
# 3. Clean long or awkward sushi names
# ------------------------------------------------------------

name_corrections <- tribble(
  ~item_id, ~sushi_clean,
  23, "Gizzard Shad",
  36, "Flounder Fin Meat",
  37, "Minced Fatty Tuna with Scallions",
  48, "Plum and Perilla Roll",
  49, "Herring Roe on Kelp",
  61, "Minced Fatty Tuna and Scallion Roll",
  67, "Sea Eel and Cucumber Roll",
  75, "Squid and Fermented Bean",
  76, "Soy-Marinated Tuna",
  77, "Clam Mantle",
  80, "Wakame Stem (Mekabu)",
  81, "Kelp Bass (Kue)",
  82, "Spanish Mackerel",
  83, "Raw Chicken Tender",
  86, "Clam Mantle and Cucumber Roll",
  89, "Scaled Sardine",
  91, "Pressed Mackerel (Battera)",
  94, "Sea Urchin and Jellyfish",
  96, "Yellowtail Amberjack"
)

items_clean <- items |>
  left_join(name_corrections, by = "item_id") |>
  mutate(
    sushi = coalesce(sushi_clean, sushi)
  ) |>
  select(item_id, sushi)

# ------------------------------------------------------------
# 4. Create rating distribution table
# ------------------------------------------------------------

eda_rating_dist <- ratings |>
  count(rating, name = "n_ratings") |>
  complete(
    rating = 0:4,
    fill = list(n_ratings = 0L)
  ) |>
  arrange(rating) |>
  mutate(
    share = n_ratings / sum(n_ratings),
    is_like = rating >= 3
  ) |>
  select(rating, n_ratings, share, is_like)

# Pooled positive rating share: ratings 3 and 4
pooled_like_share <- ratings |>
  summarise(
    value = mean(rating >= 3)
  ) |>
  pull(value)

# ------------------------------------------------------------
# 5. Calculate item-level rating features
# ------------------------------------------------------------

item_rating_summary <- ratings |>
  group_by(item_id) |>
  summarise(
    n_ratings = n(),
    n_liked = sum(rating >= 3),
    mean_rating = mean(rating),
    like_share = mean(rating >= 3),
    .groups = "drop"
  )

# Cross-check against the team's existing item_ratings.csv
item_rating_check <- item_rating_summary |>
  inner_join(
    item_ratings |>
      select(item_id, n_ratings, n_liked),
    by = "item_id",
    suffix = c("_new", "_existing")
  )

stopifnot(
  nrow(item_rating_check) == 100,
  all(item_rating_check$n_ratings_new ==
        item_rating_check$n_ratings_existing),
  all(item_rating_check$n_liked_new ==
        item_rating_check$n_liked_existing)
)

# ------------------------------------------------------------
# 6. Join item names and original sushi attributes
# ------------------------------------------------------------

eda_item_features <- item_rating_summary |>
  left_join(items_clean, by = "item_id") |>
  left_join(sushi_attributes, by = "item_id") |>
  mutate(
    # Empirical Bayes shrinkage toward the pooled like share
    eb_like_share = (
      n_liked + 30 * pooled_like_share
    ) / (
      n_ratings + 30
    ),
    
    # Rank items from highest to lowest popularity
    raw_like_rank = min_rank(desc(like_share)),
    eb_like_rank = min_rank(desc(eb_like_share)),
    
    # Human-readable labels for original codes
    style_label = case_when(
      style == 0 ~ "Roll",
      style == 1 ~ "Other",
      TRUE ~ NA_character_
    ),
    
    major_label = case_when(
      major == 0 ~ "Seafood",
      major == 1 ~ "Non-seafood",
      TRUE ~ NA_character_
    ),
    
    # Keep minor as its original code.
    # The assignment does not provide a verified English
    # label mapping for all 12 minor categories.
    minor_label = paste("Minor category", minor)
  ) |>
  select(
    item_id,
    japanese,
    sushi,
    n_ratings,
    n_liked,
    mean_rating,
    like_share,
    eb_like_share,
    raw_like_rank,
    eb_like_rank,
    style_label,
    major_label,
    minor,
    minor_label,
    heaviness,
    eat_freq,
    price,
    shop_freq
  ) |>
  arrange(item_id)

# ------------------------------------------------------------
# 7. Save output tables
# ------------------------------------------------------------

write_csv(
  eda_rating_dist,
  file.path(table_dir, "eda_rating_dist.csv")
)

write_csv(
  eda_item_features,
  file.path(table_dir, "eda_item_features.csv")
)

# ------------------------------------------------------------
# 8. Self-checks required by the assignment
# ------------------------------------------------------------

expected_rating_counts <- c(
  3998L, 4585L, 11311L, 11339L, 18767L
)

stopifnot(
  nrow(eda_rating_dist) == 5,
  identical(
    eda_rating_dist$n_ratings,
    expected_rating_counts
  ),
  sum(eda_rating_dist$n_ratings) == 50000,
  abs(pooled_like_share - 0.60212) < 1e-8
)

stopifnot(
  nrow(eda_item_features) == 100,
  n_distinct(eda_item_features$item_id) == 100,
  !anyNA(eda_item_features),
  min(eda_item_features$n_ratings) == 50,
  max(eda_item_features$n_ratings) == 1546,
  median(eda_item_features$n_ratings) == 335,
  abs(mean(eda_item_features$like_share) - 0.5021) < 0.002
)

exposure_correlation <- cor(
  eda_item_features$shop_freq,
  eda_item_features$n_ratings
)

stopifnot(
  abs(exposure_correlation - 0.9970) < 0.005
)

# Check the expected feature correlations
price_correlation <- cor(
  eda_item_features$price,
  eda_item_features$like_share
)

heaviness_correlation <- cor(
  eda_item_features$heaviness,
  eda_item_features$like_share
)

stopifnot(
  abs(price_correlation - 0.41) < 0.08,
  abs(heaviness_correlation - (-0.23)) < 0.08
)

# ------------------------------------------------------------
# 9. Print a concise completion summary
# ------------------------------------------------------------

cat("\nEDA script completed successfully!\n")

cat(
  "Total ratings:",
  sum(eda_rating_dist$n_ratings),
  "\n"
)

cat(
  "Pooled like share:",
  round(pooled_like_share * 100, 2),
  "%\n"
)

cat(
  "Number of sushi items:",
  nrow(eda_item_features),
  "\n"
)

cat(
  "Mean item-level like share:",
  round(mean(eda_item_features$like_share) * 100, 2),
  "%\n"
)

cat(
  "Exposure correlation:",
  round(exposure_correlation, 4),
  "\n"
)

cat(
  "Price-like share correlation:",
  round(price_correlation, 4),
  "\n"
)

cat(
  "Heaviness-like share correlation:",
  round(heaviness_correlation, 4),
  "\n"
)

cat("\nOutput files saved in results/tables/:\n")
cat("- eda_rating_dist.csv\n")
cat("- eda_item_features.csv\n")

