
# ============================================================
# analysis/eda_survey.R
# Division 1: Data Exploration and Sushi Item Profiles
# ============================================================

library(tidyverse)

# 1. Set paths ------------------------------------------------

results_dir <- "results/tables"

dir.create(
  results_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Read input data ------------------------------------------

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

# Sushi attributes:
# X1 = item_id
# X2 = Japanese name
# X3 = style
# X4 = major
# X5 = minor
# X6 = heaviness
# X7 = eat_freq
# X8 = price
# X9 = shop_freq

sushi_attributes <- read_tsv(
  "raw/sushi3-2016/sushi3.idata",
  col_names = FALSE,
  show_col_types = FALSE
) |>
  transmute(
    item_id = as.integer(X1),
    japanese = as.character(X2),
    style = as.integer(X3),
    major = as.integer(X4),
    minor = as.integer(X5),
    heaviness = as.numeric(X6),
    eat_freq = as.numeric(X7),
    price = as.numeric(X8),
    shop_freq = as.numeric(X9)
  )

# 3. Clean sushi names ----------------------------------------

# Short English names specified in the project plan

name_fixes <- c(
  "23" = "Gizzard Shad",
  "36" = "Flounder Fin Meat",
  "37" = "Minced Fatty Tuna with Scallions",
  "48" = "Plum and Perilla Roll",
  "49" = "Herring Roe on Kelp",
  "61" = "Minced Fatty Tuna and Scallion Roll",
  "67" = "Sea Eel and Cucumber Roll",
  "75" = "Squid and Fermented Bean",
  "76" = "Soy-Marinated Tuna",
  "77" = "Clam Mantle",
  "80" = "Wakame Stem (Mekabu)",
  "81" = "Kelp Bass (Kue)",
  "82" = "Spanish Mackerel",
  "83" = "Raw Chicken Tender",
  "86" = "Clam Mantle and Cucumber Roll",
  "89" = "Scaled Sardine",
  "91" = "Pressed Mackerel (Battera)",
  "94" = "Sea Urchin and Jellyfish",
  "96" = "Yellowtail Amberjack"
)

items <- items |>
  mutate(
    sushi = coalesce(
      unname(name_fixes[as.character(item_id)]),
      sushi
    )
  )

# 4. Rating distribution --------------------------------------

eda_rating_dist <- ratings |>
  count(rating, name = "n_ratings") |>
  complete(
    rating = 0:4,
    fill = list(n_ratings = 0)
  ) |>
  arrange(rating) |>
  mutate(
    share = n_ratings / sum(n_ratings),
    is_like = rating >= 3
  )

# Pooled positive-rating share:
# All individual ratings receive equal weight.

pooled_like_share <- sum(
  eda_rating_dist$n_ratings[
    eda_rating_dist$rating >= 3
  ]
) / sum(eda_rating_dist$n_ratings)

# 5. Item-level rating summaries ------------------------------

item_rating_summary <- ratings |>
  group_by(item_id) |>
  summarise(
    n_ratings = n(),
    n_liked = sum(rating >= 3),
    mean_rating = mean(rating),
    like_share = mean(rating >= 3),
    .groups = "drop"
  )

# 6. Combine item names and sushi attributes ------------------

eda_item_features <- items |>
  left_join(
    item_rating_summary,
    by = "item_id"
  ) |>
  left_join(
    sushi_attributes,
    by = "item_id"
  ) |>
  mutate(
    # Empirical Bayes shrinkage
    eb_like_share = (
      n_liked + 30 * pooled_like_share
    ) / (
      n_ratings + 30
    ),
    
    # Rank by the number of observed positive ratings
    raw_like_rank = min_rank(desc(n_liked)),
    
    # Rank by the EB-adjusted like share
    eb_like_rank = min_rank(desc(eb_like_share)),
    
    # Convert original categorical codes into labels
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
    
    # The exact ingredient-name mapping is not yet verified.
    # Keep the original 0-11 codes and use transparent labels.
    minor_label = paste(
      "Minor category",
      minor
    )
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


# 7. Major-category summary ---------------------------------------

# Each sushi item receives equal weight in mean_item_like_share.
# pooled_like_share weights each individual rating equally.

eda_major_summary <- eda_item_features |>
  group_by(major_label) |>
  summarise(
    n_items = n(),
    total_ratings = sum(n_ratings),
    total_liked = sum(n_liked),
    mean_item_like_share = mean(like_share),
    pooled_like_share = total_liked / total_ratings,
    mean_eb_like_share = mean(eb_like_share),
    .groups = "drop"
  ) |>
  arrange(major_label)

# Check the summary
print(eda_major_summary)

# Save the summary table
write_csv(
  eda_major_summary,
  "results/tables/eda_major_summary.csv"
)


# 8. Minor-category summary -----------------------------------

eda_minor_summary <- eda_item_features |>
  group_by(minor, minor_label) |>
  summarise(
    n_items = n(),
    total_ratings = sum(n_ratings),
    total_liked = sum(n_liked),
    mean_item_like_share = mean(like_share),
    pooled_like_share = total_liked / total_ratings,
    mean_eb_like_share = mean(eb_like_share),
    .groups = "drop"
  ) |>
  arrange(minor)

# 9. Save output tables ----------------------------------------

write_csv(
  eda_rating_dist,
  file.path(results_dir, "eda_rating_dist.csv")
)

write_csv(
  eda_item_features,
  file.path(results_dir, "eda_item_features.csv")
)

write_csv(
  eda_major_summary,
  file.path(results_dir, "eda_major_summary.csv")
)

write_csv(
  eda_minor_summary,
  file.path(results_dir, "eda_minor_summary.csv")
)




# 10. Quality checks -----------------------------------------------

expected_rating_counts <- c(
  3998,
  4585,
  11311,
  11339,
  18767
)

eda_rating_dist <- eda_rating_dist |>
  mutate(rating = as.numeric(as.character(rating))) |>
  arrange(rating)

stopifnot(
  nrow(eda_rating_dist) == 5,
  
  all(
    as.integer(eda_rating_dist$n_ratings) ==
      as.integer(expected_rating_counts)
  ),
  
  sum(eda_rating_dist$n_ratings) == 50000,
  
  abs(pooled_like_share - 0.60212) < 1e-8,
  
  nrow(eda_item_features) == 100,
  
  all(eda_item_features$n_ratings > 0),
  
  all(
    eda_item_features$like_share >= 0 &
      eda_item_features$like_share <= 1
  )
)

message("All EDA quality checks passed.")




# 11. Print a short completion message -------------------------

message("EDA tables successfully generated.")

message(
  "Pooled positive-rating share: ",
  scales::percent(pooled_like_share, accuracy = 0.01)
)

message(
  "Mean item-level like share: ",
  scales::percent(
    mean(eda_item_features$like_share),
    accuracy = 0.01
  )
)

message(
  "Correlation between shop_freq and n_ratings: ",
  round(
    cor(
      eda_item_features$shop_freq,
      eda_item_features$n_ratings
    ),
    4
  )
)

