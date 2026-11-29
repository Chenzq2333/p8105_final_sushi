library(tidyverse)

rankings = read_csv("clean_data/rankings.csv", show_col_types = FALSE)
ratings = read_csv("clean_data/ratings.csv", show_col_types = FALSE)
items = read_csv("clean_data/items.csv", show_col_types = FALSE)

# Calculate each like share among the diners who rated that dish.
item_ratings = ratings |>
  group_by(item_id) |>
  summarize(n_ratings = n(), n_liked = sum(rating >= 3),
            mean_rating = mean(rating), like_share = mean(rating >= 3)) |>
  left_join(items, by = "item_id") |>
  select(item_id, sushi, n_ratings, n_liked, mean_rating, like_share)

matched_ratings = ratings |>
  inner_join(select(rankings, user_id, item_id, rank), by = c("user_id", "item_id"))
ratings_by_rank = matched_ratings |>
  group_by(rank) |>
  summarize(n_ratings = n(), mean_rating = mean(rating), like_share = mean(rating >= 3))

# Split by diner so all their ratings stay together.
set.seed(8105)
train_people = matched_ratings |>
  arrange(respondent_row) |>
  distinct(user_id) |>
  sample_frac(size = 0.8)
train = semi_join(matched_ratings, train_people, by = "user_id")
test = anti_join(matched_ratings, train_people, by = "user_id")

dish_means = train |>
  group_by(item_id) |>
  summarize(dish_mean = mean(rating))
rank_model = lm(rating ~ factor(item_id) + rank, data = train)

predictions = test |>
  left_join(dish_means, by = "item_id") |>
  modelr::add_predictions(rank_model, var = "dish_rank")

rating_validation = predictions |>
  pivot_longer(c(dish_mean, dish_rank), names_to = "model", values_to = "prediction") |>
  group_by(model) |>
  summarize(test_people = n_distinct(user_id), test_ratings = n(),
            rmse = sqrt(mean((rating - prediction)^2))) |>
  mutate(model = recode(model, dish_mean = "Dish mean", dish_rank = "Dish + rank"),
         train_people = nrow(train_people), train_ratings = nrow(train)) |>
  select(model, train_people, test_people, train_ratings, test_ratings, rmse)

write_csv(item_ratings, "results/tables/item_ratings.csv")
write_csv(ratings_by_rank, "results/tables/ratings_by_rank.csv")
write_csv(rating_validation, "results/tables/rating_validation.csv")
