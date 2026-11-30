write_csv(users, file.path(clean_dir, "users.csv"))

# The Set B catalog starts on line 56 of the codebook.
glossary = read_delim(
  file.path(raw_data, "README-en.txt"), delim = "\t", skip = 55, n_max = 100,
  col_names = "entry", show_col_types = FALSE
) |>
  separate(entry, into = c("code", "sushi"), sep = " \\(") |>
  separate(code, into = c("item_id", "japanese"), sep = ":", convert = TRUE) |>
  mutate(
    sushi = str_replace_all(sushi, "\\)$", ""),
    sushi = str_replace_all(sushi, "; http.*", ""),
    sushi = str_replace_all(sushi, "_", " "),
    sushi = str_replace_all(sushi, " & ", " and "),
    sushi = str_to_title(sushi)
  )

glossary |>
  select(item_id, sushi) |>
  write_csv(file.path(clean_dir, "items.csv"))

# Match the two sets by name because their dish IDs differ.
set_a_key = tibble(
  set_a_id = 0:9,
  japanese = c("ebi", "anago", "maguro", "ika", "uni",
               "ikura", "tamago", "toro", "tekka_maki", "kappa_maki")
) |>
  left_join(glossary, by = "japanese") |>
  select(set_a_id, item_id)

stopifnot(nrow(set_a_key) == 10, !anyNA(set_a_key$item_id), !anyDuplicated(set_a_key$item_id))

# Set A lists dishes from first to last after two format fields.
rankings = read_delim(
  file.path(raw_data, "sushi3a.5000.10.order"), delim = " ",
  skip = 1,
  col_names = c("format", "length", paste0("rank_", 1:10)),
  col_types = cols(.default = col_integer())
) |>
  mutate(respondent_row = users$respondent_row, user_id = users$user_id) |>
  select(respondent_row, user_id, starts_with("rank_")) |>
  pivot_longer(
    starts_with("rank_"),
    names_to = "rank",
    names_prefix = "rank_",
    values_to = "set_a_id"
  ) |>
  mutate(rank = as.integer(rank)) |>
  left_join(set_a_key, by = "set_a_id") |>
  select(respondent_row, user_id, item_id, rank)

write_csv(rankings, file.path(clean_dir, "rankings.csv"))

# Set B starts at dish 0. A score of −1 means unrated.
ratings = read_delim(
  file.path(raw_data, "sushi3b.5000.10.score"), delim = " ",
  col_names = paste0("item_", 0:99),
  col_types = cols(.default = col_integer())
) |>
  mutate(respondent_row = users$respondent_row, user_id = users$user_id) |>
  pivot_longer(
    starts_with("item_"),
    names_to = "item_id",
    names_prefix = "item_",
    values_to = "rating"
  ) |>
  filter(rating != -1) |>
  mutate(item_id = as.integer(item_id)) |>
  select(respondent_row, user_id, item_id, rating)

write_csv(ratings, file.path(clean_dir, "ratings.csv"))
