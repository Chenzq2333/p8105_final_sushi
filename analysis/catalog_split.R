# Assign whole diners first, then mask ratings within each diner.
catalog_split = function(users, ratings, seed = 8105L) {
  set.seed(seed)
  people = users |>
    arrange(respondent_row) |>
    mutate(split = sample(rep(c("Training", "Validation", "Test"), c(3500, 500, 1000))))
  assigned = ratings |>
    arrange(respondent_row, item_id) |>
    group_by(respondent_row) |>
    mutate(position = sample.int(n())) |>
    ungroup() |>
    left_join(select(people, respondent_row, split), by = "respondent_row")
  list(people = people, assigned = assigned)
}
