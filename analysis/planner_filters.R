library(tidyverse)
source("analysis/catalog_search.R", local = TRUE)

ingredients = read_tsv("raw/sushi3-2016/sushi3.idata", col_names = FALSE,
                       show_col_types = FALSE) |>
  transmute(item_id = X1, major = X4, minor = X5, price = X8)
probability = readRDS("clean_data/catalog_likes.rds")$probability
stopifnot(nrow(ingredients) == ncol(probability), !anyNA(ingredients),
          identical(as.character(ingredients$item_id), colnames(probability)))

# The survey codebook identifies these three meats explicitly as raw.
excluded = list(shellfish = ingredients$item_id[ingredients$minor %in% c(4, 6)],
                roe = ingredients$item_id[ingredients$minor == 7],
                raw_meat = ingredients$item_id[ingredients$minor == 10 &
                                                ingredients$item_id %in% c(62, 64, 83)])
choices = c("Shellfish and crustaceans" = "shellfish", "Fish roe" = "roe",
            "Raw beef, horse or chicken" = "raw_meat")

# Eight sets of menu choices fit in a small lookup table. Searching during the
# rebuild keeps the controls responsive even on a small Shiny server.
combinations = expand_grid(shellfish = c(FALSE, TRUE), roe = c(FALSE, TRUE),
                           raw_meat = c(FALSE, TRUE))
eligible = list()
menus = list()
original = read_csv("results/tables/catalog_menus.csv", show_col_types = FALSE)
for (i in seq_len(nrow(combinations))) {
  flags = names(excluded)[as.logical(unlist(combinations[i, ], use.names = FALSE))]
  key = if (length(flags)) paste(sort(flags), collapse = "+") else "all"
  pool = setdiff(ingredients$item_id, unlist(excluded[flags], use.names = FALSE))
  eligible[[key]] = pool
  if (key == "all") {
    menus[[key]] = select(original, strategy, size, item_ids, covered, exact, method)
    next
  }
  pool_probability = probability[, as.character(pool), drop = FALSE]
  menus[[key]] = catalog_select_menus(pool_probability) |>
    mutate(covered = map_dbl(ids, function(ids) {
      sum(catalog_reached(pool_probability, as.character(ids)))
    }), item_ids = map_chr(ids, paste, collapse = " ")) |>
    select(strategy, size, item_ids, covered, exact, method)
}
planner = list(coverage = "expected", ingredients = ingredients, choices = choices, eligible = eligible,
               menus = bind_rows(menus, .id = "pool"))
stopifnot(nrow(planner$menus) == 160)
saveRDS(planner, "clean_data/planner_filters.rds")
