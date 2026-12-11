# A shared preference draw within each fine ingredient class gives a joint
# miss of min(q) within the class. Different classes have independent draws.
catalog_ingredient_miss = function(q1, q2, q3, f1, f2, f3) {
  pmax(q1 * q2 * q3,
       (f1 == f2) * pmin(q1, q2) * q3,
       (f1 == f3) * pmin(q1, q3) * q2,
       (f2 == f3) * pmin(q2, q3) * q1,
       (f1 == f2 & f2 == f3) * pmin(q1, q2, q3))
}

# Use the same ten triples per diner as catalog_basket_losses().
catalog_ingredient_baskets = function(targets, probability, groups) {
  rows = order(targets$respondent_row, targets$item_id)
  family = groups$ingredient[match(targets$item_id, groups$item_id)]
  stopifnot(!anyNA(family), length(probability) == nrow(targets),
            all(table(targets$respondent_row) == 5L))
  by_diner = function(x) matrix(x[rows], ncol = 5, byrow = TRUE)
  y = by_diner(targets$rating >= 3)
  q = by_diner(1 - probability)
  family = by_diner(family)
  j = combn(5, 3)
  a = j[1, ]; b = j[2, ]; c = j[3, ]
  list(actual = y[, a] | y[, b] | y[, c],
       independent = 1 - q[, a] * q[, b] * q[, c],
       shared = 1 - catalog_ingredient_miss(q[, a], q[, b], q[, c],
                                             family[, a], family[, b], family[, c]))
}

catalog_dependence_test = function(selection, validation, test, test_rank_score, groups) {
  fit = selection$fit
  blend = function(targets, rank_prob) {
    catalog_blend(catalog_logistic_prob(fit$logistic, targets), rank_prob, fit$config$mf_weight)
  }
  val_prob = blend(validation, selection$validation_scores$crossfit_rank_prob)
  val = catalog_ingredient_baskets(validation, val_prob, groups)
  # The constrained least-squares solution minimizes validation basket Brier.
  d = val$shared - val$independent
  gamma = if (any(d != 0)) {
    max(0, min(1, sum((val$actual - val$independent) * d) / sum(d^2)))
  } else 0

  test_prob = blend(test, catalog_rank_prob(test_rank_score, fit$config))
  held = catalog_ingredient_baskets(test, test_prob, groups)
  expected = (1 - gamma) * held$independent + gamma * held$shared
  independent_loss = (held$actual - held$independent)^2
  ingredient_loss = (held$actual - expected)^2
  difference = rowMeans(ingredient_loss - independent_loss)
  draws = withr::with_seed(8107, replicate(2000, mean(sample(difference, replace = TRUE))))
  tibble(validation_diners = nrow(val$actual), test_diners = nrow(held$actual),
         test_triples = length(held$actual), gamma = gamma, actual_coverage = mean(held$actual),
         independent_coverage = mean(held$independent), ingredient_coverage = mean(expected),
         independent_brier = mean(independent_loss), ingredient_brier = mean(ingredient_loss),
         brier_difference = mean(difference), diff_lower = unname(quantile(draws, .025)),
         diff_upper = unname(quantile(draws, .975)))
}

catalog_dependence_menus = function(probability, items, groups, default_ids, gamma) {
  ids = as.integer(colnames(probability))
  family = groups$ingredient[match(ids, groups$item_id)]
  q = 1 - probability
  start = match(default_ids, ids)
  stopifnot(length(start) == 3L, !anyNA(c(family, start)), between(gamma, 0, 1))
  score = function(cols) {
    a = cols[1]; b = cols[2]; c = cols[3]
    independent = q[, a] * q[, b] * q[, c]
    shared = catalog_ingredient_miss(q[, a], q[, b], q[, c], family[a], family[b], family[c])
    c(independent = sum(1 - independent), ingredient = sum(1 - (1 - gamma) * independent - gamma * shared))
  }
  best = start
  best_reach = score(start)[["ingredient"]]
  # For each triple, independent reach bounds ingredient-dependent reach from
  # above. Score every triple whose bound still allows it to beat the best.
  for (a in seq_len(ncol(q) - 2L)) {
    remaining = seq.int(a + 1L, ncol(q))
    upper = nrow(q) - crossprod(q[, remaining, drop = FALSE] * sqrt(q[, a]))
    possible = which(upper.tri(upper) & upper >= best_reach - 1e-7, arr.ind = TRUE)
    for (row in seq_len(nrow(possible))) {
      cols = c(a, remaining[possible[row, ]])
      reached = score(cols)[["ingredient"]]
      if (reached > best_reach) {
        best = cols
        best_reach = reached
      }
    }
  }
  tibble(rule = c("Conditional independence", "Ingredient dependence"), columns = list(start, best)) |>
    mutate(item_ids = map_chr(columns, ~ paste(ids[.x], collapse = " ")),
           dishes = map_chr(columns, ~ paste(items$sushi[match(ids[.x], items$item_id)], collapse = " | ")),
           diners = nrow(q), possible_menus = choose(ncol(q), 3),
           independent_expected = map_dbl(columns, ~ score(.x)[["independent"]]),
           ingredient_expected = map_dbl(columns, ~ score(.x)[["ingredient"]])) |>
    select(-columns)
}
