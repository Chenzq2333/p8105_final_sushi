catalog_reached = function(likes, columns) {
  rowSums(likes[, columns, drop = FALSE]) > 0
}

# Compare all completions. The order of the options breaks ties.
catalog_fill = function(liked, kept, options, places) {
  if (places == 0) {
    return(list(columns = kept, count = sum(catalog_reached(liked, kept))))
  }
  prefixes = if (places == 1) {
    list(integer())
  } else {
    combn(seq_len(length(options) - 1L), places - 1L, simplify = FALSE)
  }
  best = list(columns = kept, count = -1)
  for (prefix in prefixes) {
    last = if (length(prefix)) max(prefix) else 0L
    candidates = options[seq.int(last + 1L, length(options))]
    fixed = c(kept, options[prefix])
    reached = catalog_reached(liked, fixed)
    scores = sum(reached) + colSums(liked[!reached, candidates, drop = FALSE])
    pos = which.max(scores)
    if (scores[pos] > best$count) {
      best = list(columns = c(fixed, candidates[pos]), count = scores[pos])
    }
  }
  best
}

catalog_select_menus = function(liked) {
  dish_ids = as.integer(colnames(liked))
  all_dishes = seq_along(dish_ids)
  popularity_order = order(-colSums(liked), dish_ids)
  likes_per_diner = rowSums(liked)
  reachable_n = sum(likes_per_diner > 0)
  sole_likes = colSums(liked[likes_per_diner == 1, , drop = FALSE])
  sole_dishes = which(sole_likes > 0)
  # Omitting a diner's sole liked dish makes them unreachable.
  sole_counts = sort(sole_likes, decreasing = TRUE)
  bound = map_int(1:10, ~ reachable_n - sum(tail(sole_counts, -.x)))
  popular = map(1:10, ~ head(popularity_order, .x))
  joint = vector("list", 10)
  method = character(10)
  proof = rep("Not certified", 10)

  for (size in 1:3) {
    joint[[size]] = catalog_fill(liked, integer(), all_dishes, size)$columns
    method[size] = "Exhaustive search"
    proof[size] = "All menus compared"
  }

  # Add one dish, compare with popularity, then improve by single swaps.
  for (size in 4:10) {
    previous = joint[[size - 1]]
    options = setdiff(popularity_order, previous)
    addition = catalog_fill(liked, previous, options, 1L)
    selected = addition$columns
    best = addition$count
    method[size] = "Forward addition"
    popular_reach = sum(catalog_reached(liked, popular[[size]]))
    if (popular_reach > best) {
      selected = popular[[size]]
      best = popular_reach
      method[size] = "Popularity comparison"
    }
    before_swaps = best
    while (best < bound[size]) {
      initial = selected
      options = setdiff(popularity_order, initial)
      for (remove in seq_along(initial)) {
        swap = catalog_fill(liked, initial[-remove], options, 1L)
        if (swap$count > best) {
          selected = swap$columns
          best = swap$count
        }
      }
      if (identical(initial, selected)) break
    }
    if (best > before_swaps) method[size] = paste(method[size], "+ improving swaps")
    if (best == bound[size]) proof[size] = "Single-option diner bound"

    # A better menu can miss at most this many reachable diners.
    # Check eligible sole-option dishes before filling the last two places.
    allowed = reachable_n - best - 1L
    if (best < bound[size] && allowed %in% 0:3) {
      can_omit = sole_dishes[sole_likes[sole_dishes] <= allowed]
      omit_sets = list(integer())
      for (n_omit in seq_len(min(length(can_omit), allowed))) {
        sets = combn(seq_along(can_omit), n_omit, function(i) can_omit[i], simplify = FALSE)
        omit_sets = c(omit_sets, sets)
      }
      possible = keep(omit_sets, ~ sum(sole_likes[.x]) <= allowed) |>
        map(~ setdiff(sole_dishes, .x)) |>
        keep(~ length(.x) <= size)
      if (all(size - lengths(possible) <= 2)) {
        optional_dishes = setdiff(all_dishes, sole_dishes)
        for (kept in possible) {
          candidate = catalog_fill(liked, kept, optional_dishes, size - length(kept))
          if (candidate$count > best) {
            selected = candidate$columns
            best = candidate$count
            method[size] = "Single-option dish enumeration"
          }
        }
        proof[size] = "Single-option dish enumeration"
      }
    }
    joint[[size]] = selected
  }
  joint_n = map_int(joint, ~ sum(catalog_reached(liked, .x)))
  popular_n = map_int(popular, ~ sum(catalog_reached(liked, .x)))
  certified = proof != "Not certified"
  bound[certified] = joint_n[certified]
  bind_rows(
    tibble(strategy = "Popularity", size = 1:10, columns = popular,
           method = "Individual reach", exact = popular_n == bound,
           certificate = if_else(exact, proof, "Not certified"), coverage_ceiling = bound),
    tibble(strategy = "Joint coverage", size = 1:10, columns = joint,
           method = method, exact = joint_n == bound, certificate = proof, coverage_ceiling = bound)
  ) |>
    mutate(ids = map(columns, ~ dish_ids[.x])) |>
    select(-columns)
}
