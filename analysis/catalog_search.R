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

# Any menu that improves on this one can afford to miss only so many diners.
# Count those who like just one dish to narrow down the combinations to check.
check_larger_menu = function(liked, menu, sole_likes, reachable_n) {
  size = length(menu$columns)
  allowed_misses = reachable_n - menu$count - 1L
  sole_dishes = which(sole_likes > 0)
  max_omitted = sum(cumsum(sort(sole_likes[sole_dishes])) <= allowed_misses)
  other_dishes = which(sole_likes == 0)
  min_kept = max(length(sole_dishes) - max_omitted, size - length(other_dishes))
  max_kept = min(size, length(sole_dishes))
  if (min_kept > max_kept) return(menu)
  if (size - min_kept > 2) return(NULL)

  counts_to_try = seq.int(min_kept, max_kept)
  # Skip large searches; a skipped menu keeps its one-swap result.
  if (sum(choose(length(sole_dishes), counts_to_try)) > 1000) return(NULL)
  for (n_kept in counts_to_try) {
    sets = combn(seq_along(sole_dishes), n_kept, simplify = FALSE)
    for (positions in sets) {
      kept = sole_dishes[positions]
      omitted = setdiff(sole_dishes, kept)
      if (sum(sole_likes[omitted]) > allowed_misses) next
      candidate = catalog_fill(liked, kept, other_dishes, size - n_kept)
      if (candidate$count > menu$count) menu = candidate
    }
  }
  menu
}

catalog_select_menus = function(liked) {
  dish_ids = as.integer(colnames(liked))
  all_dishes = seq_along(dish_ids)
  popularity_order = order(-colSums(liked), dish_ids)
  likes_per_diner = rowSums(liked)
  reachable_n = sum(likes_per_diner > 0)
  sole_likes = colSums(liked[likes_per_diner == 1, , drop = FALSE])
  # Omitting a diner's sole liked dish makes them unreachable.
  sole_counts = sort(sole_likes, decreasing = TRUE)
  bound = reachable_n - (sum(sole_counts) - cumsum(sole_counts)[1:10])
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

    if (best < bound[size]) {
      checked = check_larger_menu(liked, list(columns = selected, count = best), sole_likes, reachable_n)
      if (!is.null(checked)) {
        if (checked$count > best) method[size] = "Single-option dish enumeration"
        selected = checked$columns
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
