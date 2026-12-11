# Recorded scores enter probability as zeros and ones. For distinct unrated
# dishes, the product assumes independent likes conditional on the fitted model.
catalog_miss = function(probability, columns) {
  miss = rep(1, nrow(probability))
  for (column in unique(columns)) miss = miss * (1 - probability[, column])
  miss
}

catalog_reached = function(probability, columns) {
  1 - catalog_miss(probability, columns)
}

catalog_change = function(probability, before, after) {
  # A shared dish has the same outcome before and after a swap.
  miss_both = catalog_miss(probability, union(before, after))
  c(gained = sum(catalog_miss(probability, before) - miss_both),
    lost = sum(catalog_miss(probability, after) - miss_both))
}

# Exhaustively compare all pairs and triples by summing joint misses across
# diners. Multiplying by sqrt(miss[, first]) weights each cross-product once.
catalog_small_menus = function(miss, sizes) {
  n = ncol(miss)
  best = vector("list", sizes)
  best[[1]] = which.min(colSums(miss))
  if (sizes == 1L) return(best)
  best_pair = best_triple = Inf
  pair_misses = crossprod(miss)
  for (first in seq_len(n - 1L)) {
    remaining = seq.int(first + 1L, n)
    second = remaining[which.min(pair_misses[first, remaining])]
    if (pair_misses[first, second] < best_pair) {
      best_pair = pair_misses[first, second]
      best[[2]] = c(first, second)
    }
    if (sizes < 3L || length(remaining) < 2L) next
    weighted = miss[, remaining, drop = FALSE] * sqrt(miss[, first])
    triples = crossprod(weighted)
    triples[!upper.tri(triples)] = Inf
    pos = arrayInd(which.min(triples), dim(triples))
    if (triples[pos] < best_triple) {
      best_triple = triples[pos]
      best[[3]] = c(first, remaining[pos])
    }
  }
  best
}

catalog_best_addition = function(probability, kept, options) {
  miss = catalog_miss(probability, kept)
  gain = drop(crossprod(miss, probability[, options, drop = FALSE]))
  pos = which.max(gain)
  list(columns = c(kept, options[pos]), count = sum(1 - miss) + gain[pos])
}

catalog_select_menus = function(probability) {
  dish_ids = as.integer(colnames(probability))
  stopifnot(nrow(probability) > 0L, ncol(probability) > 0L,
            !anyNA(dish_ids), !anyDuplicated(dish_ids),
            all(is.finite(probability)), all(probability >= 0 & probability <= 1))
  sizes = seq_len(min(10L, ncol(probability)))
  popularity_order = order(-colSums(probability), dish_ids)
  popular = map(sizes, ~ head(popularity_order, .x))
  joint = vector("list", length(sizes))
  small = seq_len(min(3L, length(sizes)))
  joint[small] = catalog_small_menus(1 - probability, length(small))
  method = rep("Exhaustive search", length(sizes))
  proof = rep("All menus compared", length(sizes))

  # A separate best order for every diner is an upper bound on a common order.
  best_by_diner = vapply(seq_len(nrow(probability)), function(i) {
    p = sort(probability[i, ], decreasing = TRUE)[sizes]
    1 - cumprod(1 - p)
  }, numeric(length(sizes)))
  ceiling = if (length(sizes) == 1L) sum(best_by_diner) else rowSums(best_by_diner)

  for (size in setdiff(sizes, small)) {
    previous = joint[[size - 1L]]
    candidate = catalog_best_addition(probability, previous, setdiff(popularity_order, previous))
    popular_reach = sum(catalog_reached(probability, popular[[size]]))
    method[size] = "Forward addition"
    if (popular_reach > candidate$count) {
      candidate = list(columns = popular[[size]], count = popular_reach)
      method[size] = "Popularity comparison"
    }
    initial_count = candidate$count
    repeat {
      initial = candidate$columns
      options = setdiff(popularity_order, initial)
      if (!length(options)) break
      for (remove in seq_along(initial)) {
        swap = catalog_best_addition(probability, initial[-remove], options)
        if (swap$count > candidate$count + 1e-9) candidate = swap
      }
      if (identical(initial, candidate$columns)) break
    }
    joint[[size]] = candidate$columns
    if (candidate$count > initial_count + 1e-9) {
      method[size] = paste(method[size], "+ improving swaps")
    }
    proof[size] = if (candidate$count >= ceiling[size] - 1e-9) {
      "Individual-order upper bound reached"
    } else {
      "Not certified"
    }
  }
  joint_n = map_dbl(joint, ~ sum(catalog_reached(probability, .x)))
  popular_n = map_dbl(popular, ~ sum(catalog_reached(probability, .x)))
  ceiling[small] = joint_n[small]
  stopifnot(all(popular_n <= joint_n + 1e-9), all(joint_n <= ceiling + 1e-9))
  bind_rows(
    tibble(strategy = "Popularity", size = sizes, columns = popular,
           method = "Individual expected reach", exact = abs(popular_n - ceiling) < 1e-9,
           certificate = if_else(exact, proof, "Not certified"), coverage_ceiling = ceiling),
    tibble(strategy = "Joint coverage", size = sizes, columns = joint, method = method,
           exact = proof != "Not certified", certificate = proof, coverage_ceiling = ceiling)
  ) |>
    mutate(ids = map(columns, ~ dish_ids[.x])) |>
    select(-columns)
}
