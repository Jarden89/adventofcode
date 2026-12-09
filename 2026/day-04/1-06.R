# Solution 06 - based on solution 2_05
barcode_min <- function(input, damaged_int = 63L) {
  barcode <- input |> charToRaw() |> as.integer()
  non_damaged_locs <- which(barcode != damaged_int)
  
  if (length(non_damaged_locs) <= 1L) return(1L)
  
  non_damaged_ints <- barcode[non_damaged_locs]
  
  if (all(non_damaged_ints == non_damaged_ints[1L])) return(1L)
  if (length(barcode) == 2L) return(2L)
  
  positions <- match(unique(non_damaged_ints), non_damaged_ints)
  
  distances <- lapply(positions, function(p) {
    abs(non_damaged_locs[non_damaged_ints != non_damaged_ints[p]] - non_damaged_locs[p])
  }) |>
    unlist() |>
    unique()
  
  max_dist <- max(distances)
  if (max_dist == 1L) return(2L)
  
  logi_distances <- rep(FALSE, max_dist)
  logi_distances[distances] <- TRUE
  logi_distances[1] <- TRUE
  
  candidates <- seq.int(from = 1L, to = max_dist, by = 1L)
  candidates <- candidates[which(!logi_distances)]
  
  for (l in candidates) {
    if (!any(logi_distances[seq.int(from = l, to = max_dist, by = l)])) {
      non_damaged_cols <- non_damaged_locs %% l
      first_char <- match(non_damaged_cols, non_damaged_cols)
      if (all(non_damaged_ints == non_damaged_ints[first_char])) return(l)
    }
  }
  
  max_res <- non_damaged_locs[length(non_damaged_locs)]
  if (max_res == max_dist + 1L) return(max_res)
  
  for (l in seq.int(from = max_dist + 1L, to = max_res - 1L, by = 1L)) {
    non_damaged_cols <- non_damaged_locs %% l
    first_char <- match(non_damaged_cols, non_damaged_cols)
    if (all(non_damaged_ints == non_damaged_ints[first_char])) return(l)
  }
  
  return(max_res)
}

here::here("Inputs", "2026_04_input.txt") |>
  readLines() |>
  sapply(barcode_min) |>
  sum()
