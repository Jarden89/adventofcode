# Solution 04
barcode_min <- function(input, damaged_int = charToRaw("?") |> as.integer()) {
  barcode <- input |> charToRaw() |> as.integer()
  
  non_damaged_locs <- which(barcode != damaged_int)
  
  if (length(non_damaged_locs) <= 1L) return(1L)
  
  non_damaged_ints <- barcode[non_damaged_locs]
  
  if (all(non_damaged_ints == non_damaged_ints[1L])) return(1L)
  
  max_res <- non_damaged_locs[length(non_damaged_locs)]
  
  candidates <- seq.int(2L, max_res - 1L)
  
  positions <- match(unique(non_damaged_ints), non_damaged_ints)
  
  distances <- integer(0)
  for (p in positions) {
    differences <- unique(non_damaged_locs[non_damaged_ints != non_damaged_ints[p]])
    new_distances <- differences - non_damaged_locs[p]
    new_distances <- new_distances[new_distances > 0L]
    distances <- c(distances, new_distances) |> unique()
  }
  
  for (d in distances) {
    candidates <- candidates[d %% candidates != 0L]
  }
  
  if (!length(candidates)) return(max_res)
  
  for (l in candidates) {
    non_damaged_cols <- non_damaged_locs %% l
    first_char <- match(non_damaged_cols, non_damaged_cols)
    if (all(non_damaged_ints == non_damaged_ints[first_char])) return(l)
  }
  
  return(max_res)
}

here::here("Inputs", "2026_04_input.txt") |>
  readLines() |>
  paste0(collapse = "") |>
  barcode_min(damaged_int = charToRaw("?") |> as.integer())
