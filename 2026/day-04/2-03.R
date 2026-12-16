# Solution 03
barcode_min <- function(input, damaged_int = 63L) {
  barcode <- input |> charToRaw() |> as.integer()
  non_damaged_locs <- which(barcode != damaged_int)
  
  if (length(non_damaged_locs) <= 1L) return(1L)
  
  non_damaged_ints <- barcode[non_damaged_locs]
  
  if (all(non_damaged_ints == non_damaged_ints[1L])) return(1L)
  if (length(barcode) == 2L) return(2L)
  
  max_res <- non_damaged_locs[length(non_damaged_locs)]
  
  # CANDIDATE CULLING
  candidates <- seq.int(2L, max_res - 1L)
  positions <- match(unique(non_damaged_ints), non_damaged_ints)
  
  for (p in positions) {
    distances <- non_damaged_locs[
      non_damaged_ints != non_damaged_ints[p]] - non_damaged_locs[p] |>
      abs() |>
      unique()
    
    for (d in distances) {
      candidates <- candidates[d %% candidates != 0L]
      if (!length(candidates)) return(max_res)
    }
  }
  
  # NORMAL PROCESS
  for (l in candidates) {
    non_damaged_cols <- non_damaged_locs %% l
    first_char <- match(non_damaged_cols, non_damaged_cols)
    if (all(non_damaged_ints == non_damaged_ints[first_char])) return(l)
  }
  
  return(max_res)
}

here("Inputs", "2026_04_input.txt") |>
  readLines() |>
  paste0(collapse = "") |>
  barcode_min()
