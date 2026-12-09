# Solution 05
barcode_min <- function(input, damaged_int = 63L) {
  barcode <- input |> charToRaw() |> as.integer()
  non_damaged_locs <- which(barcode != damaged_int)
  
  if (length(non_damaged_locs) <= 1L) return(1L)
  
  non_damaged_ints <- barcode[non_damaged_locs]
  
  if (all(non_damaged_ints == non_damaged_ints[1L])) return(1L)
  
  max_res <- non_damaged_locs[length(non_damaged_locs)]
  lookup <- integer(max_res)
  
  l <- 2L
  while (l < max_res) {
    non_damaged_cols <- non_damaged_locs %% l + 1L
    lookup[non_damaged_cols] <- non_damaged_ints
    if (all(lookup[non_damaged_cols] == non_damaged_ints)) return(l)
    l <- l + 1L
  }
  
  return(max_res)
}

here::here("Inputs", "2026_04_input.txt") |>
  readLines() |>
  sapply(barcode_min) |>
  sum()
