# Solution 01
barcode_min <- function(input, damaged_int = 63L) {
  barcode <- input |> charToRaw() |> as.integer()
  barcode_len <- length(barcode)
  
  if (sum((barcode |> unique()) != damaged_int) <= 1) return(1L)
  
  if (barcode_len == 2L) return(2L)
  
  for (l in seq.int(from = 2L, to = (barcode_len - 1L), by = 1L)) {
    barcode_data <- barcode
    
    len_missing <- barcode_len %% l
    if (len_missing != 0) {
      barcode_data <- c(barcode_data, rep.int(damaged_int, l - len_missing))
    }
    
    res <- matrix(
      data = barcode_data,
      ncol = l,
      byrow = TRUE
    ) |>
      apply(2, \(x) sum((x |> unique()) != damaged_int) <=1) |>
      all()
    
    if (res) return(l)
  }
  
  return(barcode_len)
}

here::here("Inputs", "2026_04_input.txt") |>
  readLines() |>
  sapply(barcode_min) |>
  sum()
