# Solution 02 - based on 1_07
here("Inputs", "2026_01_input.txt") |>
  scan(what = integer(), quiet = TRUE) |>
  table() |>
  sort() |>
  head(3) |>
  names() |>
  as.numeric() |>
  prod()
