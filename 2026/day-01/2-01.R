# Solution 01
here::here("Inputs", "2026_01_input.txt") |>
  readLines() |>
  table() |>
  sort() |>
  head(3) |>
  names() |>
  as.numeric() |>
  prod()
