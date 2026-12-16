# Solution 05
here("Inputs", "2026_01_input.txt") |>
  readLines() |>
  table() |>
  sort() |>
  tail(3) |>
  names() |>
  as.numeric() |>
  prod()
