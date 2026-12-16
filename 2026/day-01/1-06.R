# Solution 06
here("Inputs", "2026_01_input.txt") |>
  scan(quiet = TRUE) |>
  table() |>
  sort() |>
  tail(3) |>
  names() |>
  as.numeric() |>
  prod()
