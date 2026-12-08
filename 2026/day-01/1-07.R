# Solution 07
here::here("Inputs", "2026_01_input.txt") |>
  scan(what = integer(), quiet = TRUE) |>
  table() |>
  sort() |>
  tail(3) |>
  names() |>
  as.numeric() |>
  prod()
