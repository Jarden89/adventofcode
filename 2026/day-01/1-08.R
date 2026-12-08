# Solution 08
here::here("Inputs", "2026_01_input.txt") |>
  scan(what = integer(), quiet = TRUE) |>
  tabulate() |>
  order() |>
  tail(3) |>
  prod()
