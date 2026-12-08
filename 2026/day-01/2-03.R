# Solution 03
input <- here::here("Inputs", "2026_01_input.txt") |>
  scan(what = integer(), quiet = TRUE)

input |>
  tabulate() |>
  order() |>
  tail(input |> unique() |> length()) |>
  head(3) |>
  prod()
