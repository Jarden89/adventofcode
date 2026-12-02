readLines(here::here("Inputs", "2026", "2026_01_input.txt")) |>
  table() |>
  sort() |>
  head(3) |>
  names() |>
  as.numeric() |>
  prod()
