# solution_e
readLines(here::here("Inputs", "2026", "2026_01_input.txt")) |>
  table() |>
  sort() |>
  tail(3) |>
  names() |>
  as.numeric() |>
  prod()
