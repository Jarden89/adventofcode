# solution_f
scan(here::here("Inputs", "2026", "2026_01_input.txt"), quiet = TRUE) |>
  table() |>
  sort() |>
  tail(3) |>
  names() |>
  as.numeric() |>
  prod()
