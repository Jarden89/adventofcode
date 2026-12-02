input |>
  as.integer() |>
  table() |>
  sort(decreasing = TRUE) |>
  tail(3) |>
  names() |>
  as.integer() |>
  prod()
