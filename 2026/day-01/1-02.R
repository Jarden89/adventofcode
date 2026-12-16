# Solution 02
input_df <- data.frame(
  ids = here("Inputs", "2026_01_input.txt") |> readLines(),
  stringsAsFactors = TRUE
  ) |>
  dplyr::count(ids) |>
  dplyr::arrange(desc(n)) |>
  head(3) |>
  dplyr::mutate(ids = ids |> as.character() |> as.integer())

prod(input_df$ids)
