# solution_b
input_df <- data.frame(ids = readLines(here::here("Inputs", "2026", "2026_01_input.txt")), stringsAsFactors = TRUE) |>
  dplyr::count(ids) |>
  dplyr::arrange(desc(n)) |>
  head(3) |>
  dplyr::mutate(ids = ids |> as.character() |> as.integer())

prod(input_df$ids)
