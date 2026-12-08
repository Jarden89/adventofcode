# Solution 01
input <- here::here("Inputs", "2026_01_input.txt") |> readLines()

input_df <- data.frame(ids = input |> unique()) |>
  dplyr::rowwise() |>
  dplyr::mutate(count = sum(stringr::str_count(input, as.character(ids)))) |>
  dplyr::arrange(desc(count)) |>
  dplyr::mutate(ids = as.integer(ids))

input_df$ids[1] * input_df$ids[2] * input_df$ids[3]
