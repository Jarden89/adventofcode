df <- data.frame(ids = input |> unique()) |>
  dplyr::rowwise() |>
  dplyr::mutate(count = sum(stringr::str_count(input, as.character(ids)))) |>
  dplyr::arrange(desc(count))

df$ids[length(df$ids)] |> as.integer() * df$ids[length(df$ids)-1] |> as.integer() * df$ids[length(df$ids)-2] |> as.integer()
