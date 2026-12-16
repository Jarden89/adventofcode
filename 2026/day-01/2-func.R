soln_2026_01_02 <- function(input) {
  input |>
    tabulate() |>
    order() |>
    tail(input |> unique() |> length()) |>
    head(3) |>
    prod()
}
