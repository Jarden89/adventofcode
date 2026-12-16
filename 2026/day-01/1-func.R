soln_2026_01_01 <- function(input) {
  input |>
    tabulate() |>
    order() |>
    tail(3) |>
    prod()
}
