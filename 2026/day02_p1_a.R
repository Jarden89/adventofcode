# solution a
count_dist_travelled <- function(input) {
  key <- c("r" = 1, "o" = 2, "y" = 3, "g" = 4, "b" = 5, "v" = 6)
  
  pos <- key[input |> strsplit(split = "") |> unlist()]
  start <- c(1, head(pos, -1))
  res <- (pos - start) %% 6
  
  sum(res) + 6 * sum(res == 0)
}

here::here("Inputs", "2026", "2026_02_input.txt") |>
  readLines() |>
  count_dist_travelled()
