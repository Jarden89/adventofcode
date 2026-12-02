# solution c
count_dist_travelled <- function(input) {
  lookup <- integer(256)
  lookup[charToRaw("roygbv") |> as.integer()] <- 1:6
  
  pos <- lookup[charToRaw(input) |> as.integer()]
  res <- c(pos[1] - 1, diff(pos)) %% 6
  
  sum(res) + 6 * sum(res == 0)
}

here::here("Inputs", "2026", "2026_02_input.txt") |>
  readLines() |>
  count_dist_travelled()
