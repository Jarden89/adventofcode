# solution f
count_dist_travelled <- function(input) {
  lookup <- integer(256L)
  lookup[charToRaw("roygbv") |> as.integer()] <- 1L:6L
  
  pos <- lookup[charToRaw(input) |> as.integer()]
  res <- c(pos[1L] - 1L, diff(pos) + 6L) %% 6L
  
  sum(res) + 6L * sum(res == 0L)
}

here::here("Inputs", "2026", "2026_02_input.txt") |>
  readLines() |>
  count_dist_travelled()
