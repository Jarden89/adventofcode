soln_2026_02_02 <- function(input) {
  lookup <- integer(256L)
  lookup[charToRaw("roygbv") |> as.integer()] <- 1L:6L
  
  input <- input |>
    charToRaw() |>
    as.integer()
  
  pos <- lookup[input]
  pos_no_r <- pos[pos != 1L] |> sort(decreasing = TRUE)
  res <- c(pos_no_r[1L] - 1L, diff(pos_no_r)) %% 6L
  
  sum(res) + 6L * sum(res == 0L) + 6L * sum(pos == 1L)
}
