soln_2026_02_01 <- function(input) {
  lookup <- integer(256L)
  lookup[charToRaw("roygbv") |> as.integer()] <- 1L:6L
  
  input <- input |>
    charToRaw() |>
    as.integer()
  
  pos <- lookup[input]
  res <- c(pos[1L] - 1L, diff(pos)) %% 6L
  
  sum(res) + 6L * sum(res == 0L)
}
