# solution g (d with no function)
lookup <- integer(256L)
lookup[charToRaw("roygbv") |> as.integer()] <- 1L:6L

pos <- lookup[here::here("Inputs", "2026", "2026_02_input.txt") |> readLines() |> charToRaw() |> as.integer()]
res <- c(pos[1L] - 1L, diff(pos)) %% 6L

sum(res) + 6L * sum(res == 0L)
