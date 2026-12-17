# Solution 07
get_password <- function(input) {
  password_start <- substring(input[2L], 17L) |>
    as.numeric()
  password_len <- substring(input[3L], 18L) |>
    as.integer()
  
  seed_str <- substring(input[1L], 7L)
  seed_len <- nchar(seed_str)
  
  indices <- seq.int(from = password_start, by = 1L, length.out = password_len)
  current <- which(indices > seed_len)
  
  while (length(current)) {
    x <- indices[current] - seed_len
    n <- ((sqrt((8 * x) + 1) - 1) / 2) |> ceiling()
    indices[current] <- ((n * (n + 3)) / 2) - x
    current <- which(indices > seed_len)
  }
  substring(seed_str, indices, indices) |>
    paste0(collapse = "")
}

here("Inputs", "2026_08_input.txt") |>
  readLines() |>
  get_password()
