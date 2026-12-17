# Solution 03
get_password <- function(input) {
  password_start <- substring(input[2L], 17L) |>
    as.numeric()
  password_len <- substring(input[3L], 18L) |>
    as.integer()
  
  seed_str <- substring(input[1L], 7L) |>
    strsplit(split = "") |>
    unlist()
  seed_len <- length(seed_str)
  
  indices <- seq.int(from = password_start, by = 1L, length.out = password_len)
  current <- which(indices > seed_len)
  
  while (length(current) > 0L) {
    n_vals <- ((sqrt((8 * (indices[current] - seed_len)) + 1) - 1)/2) |> ceiling()
    indices[current] <- (2 * n_vals) + ((n_vals * (n_vals - 1))/2) + seed_len - indices[current]
    current <- which(indices > seed_len)
  }
  seed_str[indices] |> paste0(collapse = "")
}

here("Inputs", "2026_08_input.txt") |>
  readLines() |>
  get_password()
