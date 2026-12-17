# Solution 02
get_password <- function(input) {
  input_strings <- input |> strsplit(split = " ") |> unlist()
  password_start <- input_strings[5] |> as.integer()
  password_start <- password_start
  password_len <- input_strings[8] |> as.integer()
  
  seed_str <- input_strings[2] |>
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
