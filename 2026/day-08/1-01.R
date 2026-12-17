# Solution 01
get_password <- function(input) {
  input_strings <- input |> strsplit(split = " ") |> unlist()
  password_start <- input_strings[5] |> as.integer()
  password_start <- password_start
  password_len <- input_strings[8] |> as.integer()
  min_str_len <- password_start + password_len - 1L
  
  full_str <- input_strings[2]
  string_len <- nchar(full_str)
  i <- 1L
  
  while (string_len < min_str_len) {
    full_str <- stringi::stri_join(
      full_str,
      stringi::stri_sub(full_str, from = i, length = i) |> stringi::stri_reverse()
    )
    string_len <- string_len + i
    i <- i + 1L
  }
  stringi::stri_sub(full_str, from = password_start, length = password_len)
}

here("Inputs", "2026_08_input.txt") |>
  readLines() |>
  get_password()
