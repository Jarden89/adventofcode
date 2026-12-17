# Solution 03
find_SHOVEL <- function(input) {
  list_of_letters <- stringi::stri_extract_all_regex(input, "[A-Z]+")
  vect_of_letters <- unlist(list_of_letters)
  unique_letters <- unique(vect_of_letters)
  letter_ids <- match(vect_of_letters, unique_letters)
  rows <- rep(seq_along(input), lengths(list_of_letters))
  
  shovel <- match("SHOVEL", unique_letters)
  seen <- logical(length(unique_letters))
  required_input <- logical(length(list_of_letters))
  
  seen[shovel] <- TRUE
  queue <- shovel
  
  while (length(queue) > 0L) {
    required_input[rows[letter_ids %in% queue]] <- TRUE
    current <- letter_ids[required_input[rows]] |> unique()
    queue <- current[!seen[current]]
    seen[queue] <- TRUE
  }
  
  input <- input[required_input]
  rows <- required_input[rows]
  letter_ids <- match(letter_ids[rows], which(seen))
  n_letters <- lengths(list_of_letters)[required_input]
  shovel <- match(shovel, which(seen))
  
  
  nrows <- length(n_letters)
  ncols <- sum(seen)
  rows <- rep(seq_len(nrows), n_letters)
  
  
  eqn_starts <- cumsum(n_letters) - n_letters + 1L
  
  mat_coefficients <- rep(1, length(letter_ids))
  
  mat_coefficients[eqn_starts[n_letters == 2L] + 1L] <- -1
  
  between_eqns <- eqn_starts[n_letters == 3L]
  mat_coefficients[between_eqns + 1L] <- -0.5
  mat_coefficients[between_eqns + 2L] <- -0.5
  
  eqn_matrix <- matrix(0, nrow = nrows, ncol = ncols)
  eqn_matrix[cbind(rows, letter_ids)] <- mat_coefficients
  
  
  coord_matrix <- matrix(0, nrow = nrows, ncol = 2)
  coord_strings <- stringi::stri_extract_all_regex(input, "[+-]?[0-9]+")
  non_zero_rows <- lapply(coord_strings, \(x) !is.na(x) |> all()) |>
    unlist() |>
    which()
  coord_matrix[non_zero_rows, ] <- matrix(
    coord_strings |> unlist() |> na.omit() |> as.numeric(),
    ncol = 2,
    byrow = TRUE
  )
  
  solve(eqn_matrix, coord_matrix)[shovel,] |>
    paste0(collapse = ",")
}

here("Inputs", "2026_07_input.txt") |>
  readLines() |>
  find_SHOVEL()
