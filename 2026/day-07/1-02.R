# Solution 02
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
  unique_letters <- unique_letters[seen]
  shovel <- match("SHOVEL", unique_letters)
  
  list_of_letters <- stringi::stri_extract_all(input, regex = "[A-Z]+")
  
  
  at_equation_indexes <- which(lengths(list_of_letters) == 1)
  at_equation_vectors <- lapply(at_equation_indexes, function(x) {
    as.numeric(unique_letters == list_of_letters[[x]])
  }) |> unlist()
  
  at_equation_strings <- input[at_equation_indexes]
  
  at_equation_values <- gsub(
    pattern = "\\s|[a-zA-Z]",
    replacement = "",
    at_equation_strings) |>
    strsplit(split = ",")
  at_equation_x_values <- lapply(at_equation_values, \(x) x[1]) |>
    unlist() |>
    as.numeric()
  at_equation_y_values <- lapply(at_equation_values, \(x) x[2]) |>
    unlist() |>
    as.numeric()
  
  
  from_equation_indexes <- which(lengths(list_of_letters) == 2)
  from_equation_vectors <- lapply(from_equation_indexes, function(x) {
      (unique_letters == (list_of_letters[x] |> unlist())[1]) -
      (unique_letters == (list_of_letters[x] |> unlist())[2])
  }) |> unlist()
  
  from_equation_strings <- input[from_equation_indexes]
  
  from_equation_values <- gsub(
    pattern = "\\s|[a-zA-Z]|\\+",
    replacement = "",
    from_equation_strings) |>
    strsplit(split = ",")
  from_equation_x_values <- lapply(from_equation_values, \(x) x[1]) |>
    unlist() |>
    as.numeric()
  from_equation_y_values <- lapply(from_equation_values, \(x) x[2]) |>
    unlist() |>
    as.numeric()
  
  
  btwn_equation_indexes <- which(lengths(list_of_letters) == 3)
  btwn_equation_vectors <- lapply(btwn_equation_indexes, function(x) {
      (unique_letters == (list_of_letters[x] |> unlist())[1]) -
      (0.5*(unique_letters == (list_of_letters[x] |> unlist())[2])) -
      (0.5*(unique_letters == (list_of_letters[x] |> unlist())[3]))
  }) |> unlist()
  btwn_equation_values <- rep(0, length(btwn_equation_indexes))
  
  
  all_equation_vectors <- c(
    at_equation_vectors,
    from_equation_vectors,
    btwn_equation_vectors
  )
  
  all_x_values <- c(
    at_equation_x_values,
    from_equation_x_values,
    btwn_equation_values
  )
  
  all_y_values <- c(
    at_equation_y_values,
    from_equation_y_values,
    btwn_equation_values
  )
  
  equation_mat <- matrix(
    all_equation_vectors,
    nrow = length(list_of_letters),
    byrow = TRUE)
  x_soln <- solve(equation_mat, all_x_values)
  y_soln <- solve(equation_mat, all_y_values)
  
  paste0(x_soln[shovel], ",", y_soln[shovel])
}

here("Inputs", "2026_07_input.txt") |>
  readLines() |>
  find_SHOVEL()
