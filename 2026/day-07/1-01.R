# Solution 01
find_SHOVEL <- function(input) {
  list_of_letters <- stringi::stri_extract_all(input, regex = "[A-Z]+")
  
  queue <- c("SHOVEL")
  unique_letters <- c("SHOVEL")
  
  required_input <- rep(FALSE, length(list_of_letters))
  
  while (length(queue) > 0L) {
    relavant <- which(sapply(list_of_letters, \(x) any(queue %in% x)))
    required_input[relavant] <- TRUE
    current <- list_of_letters[relavant] |> unlist() |> unique()
    queue <- setdiff(current, unique_letters)
    unique_letters <- c(unique_letters, queue)
  }
  
  input_trimmed <- input[required_input]
  list_of_letters <- stringi::stri_extract_all(input_trimmed, regex = "[A-Z]+")
  
  at_equation_indexes <- which(lengths(list_of_letters) == 1)
  at_equation_vectors <- lapply(at_equation_indexes, function(x) {
    as.numeric(unique_letters == list_of_letters[[x]])
  }) |> unlist()
  
  at_equation_strings <- input_trimmed[at_equation_indexes]
  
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
  
  from_equation_strings <- input_trimmed[from_equation_indexes]
  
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
  
  
  paste0(x_soln[1], ",", y_soln[1])
}

here("Inputs", "2026_07_input.txt") |>
  readLines() |>
  find_SHOVEL()
