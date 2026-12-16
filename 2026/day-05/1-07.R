# Solution 07
parse_instruction <- function(value, instruction) {
  if (instruction == "[oct]") {
    return(sprintf(fmt = "%o", value) |> as.integer())
  }
  
  if (instruction == "[bksp]") {
    return(as.integer(value / 10))
  }
  
  if (startsWith(instruction, "[*")) {
    x <- substring(instruction, 3L, nchar(instruction) - 1L) |> as.integer()
    return(value*x)
  }
  
  if (startsWith(instruction, "[/")) {
    x <- substring(instruction, 3L, nchar(instruction) - 1L) |> as.integer()
    return(as.integer(value / x))
  }
  
  if (grepl("-", instruction)) {
    x <- stringi::stri_extract(instruction, regex = "\\d+", mode = "first")
    y <- stringi::stri_extract(instruction, regex = "\\d+", mode = "last")
    value_chars <- value |>
      as.character() |>
      strsplit(split = "") |>
      unlist()
    value_chars[which(value_chars == x)] <- y
    return(value_chars |> paste0(collapse = "") |> as.integer())
  }
  
  x <- substring(instruction, 2L, nchar(instruction) - 1L)
  return(paste0(value, x) |> as.integer())
}

input <- here("Inputs", "2026_05_input.txt") |>
  readLines() |>
  strsplit(split = " ") |>
  unlist()

existing_values <- 0L

for (i in seq_len(3)) {
  i_vals <- integer(0)
  for (inst in input) {
    new_vals <- sapply(existing_values, parse_instruction, instruction = inst)
    i_vals <- unique(c(i_vals, new_vals))
  }
  existing_values <- unique(c(existing_values, i_vals))
}

sum(existing_values)
