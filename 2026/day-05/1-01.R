# Solution 01
parse_instruction <- function(value, instruction) {
  instruction_chars <- instruction |>
    strsplit(split = "") |>
    unlist()
  
  if (instruction == "[oct]") {
    return(value |> as.octmode() |> as.character() |> as.integer())
    
  } else if (instruction == "[bksp]") {
    return(as.integer(value / 10))
    
  } else if ("*" %in% instruction_chars) {
    x <- stringi::stri_extract(instruction, regex = "\\d+") |> as.integer()
    return(value*x)
    
  } else if ("/" %in% instruction_chars) {
    x <- stringi::stri_extract(instruction, regex = "\\d+") |> as.integer()
    return(as.integer(value / x))
    
  } else if ("-" %in% instruction_chars) {
    x <- stringi::stri_extract(instruction, regex = "\\d+", mode = "first")
    y <- stringi::stri_extract(instruction, regex = "\\d+", mode = "last")
    value_chars <- value |>
      as.character() |>
      strsplit(split = "") |>
      unlist()
    value_chars[which(value_chars == x)] <- y
    return(value_chars |> paste0(collapse = "") |> as.integer())
    
  } else {
    x <- stringi::stri_extract(instruction, regex = "\\d+") |> as.integer()
    return(as.integer((value * 10) + x))
  }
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
