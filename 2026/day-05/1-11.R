# Solution 11 - based on 09
parse_instruction <- function(values, instruction) {
  if (instruction == "[oct]") {
    return(sprintf(fmt = "%o", values) |> as.integer())
  }
  
  if (instruction == "[bksp]") {
    return(as.integer(values / 10))
  }
  
  if (startsWith(instruction, "[*")) {
    x <- substring(instruction, 3L, nchar(instruction) - 1L) |> as.integer()
    return(values*x)
  }
  
  if (startsWith(instruction, "[/")) {
    x <- substring(instruction, 3L, nchar(instruction) - 1L) |> as.integer()
    return(as.integer(values / x))
  }
  
  if (grepl("-", instruction)) {
    x <- strsplit(
      substring(instruction, 2L, nchar(instruction) - 1L),
      split = "->"
    )[[1]]
    
    return(gsub(x[1], x[2], as.character(values)) |> as.integer())
  }
  
  x <- substring(instruction, 2L, nchar(instruction) - 1L)
  return(paste0(values, x) |> as.integer())
}

input <- here::here("Inputs", "2026_05_input.txt") |>
  readLines() |>
  strsplit(split = " ") |>
  unlist()

existing_values <- 0L
current_values <- 0L

for (i in seq_len(3)) {
  current_values <- setdiff(
    lapply(input, parse_instruction, values = current_values) |> unlist(),
    existing_values
  )
  existing_values <- c(existing_values, current_values)
}

sum(existing_values)
