# Solution 04 - based on 1_12
compile_instructions <- function(instruction) {
  if (instruction == "[oct]") {
    return(\(x) sprintf(fmt = "%o", x) |> as.integer())
  }
  
  if (instruction == "[bksp]") {
    return(\(x) as.integer(x / 10))
  }
  
  if (startsWith(instruction, "[*")) {
    n <- substring(instruction, 3L, nchar(instruction) - 1L) |> as.integer()
    return(\(x) x * n)
  }
  
  if (startsWith(instruction, "[/")) {
    n <- substring(instruction, 3L, nchar(instruction) - 1L) |> as.integer()
    return(\(x) as.integer(x / n))
  }
  
  if (grepl("-", instruction)) {
    digits <- strsplit(
      substring(instruction, 2L, nchar(instruction) - 1L),
      split = "->"
    )[[1]]
    from <- digits[1]
    to <- digits[2]
    
    return(\(x) gsub(from, to, as.character(x)) |> as.integer())
  }
  
  n <- substring(instruction, 2L, nchar(instruction) - 1L)
  return(\(x) paste0(x, n) |> as.integer())
}

input <- here::here("Inputs", "2026_05_input.txt") |>
  readLines() |>
  strsplit(split = " ") |>
  unlist()

instructions <- lapply(input, compile_instructions)

existing_values <- 0L

new_values <- setdiff(
  lapply(instructions, \(m) m(existing_values)) |> unlist(),
  existing_values
)
new_values <- new_values[new_values <10000]

while (any(!new_values %in% existing_values) && length(new_values) > 0L) {
  existing_values <- c(existing_values, new_values)
  
  new_values <- setdiff(
    lapply(instructions, \(m) m(new_values)) |> unlist(),
    existing_values
  )
  new_values <- new_values[new_values <10000]
}

sum(existing_values)
