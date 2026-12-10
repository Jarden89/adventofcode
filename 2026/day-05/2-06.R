# Solution 06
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

visited <- logical(10000L)
queue <- 0L

while (length(queue) > 0L) {
  visited[queue + 1L] <- TRUE
  new_values <- lapply(instructions, \(m) m(queue)) |>
    unlist() |>
    unique()
  queue <- new_values[which(!visited[new_values + 1L])]
}

sum(which(visited)) - sum(visited)


