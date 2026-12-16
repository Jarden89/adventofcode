soln_2026_05_02 <- function(input) {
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
  
  input <- here("Inputs", "2026_05_input.txt") |>
    readLines() |>
    strsplit(split = " ") |>
    unlist()
  
  visited <- logical(10000L)
  queue <- 0L
  
  while (length(queue) > 0L) {
    visited[queue + 1L] <- TRUE
    new_values <- lapply(input, parse_instruction, values = queue) |>
      unlist() |>
      unique()
    queue <- new_values[which(!visited[new_values + 1L])]
  }
  
  sum(which(visited)) - sum(visited)
}
