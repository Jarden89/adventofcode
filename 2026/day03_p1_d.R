# Solution d
input <- here::here("Inputs", "2026", "2026_03_input.txt") |>
  readLines()

nrows <- length(input)
ncols <- nchar(input[1])

logicalMat <- matrix(
  data = (input |> paste0(collapse = "") |> charToRaw()) == charToRaw("#"),
  nrow = nrows,
  ncol = ncols,
  byrow = TRUE
)

count <- 0L

# Iterate over the maximum size of a square in our input.
for (l in seq_len(min(nrows, ncols) - 1L)) {
  # Generate the pairs of columns that need to have trees.
  left_cols <- seq_len(ncols - l)
  right_cols <- left_cols + l
  
  # Generate the pairs of rows that need to have trees.
  upper_rows <- seq_len(nrows - l)
  lower_rows <- upper_rows + l
  
  count <- count + sum(
      logicalMat[upper_rows, left_cols] &
      logicalMat[lower_rows, left_cols] &
      logicalMat[upper_rows, right_cols] &
      logicalMat[lower_rows, right_cols]
  )
}
