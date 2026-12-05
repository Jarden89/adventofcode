# Solution c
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
  # Generate the pairs of rows that need to have trees.
  upper_rows <- seq_len(nrows - l)
  lower_rows <- upper_rows + l
  for (j in seq_len(ncols - l)) {
    # Check if two columns have matching indexes.
    matching_cols <- logicalMat[,j] & logicalMat[,j+l]
    # Check if any of these are the right distance apart and add to `count`.
    count <- count + sum(matching_cols[upper_rows] & matching_cols[lower_rows])
  }
}
