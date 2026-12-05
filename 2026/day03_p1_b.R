# Solution b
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
  for (i in seq_len(nrows - l)) {
    # Check if two rows have matching indexes.
    matching_rows <- logicalMat[i,] & logicalMat[i + l,]
    # Check if any of these are the right distance apart and add to `count`.
    count <- count + sum(matching_rows[left_cols] & matching_rows[right_cols])
  }
}
