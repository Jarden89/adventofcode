# Solution 03
input <- here::here("Inputs", "2026_03_input.txt") |>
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

for (l in seq_len(min(nrows, ncols) - 1L)) {
  upper_rows <- seq_len(nrows - l)
  lower_rows <- upper_rows + l
  for (j in seq_len(ncols - l)) {
    matching_cols <- logicalMat[,j] & logicalMat[,j+l]
    count <- count + sum(matching_cols[upper_rows] & matching_cols[lower_rows])
  }
}
