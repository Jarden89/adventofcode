# Solution 02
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
  left_cols <- seq_len(ncols - l)
  right_cols <- left_cols + l
  for (i in seq_len(nrows - l)) {
    matching_rows <- logicalMat[i,] & logicalMat[i + l,]
    count <- count + sum(matching_rows[left_cols] & matching_rows[right_cols])
  }
}
