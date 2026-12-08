# Solution 01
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
  for (i in seq_len(nrows - l)) {
    for (j in seq_len(ncols - l)) {
      if (logicalMat[i  , j  ] &&
          logicalMat[i+l, j  ] &&
          logicalMat[i  , j+l] &&
          logicalMat[i+l, j+l]) {
        count <- count + 1L
      }
    }
  }
}
