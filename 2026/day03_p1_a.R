# Solution a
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
  # Starting top left at [1, 1] we iterate over each possible square and
  # increment `count` if all four vertices are non-zero.
  for (i in seq_len(nrows - l)) {
    for (j in seq_len(ncols - l)) {
      # Seeing as values are logical we can just check they're all `TRUE`.
      if (logicalMat[i  , j  ] &&
          logicalMat[i+l, j  ] &&
          logicalMat[i  , j+l] &&
          logicalMat[i+l, j+l]) {
        count <- count + 1L
      }
    }
  }
}
