# Solution e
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

# This is all of the coordinates of trees
tree_coords <- which(logicalMat, arr.ind = TRUE)

# If we start in the top left and check to the right, we won't need to check any
# trees in the last row/column of the input.
trees_to_check <- tree_coords[tree_coords[,1] < nrows & tree_coords[,2] < ncols, ]

count <- 0L

for (n in 1:nrow(trees_to_check)) {
  # Position of the current tree.
  i <- trees_to_check[n,1]
  j <- trees_to_check[n,2]
  
  # For each coordinate, we want to get a vector of the values of the columns to the right of it that contain a tree.
  # However, we don't need to check every tree to the right, as our current position may be too low down.
  # For example, in a 5x5 grid, if we are checking for trees in the 4th row, we only need to look one coordinate to the right.
  # If we are checking for trees in the 3rd row, we only need to check for trees that are at most two to the right, and so on.
  # That is: we want to return columns that are no more than `nrows - i` to the right, which would give us a max column of `nrows - i + j`.
  max_j <- nrows - i + j
  cols_to_check <- tree_coords[tree_coords[,1] == i & tree_coords[,2] > j & tree_coords[,2] <= max_j, 2]
  
  for (j_val in cols_to_check) {
    i_val <- i + j_val - j
    count <- count + sum(logicalMat[i_val, j] && logicalMat[i_val, j_val])
  }
}
