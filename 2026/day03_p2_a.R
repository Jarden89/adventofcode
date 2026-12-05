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

tree_coords <- which(logicalMat, arr.ind = TRUE)

trees_to_check <- logicalMat[seq_len(nrows-1), seq_len(ncols-1), drop = FALSE] |>
  which(arr.ind = TRUE)

count <- 0L

for (n in seq_len(nrow(trees_to_check))) {
  # We keep the same code from before to count the regular squares.
  i <- trees_to_check[n,1]
  j <- trees_to_check[n,2]
  
  max_j <- min(nrows - i + j, ncols)
  
  cols_to_check <- which(logicalMat[i, (j + 1L):max_j]) + j
  rows_to_check <- i + cols_to_check - j
  
  count <- count + sum(
    logicalMat[rows_to_check, j] &
      logicalMat[cbind(rows_to_check, cols_to_check)]
  )
  
  # These are all the coordinates to the right and below the current tree.
  other_trees <- logicalMat[(i + 1L):nrows, (j + 1L):ncols, drop = FALSE] |>
    which(arr.ind = TRUE)
  
  for (m in seq_len(nrow(other_trees))) {
    # These are the displacements to those trees.
    i_diff <- other_trees[m,1]
    j_diff <- other_trees[m,2]
    
    # And these are the new coordinates that we need to check.
    i_3 <- i + j_diff
    j_3 <- j - i_diff
    i_4 <- i + j_diff + i_diff
    j_4 <- j - i_diff + j_diff
    new_coords <- c(i_3, j_3, i_4, j_4)
    
    # We require these coordinates to be positive (>=1) and within the bounds
    # of the input, then we check for trees in both coordinates.
    if (all(new_coords > 0) && all(new_coords <= max(nrows, ncols))) {
      count <- count + (logicalMat[i_3, j_3] && logicalMat[i_4, j_4])
    }
  }
}
