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

tree_coords <- which(logicalMat, arr.ind = TRUE)

trees_to_check <- logicalMat[seq_len(nrows-1), seq_len(ncols-1), drop = FALSE] |>
  which(arr.ind = TRUE)

count <- 0L

for (n in seq_len(nrow(trees_to_check))) {
  i <- trees_to_check[n,1]
  j <- trees_to_check[n,2]
  
  # These are all the coordinates to the right and below the current tree
  # (including the same row).
  positions <- logicalMat[i:nrows, (j + 1L):ncols, drop = FALSE] |>
    which(arr.ind = TRUE)
  
  # These are the relative positions to the current tree.
  displacements <- positions
  displacements[,1] <- displacements[,1] - 1L
  valid_displacements <- displacements[which(
    rowSums(displacements) <= nrows - i &
      displacements[,1] < j &
      displacements[,1] - displacements[,2] >= j - ncols
  ),,drop = FALSE]
  
  
  for (m in seq_len(nrow(valid_displacements))) {
    # These are the displacements to those trees.
    i_diff <- valid_displacements[m,1]
    j_diff <- valid_displacements[m,2]
    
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
