soln_2026_03_02 <- function(input) {
  nrows <- length(input)
  ncols <- nchar(input[1])
  
  logicalMat <- matrix(
    data = (input |> paste0(collapse = "") |> charToRaw()) == charToRaw("#"),
    nrow = nrows,
    ncol = ncols,
    byrow = TRUE
  )
  
  tree_coords <- which(logicalMat, arr.ind = TRUE)
  
  all_tree_rows <- tree_coords[,1]
  all_tree_cols <- tree_coords[,2]
  
  trees_to_check <- logicalMat[seq_len(nrows-1), seq_len(ncols-1), drop = FALSE] |>
    which(arr.ind = TRUE)
  
  tree_rows <- trees_to_check[,1]
  tree_cols <- trees_to_check[,2]
  
  count <- 0L
  
  for (n in seq_len(length(tree_rows))) {
    i <- tree_rows[n]
    j <- tree_cols[n]
    
    # NON-ROTATING SQUARES: same as part 1.
    max_j <- min(nrows - i + j, ncols)
    
    cols_to_check <- which(logicalMat[i, (j + 1L):max_j]) + j
    rows_to_check <- i + cols_to_check - j
    
    count <- count + sum(
        logicalMat[rows_to_check, j] &
        logicalMat[rows_to_check + (cols_to_check - 1L) * nrows]
    )
    
    # ROTATING SQUARES
    if (i > nrows - 2L || j == 1L) next
    
    i_diff <- all_tree_rows - i
    j_diff <- all_tree_cols - j
    
    valid <- (
      i_diff > 0L &
        j_diff > 0L &
        i_diff < j &
        i_diff + j_diff <= nrows - i &
        j_diff - i_diff <= ncols - j
    )
    
    if (!any(valid)) next
    i_diff <- i_diff[valid]
    j_diff <- j_diff[valid]
    
    i_3 <- i + j_diff
    j_3 <- j - i_diff
    i_4 <- i + j_diff + i_diff
    j_4 <- j - i_diff + j_diff
    
    count <- count + sum(
        logicalMat[i_3 + (j_3 - 1L) * nrows] &
        logicalMat[i_4 + (j_4 - 1L) * nrows]
    )
  }
  return(count)
}
