soln_2026_03_01 <- function(input) {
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
  
  tree_rows <- trees_to_check[,1]
  tree_cols <- trees_to_check[,2]
  
  count <- 0L
  
  for (n in seq_len(length(tree_rows))) {
    i <- tree_rows[n]
    j <- tree_cols[n]
    
    max_j <- min(nrows - i + j, ncols)
    
    cols_to_check <- which(logicalMat[i, (j + 1L):max_j]) + j
    rows_to_check <- i + cols_to_check - j
    
    count <- count + sum(
        logicalMat[rows_to_check, j] &
        logicalMat[rows_to_check + (cols_to_check - 1L) * nrows]
    )
  }
  return(count)
}
