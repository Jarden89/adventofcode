# Solution 05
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

tree_coords <- which(logicalMat, arr.ind = TRUE)

trees_to_check <- logicalMat[seq_len(nrows-1), seq_len(ncols-1), drop = FALSE] |>
  which(arr.ind = TRUE)

count <- 0L

for (n in seq_len(nrow(trees_to_check))) {
  i <- trees_to_check[n,1]
  j <- trees_to_check[n,2]
  
  max_j <- min(nrows - i + j, ncols)
  cols_to_check <- tree_coords[
      tree_coords[,1] == i &
      tree_coords[,2] > j &
      tree_coords[,2] <= max_j, 2]
  
  for (j_val in cols_to_check) {
    i_val <- i + j_val - j
    count <- count + sum(logicalMat[i_val, j] && logicalMat[i_val, j_val])
  }
}
