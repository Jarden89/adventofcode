# Solution i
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
  
  max_j <- min(nrows - i + j, ncols)
  
  cols_to_check <- which(logicalMat[i, (j + 1L):max_j]) + j
  
  if (!length(cols_to_check) > 0L) next
  
  rows_to_check <- i + cols_to_check - j
  
  count <- count + sum(
      logicalMat[rows_to_check, j] &
      logicalMat[cbind(rows_to_check, cols_to_check)]
  )
}
