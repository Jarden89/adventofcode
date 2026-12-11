# Solution 01
get_2026_loc <- function(input) {
  all_edges <- strsplit(input, split = "-|,") |>
    lapply(as.integer)
  
  original_ids <- all_edges |>
    unlist() |>
    unique() |>
    sort()
  
  num_ids <- length(original_ids)
  square_n <- sqrt(num_ids) |> as.integer()
  all_edges <- lapply(all_edges, \(x) match(x, original_ids))
  
  connections <- vector("list", num_ids)
  for (edge in all_edges) {
    from <- edge[1]
    to <- edge[-1]
    connections[[from]] <- c(connections[[from]], to)
    for (y in to) {
      connections[[y]] <- c(connections[[y]], from)
    }
  }
  connections <- lapply(connections, unique)
  
  num_connections <- (connections |> unlist() |> length())/2
  expected_connections <- 2L*sqrt(num_ids)*(sqrt(num_ids) - 1L)
  if (!(num_connections == expected_connections)) {
    stop("Instructions are incomplete.")
  }
  
  bfs <- function(start) {
    distance <- rep.int(-1L, num_ids)
    distance[start] <- 0L
    
    queue <- integer(num_ids)
    queue[1] <- start
    
    head <- 1L
    tail <- 1L
    
    while (head <= tail) {
      current <- queue[head]
      head <- head + 1L
      
      for (next_id in connections[[current]]) {
        if (distance[next_id] == -1L) {
          distance[next_id] <- distance[current] + 1L
          tail <- tail + 1L
          queue[tail] <- next_id
        }
      }
    }
    return(distance)
  }
  
  corners <- which(lengths(connections) == 2)
  d1 <- bfs(corners[1])
  d2 <- corners[which(d1[corners] == sqrt(num_ids) - 1L)][1] |>
    bfs()
  
  row_coords <- (d1 + d2 - square_n + 3L)/2
  col_coords <- (d1 - d2 + square_n + 1L)/2
  
  grid <- matrix(NA_integer_, square_n, square_n)
  grid[cbind(row_coords, col_coords)] <- original_ids[seq_len(num_ids)]
  
  # Find the coordinate of 2026.
  p_01_valid <- c(47L, 30L)
  v01_02_valid <- c(29L, 59L) - p_01_valid
  
  p_01 <- c(which(grid == 1L, arr.ind = TRUE))
  v01_02 <- c(which(grid == 2L, arr.ind = TRUE)) - p_01
  v01_2026 <- c(which(grid == 2026L, arr.ind = TRUE)) - p_01
  
  # Do we need to reverse the coordinates?
  if (!all(abs(v01_02) == abs(v01_02_valid))) {
    v01_02[c(1,2)] <- v01_02[c(2,1)]
    v01_2026[c(1,2)] <- v01_2026[c(2,1)]
  }
  
  # Correct the sign of the vector?
  v01_2026[which(v01_02 != v01_02_valid)] <- -v01_2026[which(v01_02 != v01_02_valid)]
  
  # Get the position of 2026 on the solution coordinate basis.
  v01_2026_valid <- (p_01_valid + v01_2026) |>
    paste0(collapse = ",")
  
  return(v01_2026_valid)
}

here::here("Inputs", "2026_06_input.txt") |>
  readLines() |>
  get_2026_loc()
