
find_path <- function(maze, point_start, point_end) {
  sciezka <- list(point_start)
  odwiedzone <- list(point_start)
  
  while (length(sciezka) > 0) {
    aktualny <- sciezka[[length(sciezka)]]
    
    if (all(aktualny == point_end)) {
      return(sciezka)
    }
    
    znaleziono_krok <- FALSE
    
    for (i in 1:length(maze)) {
      kandydat <- NULL
      
      if (all(maze[[i]]$from == aktualny)) {
        kandydat <- maze[[i]]$to
      } else if (all(maze[[i]]$to == aktualny)) {
        kandydat <- maze[[i]]$from
      }
      
      if (!is.null(kandydat)) {
        czy_bylismy <- any(sapply(odwiedzone, function(x) all(x == kandydat)))
        
        if (!czy_bylismy) {
          sciezka[[length(sciezka) + 1]] <- kandydat
          odwiedzone[[length(odwiedzone) + 1]] <- kandydat
          znaleziono_krok <- TRUE
          break
        }
      }
    }
    
    if (!znaleziono_krok) {
      sciezka <- sciezka[-length(sciezka)]
    }
  }
  
  return(list())
}

plot_maze <- function(maze, width_path = 10, width_wall = 2, col_path = "white", col_wall = "black") {
  max_r <- max(sapply(maze, function(x) c(x$from[1], x$to[1])))
  max_c <- max(sapply(maze, function(x) c(x$from[2], x$to[2])))
  
  plot(1, 1, col = "white",
       xlim = c(0.5, max_c + 0.5),
       ylim = c(max_r + 0.5, 0.5),
       xlab = "", ylab = "",
       axes = FALSE,
       asp = 1)
  
  for (i in 1:length(maze)) {
    os_x <- c(maze[[i]]$from[2], maze[[i]]$to[2])
    os_y <- c(maze[[i]]$from[1], maze[[i]]$to[1])
    lines(os_x, os_y, lwd = width_path + width_wall, col = col_wall)
  }
  
  for (i in 1:length(maze)) {
    os_x <- c(maze[[i]]$from[2], maze[[i]]$to[2])
    os_y <- c(maze[[i]]$from[1], maze[[i]]$to[1])
    lines(os_x, os_y, lwd = width_path, col = col_path)
  }
}

plot_path <- function(p, ...) {
  if (length(p) == 0) return(invisible(NULL))
  os_x <- sapply(p, function(punkt) punkt[2])
  os_y <- sapply(p, function(punkt) punkt[1])
  
  lines(x = os_x, y = os_y, ...)
}

plot_cell <- function(x, ...) {
  points(x = x[2], y = x[1], ...)
}