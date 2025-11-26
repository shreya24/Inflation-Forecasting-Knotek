fn_compute_g_monthly <- function(x) {
  # input: dataframe
  # output: list of vectors
  data <- x
  data <- as.data.frame(lapply(data, function(col) as.numeric(col)))
  
  r <- nrow(data)
  c <- ncol(data)
  
  # Initialize with na_fill_value
  g_x <- matrix(na_fill_value, nrow = r, ncol = c)
  g_x_dln <- matrix(na_fill_value, nrow = r, ncol = c)
  
  for (j in seq_len(c)) {
    col <- data[[j]]
    valid_idx <- which(col != na_fill_value)
    if (length(valid_idx) > 1) {
      for (i in valid_idx[-1]) { #valid_idx[-1] as we need i-1 later
        if (col[i] != na_fill_value && col[i - 1] != na_fill_value) {
          g_x[i, j]     <- 100 * (col[i] / col[i - 1] - 1)
          g_x_dln[i, j] <- 100 * log(col[i] / col[i - 1])
        }
      }
    }
  }
  
  list(
    g_x = g_x,
    g_x_dln = g_x_dln
  )
}