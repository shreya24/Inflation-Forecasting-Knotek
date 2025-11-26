fn_compute_metric_m <- function(date_m, x_rt, h) {

  is_not_junk <- function(v) !is.na(v) & v != na_fill_value
  
  # Initialize outputs with na_fill_value
  n_dates <- length(date_m)
  g_x           <- rep(na_fill_value, n_dates)
  g_x_yoy       <- rep(na_fill_value, n_dates)
  g_x_dln       <- rep(na_fill_value, n_dates)
  g_x_yoy_dln   <- rep(na_fill_value, n_dates)
  
  # Ensure character dates for matching
  date_col <- as.character(x_rt[[1]])
  cols_vintage <- 2:ncol(x_rt)
  n_rows <- nrow(x_rt)
  
  for (i1 in cols_vintage) {
    # i2: latest observed value for that real-time vintage
    col_vals <- x_rt[[i1]]
    nz_idx <- which(is_not_junk(col_vals))
    if (length(nz_idx) == 0) next
    i2 <- max(nz_idx)
    
    # i3: index for that observation_date in date_m
    i3 <- match(date_col[i2], date_m)
    # Indices of (first) matches of first argument, date_col[i2] in second, date_m
    if (is.na(i3)) next
    
    # i4: look-ahead row (bounded at last row)
    # To incorporate more complete source
    # data but not necessarily methodological revisions that may have been impossible to
    # predict, we treat the third monthly estimate of PCE prices as “truth,” similar to Tulip
    # (2009) and a number of other researchers; we treat CPI symmetrically.
    i4 <- min(i2 + h, n_rows)
    
    # i5: first available real-time vintage (column number) for this particular row vector
    row_vals <- unlist(x_rt[i4, cols_vintage], use.names = FALSE)
    valid_cols <- cols_vintage[is_not_junk(row_vals)]
    if (length(valid_cols) == 0) next
    chosen_col <- min(valid_cols)
    
    # Monthly change: need i2 and i2-1 available in chosen_col
    if (i2 - 1 >= 1) {
      v_t   <- x_rt[i2,   chosen_col][[1]]
      v_tm1 <- x_rt[i2-1, chosen_col][[1]]
      if (is_not_junk(v_t) && is_not_junk(v_tm1) && v_tm1 != 0) {
        g_x[i3]     <- 100 * (v_t / v_tm1 - 1)
        g_x_dln[i3] <- 100 * log(v_t / v_tm1)
      }
    }
    
    # YoY change: need i2 and i2-12 available in chosen_col
    if (i2 - 12 >= 1) {
      v_t    <- x_rt[i2,    chosen_col][[1]]
      v_tm12 <- x_rt[i2-12, chosen_col][[1]]
      if (is_not_junk(v_t) && is_not_junk(v_tm12) && v_tm12 != 0) {
        g_x_yoy[i3]     <- 100 * (v_t / v_tm12 - 1)
        g_x_yoy_dln[i3] <- 100 * log(v_t / v_tm12)
      }
    }
  }
  
  list(
    g_x = g_x,
    g_x_yoy = g_x_yoy,
    g_x_dln = g_x_dln,
    g_x_yoy_dln = g_x_yoy_dln
  )
}