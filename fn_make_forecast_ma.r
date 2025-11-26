fn_make_forecast_ma <- function(g_p){
  mean_excluding_junk <- function(x, junk) {
    x2 <- x[x != junk]
    if (length(x2) == 0) return(junk)
    mean(x2)
  }
  
  f_g_p = g_p
  last_non_na_infl_value_idx <- max(which(g_p != na_fill_value))
  infl_series_length <- length(g_p)
  for (each_month in last_non_na_infl_value_idx:(infl_series_length-1)){
    idx <- (each_month - J_ma + 1):(each_month)
    f_g_p[each_month+1] <- mean_excluding_junk(f_g_p[idx], na_fill_value)
  }
  return(f_g_p)
}