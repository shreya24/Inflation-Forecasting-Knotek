###################
delete_no_new_data_only_sf <- function(z_in) {
  # The function loads the raw inflation series data and deletes columns that only revise old seasonal factors.
  # Example, for observation_date: 12/1/2004
  # But first column to have N/A: CPILFESL_20050218 did not have any new data added, only revision basis seasonal factor and other factors.
  # The next column: CPIAUCSL_20050223 extended real-time column by one row from the last, i.e. added new data.
  # Same for observation_date: 12/1/2007, real-time vintage: CPIAUCSL_20080116 and CPIAUCSL_20080215
  # Same month, 2 dates are given. First date is irrelevant. Hence, remove that column.
  last_non_na <- function(x) {
    non_na_idx <- which(!is.na(x))
    if (length(non_na_idx) == 0) NA_integer_ else max(non_na_idx)
  }
  z_out <- z_in[, 1:2, drop = FALSE] # drop=FALSE to make the output a one dimensional dataframe, not a vector
  # https://daveveitch.github.io/blog/20210111.html
  for (each_col in 3:ncol(z_in)) {
    index_current_col_max_nonna <- last_non_na(z_in[[each_col]]) # double brackets [[ ]] returns ith column as a vector, drops all dataframe-ness
    # # without drop = FALSE, z_in[, each_col] is same as z_in[[each_col]]
    index_previous_col_max_nonna <- last_non_na(z_in[[each_col - 1]])
    # keep column each_col only if it extends beyond previous column
    if (!is.na(index_current_col_max_nonna) && !is.na(index_previous_col_max_nonna) && index_current_col_max_nonna > index_previous_col_max_nonna) {
      z_out[[names(z_in)[each_col]]] <- z_in[[each_col]] #copies column from z_in along with column names
    }
  }
  z_out <- as.data.frame(z_out)
  return(z_out)
}
###################

###################
align_vintages_across_series <- function(z0, z1_in, z2_in, z3_in) {
  # Sub-function to line up vintages across series.
  z0 <- as.data.frame(z0)
  z1_in <- as.data.frame(z1_in)
  z2_in <- as.data.frame(z2_in)
  z3_in <- as.data.frame(z3_in)
  
  d <- colnames(z0)
  align <- function(zin, d) {
    zin <- as.data.frame(zin)
    headers <- colnames(zin)
    # Indices of (first) matches of first argument, d (excluding the first element) in second, columns in zin
    idx <- match(d[-1], headers[-1]) + 1
    keep <- !is.na(idx)
    have <- idx[keep] 
    out <- cbind(
      zin[, 1, drop = FALSE],
      zin[, have, drop = FALSE]
    )
    as.data.frame(out)
  }
  z1 <- align(z1_in, d)
  z2 <- align(z2_in, d)
  z3 <- align(z3_in, d)
  return(list(z1 = z1, z2 = z2, z3 = z3))
}
###################