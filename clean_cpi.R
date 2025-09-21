sub_fn_clean1_cpi <- function(z_in) {
  last_non_na <- function(x) {
    idx <- which(!is.na(x))
    if (length(idx) == 0) NA_integer_ else max(idx)
  }
  z_out <- z_in[, 1:2, drop = FALSE] # drop=FALSE to make the output a one dimensional dataframe, not a vector
  # https://daveveitch.github.io/blog/20210111.html
  for (i in 3:ncol(z_in)) {
    li <- last_non_na(z_in[, i])
    lp <- last_non_na(z_in[, i - 1])
    # keep column i only if it extends beyond previous column
    if (!is.na(li) && !is.na(lp) && li > lp) {
      z_out <- cbind(z_out, z_in[, i, drop = FALSE])
    }
  }
  return (z_out)
}



sub_fn_clean2_cpi <- function(z0, z1_in, z2_in, z3_in) {
  # Sub-function to line up vintages across series.
  d <- as.character(z0[1, , drop = TRUE])
  align <- function(zin, d) {
    headers <- as.character(zin[1, , drop = TRUE])
    # Indices of (first) matches of first argument, d (excluding the first element) in second, columns in zin
    idx <- match(d[-1], headers)
    cbind(
      zin[, 1, drop = FALSE],
      zin[, idx, drop = FALSE]
    )
  }
  z1 <- align(z1_in, d)
  z2 <- align(z2_in, d)
  z3 <- align(z3_in, d)
  return(list(z1 = z1, z2 = z2, z3 = z3))
}
