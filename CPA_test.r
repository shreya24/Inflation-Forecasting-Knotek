# CPA_test in R
# Inputs:
#   lossdiff   : T x 1 numeric vector of loss differences
#   instruments: T x k numeric matrix of instruments (h_t)
#   tau        : forecast horizon (integer >= 1)
# Returns:
#   list(teststat = ..., critval = ..., pval = ...)
#
# Notes:
# - For tau == 1 it computes n*R^2 from regressing a constant (ones) on reg = lossdiff * h_t (no intercept).
# - For tau > 1 it uses a chi-square test with Newey–West (Bartlett) covariance with L = tau - 1.

CPA_test <- function(lossdiff, instruments, tau) {
  stopifnot(is.numeric(lossdiff), is.matrix(instruments), length(lossdiff) == nrow(instruments))
  Tn <- length(lossdiff)
  
  # reg_t = lossdiff_t * h_t  (element-wise by row)
  reg <- sweep(instruments, 1, lossdiff, `*`)  # T x k
  q   <- ncol(reg)
  
  if (tau == 1) {
    # OLS of ones on reg (no intercept)
    y   <- rep(1, Tn)
    beta <- solve(crossprod(reg), crossprod(reg, y))  # (reg' reg)^{-1} reg' y
    err  <- y - reg %*% beta
    r2   <- 1 - mean(err^2)           # since mean(y^2) = 1 when y = 1's and no intercept
    teststat <- Tn * r2
  } else {
    # HAC chi-square with Newey–West covariance
    L <- tau - 1
    zbar <- colMeans(reg)             # k x 1
    omega <- NeweyWest_matrix(reg, L) # k x k
    teststat <- as.numeric(Tn * t(zbar) %*% solve(omega) %*% zbar)
  }
  
  critval <- qchisq(0.95, df = q)
  pval    <- 1 - pchisq(abs(teststat), df = q)
  
  list(teststat = teststat, critval = critval, pval = pval)
}

# Newey–West covariance of the sample mean of g_t (rows are time, columns are moments)
# Omega = Γ_0 + sum_{l=1}^L w_l (Γ_l + Γ_l')
# with Bartlett weights w_l = 1 - l/(L+1), and Γ_l = (1/T) sum_{t=l+1}^T g_t g_{t-l}'
NeweyWest_matrix <- function(g, L) {
  Tn <- nrow(g)
  k  <- ncol(g)
  if (L < 0) stop("Number of lags L must be >= 0")
  # Γ_0
  Gamma0 <- crossprod(g) / Tn
  if (L == 0) return(Gamma0)
  
  Omega <- Gamma0
  for (l in 1:L) {
    w <- 1 - l / (L + 1)
    # lagged cross-covariances: Γ_l = (1/T) sum_{t=l+1}^T g_t g_{t-l}'
    g_t     <- g[(l + 1):Tn, , drop = FALSE]
    g_tlag  <- g[1:(Tn - l), , drop = FALSE]
    Gamma_l <- t(g_t) %*% g_tlag / Tn
    Omega   <- Omega + w * (Gamma_l + t(Gamma_l))
  }
  Omega
}