fn_nowcasting <- function(date_m,date_d,date_w,p_gasoline_w,p_oil_d,g_cpi,g_cpi_core,g_cpi_food,g_cpi_gasoline,g_cpi_food_at_home,g_pcepm,g_pcepm_core,g_pcepm_goods_food,pce_switch)	{
  
  na_fill_value=1e10 # number instead of NaNs
  J_ma=12 # number of monthly observations for moving averages (=12 in spirit of Atkeson/Ohanian)
  tau=24 # length of window to estimate model, months
  tau_L=60 # length of rolling window to estimate the 2-stage oil-gasoline error correction model, months=ly observations
  sf_window_years=3 # We construct a seasonal factor for month t in year Y by taking the average difference between the
  # nonseasonally adjusted & seasonally adjusted measures for the same month in the preceding 3 years (to seasonally adjust measure of gasoline price inflation)
  rw_oil_p_Extension_months=1 # number of months over which gasoline prices return to the last observed oil price
  # the spirit of Atkeson and Ohanian (2001)
  
  # nowcasted values to be stored
  f_g_cpi        <- numeric()
  f_g_cpi_core   <- numeric()
  f_g_pcepm      <- numeric()
  f_g_pcepm_core <- numeric()
  
  # n_args <- nargs()
  # if (n_args < 10) {
  #   pce_switch         <- 0
  #   g_cpi_food_at_home <- numeric()
  #   g_pcepm            <- numeric()
  #   g_pcepm_core       <- numeric()
  #   g_pcepm_goods_food <- numeric()
  # }
  # 
  # if (n_args == 13) {
  #   pce_switch <- 1
  # }
  
  source("Oil_Gas_MonthlySeriesConv.r")
  # Oil_Gas_MonthlySeriesConv.r gives - daily oil prices and weekly gasoline prices aggregated to monthly series
  resGasoline <- Gasoline_MonthlySeries_Conversion(p_gasoline_w, date_w, date_m)
  price_gasoline_monthly <- resGasoline$price_gasoline_monthly
  growth_price_gasoline_monthly <- resGasoline$growth_price_gasoline_monthly
  
  price_oil_monthly <- Oil_MonthlySeries_Conversion(p_oil_d, date_d, date_m)
  
  # Use oil prices to forecast gasoline prices
  # function for means that ignore the na fill values
  mean_excluding_junk <- function(x, na_fill_value) {
    x2 <- x[x != na_fill_value]
    if (length(x2) == 0) return(na_fill_value)
    mean(x2)
  }
  
  # --- use random walk forecast for crude oil prices.
  # We always do this. This is only needed for case-1 as per paper. 
  # Used later in code to extend f_p_gasoline_m beyond
  f_price_oil_monthly <- price_oil_monthly
  last_p_oil_d_idx <- max(which(p_oil_d != na_fill_value)) # use last available daily oil price
  last_p_oil_d <- p_oil_d[last_p_oil_d_idx]
  last_p_oil_m_idx <- max(which(price_oil_monthly != na_fill_value))
  
  # add one extra month as per Alquist and Kilian (2010) 
  f_price_oil_monthly[(last_p_oil_m_idx + 1):(last_p_oil_m_idx + rw_oil_p_Extension_months)] <- last_p_oil_d
  
  # seasonally adjust gasoline price movements. This is the calculated πGasoline,NSA(t-1) from the Knotek paper
  g_p_gasoline_m_sa <- rep(na_fill_value, length(date_m))
  g_p_gasoline_errors <- rep(na_fill_value, length(date_m))
  
  start_month_idx <- min(which(growth_price_gasoline_monthly != na_fill_value))
  end_month_idx <- max(which(growth_price_gasoline_monthly != na_fill_value))
  
  for (each_month in start_month_idx:end_month_idx) {
    if (g_cpi_gasoline[each_month] != na_fill_value) {
      g_p_gasoline_errors[each_month] <- growth_price_gasoline_monthly[each_month] - g_cpi_gasoline[each_month]
    }
  }
  
  for (each_month in (start_month_idx + sf_window_years * 12):end_month_idx) { # sf_window_years = 3
    idx <- each_month - 12 * (1:sf_window_years)
    idx <- idx[idx >= 1]
    gasoline_seasonal_factor_t <- mean_excluding_junk(g_p_gasoline_errors[idx], na_fill_value)
    if (gasoline_seasonal_factor_t == na_fill_value) {
      g_p_gasoline_m_sa[each_month] <- growth_price_gasoline_monthly[each_month]
    } else {
      g_p_gasoline_m_sa[each_month] <- growth_price_gasoline_monthly[each_month] - gasoline_seasonal_factor_t
    }
  }
  
  # form forecasts for gasoline prices; use an error correction model, in which two stages are present:
  # 1. p_gasoline_star(t)=a+b*p_oil_m(t)
  # 2. price_gasoline_monthly(t)-price_gasoline_monthly(t-1)=c*(p_oil_m(t)-p_oil_m(t-1))+d*(price_gasoline_monthly(t-1)-p_gasoline_star(t-1))
  f_price_gasoline_monthly <- price_gasoline_monthly
  f_growth_price_gasoline_monthly <- growth_price_gasoline_monthly
  
  end_p_gasoline_m_idx <- max(which(price_gasoline_monthly != na_fill_value))
  start_p_gasoline_m_idx <- max(end_p_gasoline_m_idx - tau_L + 1, min(which(price_gasoline_monthly != na_fill_value)))
  
  # estimate the first stage regression
  # 1. p_gasoline_star(t)=a+b*p_oil_m(t)
  # lm includes intercept by default
  fit_stage1 <- lm(price_gasoline_monthly[start_p_gasoline_m_idx:end_p_gasoline_m_idx] ~ f_price_oil_monthly[start_p_gasoline_m_idx:end_p_gasoline_m_idx])
  regr_coeff_stage1 <- coef(fit_stage1) # b[1] = intercept, b[2] = slope
  
  p_gasoline_star <- rep(na_fill_value, length(price_gasoline_monthly))
  o <- rep(1, end_p_gasoline_m_idx - start_p_gasoline_m_idx + 1)
  p_gasoline_star[start_p_gasoline_m_idx:end_p_gasoline_m_idx] <- cbind(o, f_price_oil_monthly[start_p_gasoline_m_idx:end_p_gasoline_m_idx]) %*% c(regr_coeff_stage1[1], regr_coeff_stage1[2])
  
  # estimate the second stage regression (no intercept)
  # 2. price_gasoline_monthly(t)-price_gasoline_monthly(t-1)=c*(p_oil_m(t)-p_oil_m(t-1))+d*(price_gasoline_monthly(t-1)-p_gasoline_star(t-1))
  # dy - c*(dpo) ~ d*error_correction_term
  lhs <- price_gasoline_monthly[(start_p_gasoline_m_idx + 1):end_p_gasoline_m_idx] - price_gasoline_monthly[start_p_gasoline_m_idx:(end_p_gasoline_m_idx - 1)] -
    regr_coeff_stage1[2] * (f_price_oil_monthly[(start_p_gasoline_m_idx + 1):end_p_gasoline_m_idx] - f_price_oil_monthly[start_p_gasoline_m_idx:(end_p_gasoline_m_idx - 1)])
  # set c = b[2] (given by paper)
  # Hence, b[2] * dpo comes on the left side of the regression equation
  # Use only the 59 months between start_p_gasoline_m_idx & end_p_gasoline_m_idx, as p_gasoline_star is available only for the last 60 months
  rhs <- price_gasoline_monthly[start_p_gasoline_m_idx:(end_p_gasoline_m_idx - 1)] - p_gasoline_star[start_p_gasoline_m_idx:(end_p_gasoline_m_idx - 1)]
  # the fitted values p_gasoline_star come from first-stage regression
  
  # regression without intercept
  # remove the intercept because paper does not keep a constant term
  fit_stage2 <- lm(lhs ~ 0 + rhs)
  regr_coeff_stage2 <- as.numeric(coef(fit_stage2))
  # Now, we have all coefficients from the two-stage regression
  
  # Now, OOS forecasting
  # Look from first OOS month to last index where oil prices are available
  # In turn, we can iterate equation (5) forward one period—keeping its estimated coefficients, and using the value of
  # P̃₍ₜ₋₁₎⁽Gasoline (NSA),⁾, the nowcast of month t oil prices P̂ₜ⁽Oil⁾from above, and
  # monthly oil and gasoline price data through month t-1 to nowcast P̂ₜ⁽Gasoline (NSA)⁾
  p_gasoline_w_mth_to_nowcast_idx <- max(which(f_price_oil_monthly != na_fill_value))

  for (each_mth_to_nowcast in (end_p_gasoline_m_idx + 1):p_gasoline_w_mth_to_nowcast_idx) {
    p_gasoline_star[each_mth_to_nowcast] <- regr_coeff_stage1[1] + regr_coeff_stage1[2] * f_price_oil_monthly[each_mth_to_nowcast]
    f_price_gasoline_monthly[each_mth_to_nowcast] <- f_price_gasoline_monthly[each_mth_to_nowcast - 1] +
      regr_coeff_stage1[2] * (f_price_oil_monthly[each_mth_to_nowcast] - f_price_oil_monthly[each_mth_to_nowcast - 1]) +
      regr_coeff_stage2 * (f_price_gasoline_monthly[each_mth_to_nowcast - 1] - p_gasoline_star[each_mth_to_nowcast - 1])
    
    f_growth_price_gasoline_monthly[each_mth_to_nowcast] <- 100 * (f_price_gasoline_monthly[each_mth_to_nowcast] / f_price_gasoline_monthly[each_mth_to_nowcast - 1] - 1)
  }
  # quick mental check: on RHS, f_p_oil_m is the only one for which index i1, some value will exist

  
  # seasonally adjust gasoline prices growth rate forecasts
  f_g_p_gasoline_m_sa <- g_p_gasoline_m_sa # the g_p_gasoline_m_sa calculated by seasonally adjusting g_p_gasoline_m earlier using last 3 years(on line 65)
  p_gasoline_w_mth_to_sa_idx <- max(which(f_growth_price_gasoline_monthly != na_fill_value))

  for (each_mth_to_sa in (end_p_gasoline_m_idx + 1):p_gasoline_w_mth_to_sa_idx) {
    idx <- each_mth_to_sa - 12 * (1:sf_window_years)
    gasoline_seasonal_factor_t <- mean_excluding_junk(g_p_gasoline_errors[idx], na_fill_value)
    f_g_p_gasoline_m_sa[each_mth_to_sa] <- f_growth_price_gasoline_monthly[each_mth_to_sa] - gasoline_seasonal_factor_t
  }
  
  # Nowcast inflation
  # monthly inflation rates
  f_g_cpi <- g_cpi
  f_g_cpi_core <- g_cpi_core
  if (pce_switch){
    f_g_pcepm <- g_pcepm
    f_g_pcepm_core <- g_pcepm_core
    f_g_pcepm_goods_food <- g_pcepm_goods_food
  }
  
  #for a missing month will have:
  # (1) nothing
  # (2) oil and gasoline prices/forecasts
  # (3) oil and gasoline prices/forecasts and CPI
  # For case 1, make own forecasts for core and headline inflation.
  # For case 2, make a forecast of core and food prices, then combine with gasoline to derive headline.
  # For case 3, convert CPI to PCEPI for one month; beyond that, in case 2 or 1.
  source("fn_make_forecast_ma.r")
  source("fn_make_forecast_headline.r")
  # CPI Inflation
  # Core
  # disaggregates are 0 as per the paper for core nowcasting
  f_g_cpi_core <- fn_make_forecast_ma(g_cpi_core)
  
  # Headline
  f_g_cpi_food <- fn_make_forecast_ma(g_cpi_food)    # First forecast food
  f_g_cpi <- fn_make_forecast_headline(g_cpi,f_g_p_gasoline_m_sa,f_g_cpi_core,f_g_cpi_food) # Combine core & food forecast with available gasoline forecasts
  
  # PCE inflation
  if (pce_switch){
    last_non_na_pce_core_value_idx <- max(which(g_pcepm_core != na_fill_value))
    last_non_na_cpi_core_value_idx <- max(which(g_cpi_core != na_fill_value))
  
  
  # Core
  # Case: have one extra CPI reading
    if (last_non_na_cpi_core_value_idx > last_non_na_pce_core_value_idx){
      lhs <- g_pcepm_core[(last_non_na_pce_core_value_idx - tau + 1): last_non_na_pce_core_value_idx]
      rhs <- g_cpi_core[(last_non_na_pce_core_value_idx - tau + 1): last_non_na_pce_core_value_idx]
      keep <- (lhs != na_fill_value) & (rhs != na_fill_value) &
        is.finite(lhs) & is.finite(rhs)
      df <- data.frame(lhs = lhs[keep], rhs = rhs[keep])
      fit <- lm(lhs ~ rhs, data = df)
      regr_coeff_Core_PCE <- as.numeric(coef(fit))
      mths_to_extend_coreCPI_to_corePCE <- last_non_na_cpi_core_value_idx - last_non_na_pce_core_value_idx
      if (mths_to_extend_coreCPI_to_corePCE){
        for (each_month in 1:mths_to_extend_coreCPI_to_corePCE){
          f_g_pcepm_core[last_non_na_pce_core_value_idx + each_month] <- regr_coeff_Core_PCE[1] + regr_coeff_Core_PCE[2] * g_cpi_core[last_non_na_pce_core_value_idx+each_month]
        }
      }
    }
    
    f_g_pcepm_core=fn_make_forecast_ma(f_g_pcepm_core)
    

    last_pce_gf <- max(which(g_pcepm_goods_food != na_fill_value))
    last_cpi_fah <- max(which(g_cpi_food_at_home != na_fill_value))
    if (length(last_pce_gf) && length(last_cpi_fah) && last_cpi_fah > last_pce_gf) {
      k <- last_cpi_fah - last_pce_gf
      for (j in 1:k) {
        f_g_pcepm_goods_food[last_pce_gf + j] <- g_cpi_food_at_home[last_pce_gf + j]
      }
    }
    f_g_pcepm_goods_food <- fn_make_forecast_ma(f_g_pcepm_goods_food)
    
    last_non_na_pce_value_idx <- max(which(g_pcepm != na_fill_value))
    last_non_na_cpi_value_idx <- max(which(g_cpi != na_fill_value))
    
    
    # Case: have one extra CPI reading
    # Extend additional headline CPI to headline PCE
    if (last_non_na_cpi_value_idx > last_non_na_pce_value_idx){
      lhs <- g_pcepm[(last_non_na_pce_value_idx - tau + 1): last_non_na_pce_value_idx]
      rhs <- g_cpi[(last_non_na_pce_value_idx - tau + 1): last_non_na_pce_value_idx]
      keep <- (lhs != na_fill_value) & (rhs != na_fill_value) &
        is.finite(lhs) & is.finite(rhs)
      df <- data.frame(lhs = lhs[keep], rhs = rhs[keep])
      fit <- lm(lhs ~ rhs, data = df)
      regr_coeff_PCE <- as.numeric(coef(fit))
      mths_to_extend_headlineCPI_to_headlinePCE <- last_non_na_cpi_value_idx - last_non_na_pce_value_idx
      if (mths_to_extend_headlineCPI_to_headlinePCE){
        for (each_month in 1:mths_to_extend_headlineCPI_to_headlinePCE){
          f_g_pcepm[last_non_na_pce_value_idx + each_month] <- regr_coeff_PCE[1] + regr_coeff_PCE[2] * g_cpi[last_non_na_pce_value_idx+each_month]
        }
      }
    }
    
    f_g_pcepm <- fn_make_forecast_headline(f_g_pcepm,f_g_p_gasoline_m_sa,f_g_pcepm_core,f_g_pcepm_goods_food)
  }
  list(
    f_g_cpi = f_g_cpi,
    f_g_cpi_core = f_g_cpi_core,
    f_g_pcepm = f_g_pcepm,
    f_g_pcepm_core = f_g_pcepm_core
  )
}










