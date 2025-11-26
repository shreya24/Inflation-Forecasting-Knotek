Gasoline_MonthlySeries_Conversion <- function(price_gasoline_weekly, date_w, date_m){
  price_gasoline_weekly <- data.frame(price_gasoline_weekly) #passed p_gasoline_w is a vector of numeric values
  ymd_date_w <- matrix(0, nrow = nrow(price_gasoline_weekly), ncol = 3)
  
  for (each_week in 1:nrow(price_gasoline_weekly)) {
    ymd_date_w[each_week, 1] <- floor(date_w[each_week] / 10000) #year
    ymd_date_w[each_week, 2] <- floor((date_w[each_week] - 10000 * ymd_date_w[each_week, 1]) / 100) #month
    ymd_date_w[each_week, 3] <- round(date_w[each_week] - 10000 * ymd_date_w[each_week, 1] - 100 * ymd_date_w[each_week, 2]) #date
  }
  
  start_date_date_w <- ymd_date_w[1, 1] + ymd_date_w[1, 2] / 100 # example format: 1993.04
  end_date_date_w <- ymd_date_w[nrow(ymd_date_w), 1] + ymd_date_w[nrow(ymd_date_w), 2] / 100
  
  start_month_idx_date_m <- which(date_m == start_date_date_w) #index from monthly date_m corresponding to weekly data
  end_month_idx_date_m <- which(date_m == end_date_date_w) #index from monthly date_m corresponding to weekly data
  
  price_gasoline_monthly <- matrix(na_fill_value, nrow = length(date_m), ncol = 1)
  growth_price_gasoline_monthly <- matrix(na_fill_value, nrow = length(date_m), ncol = 1)

  for (each_month_idx in start_month_idx_date_m:end_month_idx_date_m) {
    y_date_m <- round(date_m[each_month_idx])
    m_date_m <- round(100 * date_m[each_month_idx]) - 100 * round(date_m[each_month_idx])
    y_m_idx_p_gas_weekly <- which(ymd_date_w[, 1] == y_date_m & ymd_date_w[, 2] == m_date_m) #back to weekly data
    
    y_m_p_gas_weekly <- price_gasoline_weekly[y_m_idx_p_gas_weekly, 1]
    y_m_p_gas_weekly <- y_m_p_gas_weekly[y_m_p_gas_weekly != na_fill_value]
    
    if (length(y_m_p_gas_weekly) > 0) {
      price_gasoline_monthly[each_month_idx, 1] <- mean(y_m_p_gas_weekly)
      if (each_month_idx > 1 && price_gasoline_monthly[each_month_idx - 1, 1] != na_fill_value) {
        growth_price_gasoline_monthly[each_month_idx, 1] <- 100 * (price_gasoline_monthly[each_month_idx, 1] / price_gasoline_monthly[each_month_idx - 1, 1] - 1)
      }
    }
  }
  
  # Flatten matrices into vectors for convenience
  price_gasoline_monthly <- as.vector(price_gasoline_monthly)
  growth_price_gasoline_monthly <- as.vector(growth_price_gasoline_monthly)
  list(
    price_gasoline_monthly = price_gasoline_monthly,
    growth_price_gasoline_monthly = growth_price_gasoline_monthly
  )
}


Oil_MonthlySeries_Conversion <- function(price_oil_daily, date_d, date_m){
  price_oil_daily <- data.frame(price_oil_daily)
  ymd_date_d <- matrix(0, nrow = nrow(price_oil_daily), ncol = 3)
  
  for (each_day in 1:nrow(price_oil_daily)) {
    ymd_date_d[each_day, 1] <- floor(date_d[each_day] / 10000) #year
    ymd_date_d[each_day, 2] <- floor((date_d[each_day] - 10000 * ymd_date_d[each_day, 1]) / 100) #month
    ymd_date_d[each_day, 3] <- round(date_d[each_day] - 10000 * ymd_date_d[each_day, 1] - 100 * ymd_date_d[each_day, 2]) #date
  }
  
  start_date_date_d <- ymd_date_d[1, 1] + ymd_date_d[1, 2] / 100 # example format: 1987.05
  end_date_date_d <- ymd_date_d[nrow(ymd_date_d), 1] + ymd_date_d[nrow(ymd_date_d), 2] / 100 # 2015.06
  
  start_month_idx_date_m <- which(date_m == start_date_date_d) #index from monthly date_m corresponding to daily data
  end_month_idx_date_m <- which(date_m == end_date_date_d) #index from monthly date_m corresponding to daily data
  
  price_oil_monthly <- rep(na_fill_value, length(date_m))

  for (each_month_idx in start_month_idx_date_m:end_month_idx_date_m) {
    y_date_m <- round(date_m[each_month_idx])
    m_date_m <- round(100 * date_m[each_month_idx]) - 100 * round(date_m[each_month_idx])
    
    y_m_idx_p_oil_daily <- which(ymd_date_d[, 1] == y_date_m & ymd_date_d[, 2] == m_date_m) #back to daily data
    
    y_m_p_oil_daily <- price_oil_daily[y_m_idx_p_oil_daily, 1]
    y_m_p_oil_daily <- y_m_p_oil_daily[y_m_p_oil_daily != na_fill_value]
    
    if (length(y_m_p_oil_daily) > 0) {
        price_oil_monthly[each_month_idx] <- mean(y_m_p_oil_daily)
    }
  }
  return(price_oil_monthly)
}
