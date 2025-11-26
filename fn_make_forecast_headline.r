fn_make_forecast_headline <- function(f_g_p,g_p_gasoline_m_sa,f_g_p_core,f_g_p_food){
  last_non_na_infl_value_idx <- max(which(f_g_p != na_fill_value))
  infl_series_length <- length(f_g_p)
  lhs <- f_g_p[(last_non_na_infl_value_idx - tau + 1):(last_non_na_infl_value_idx)]
  rhs1 <- f_g_p_core[(last_non_na_infl_value_idx - tau + 1):(last_non_na_infl_value_idx)]
  rhs2 <- g_p_gasoline_m_sa[(last_non_na_infl_value_idx - tau + 1):(last_non_na_infl_value_idx)]
  rhs3 <- f_g_p_food[(last_non_na_infl_value_idx - tau + 1):(last_non_na_infl_value_idx)]
  fit <- lm(lhs ~ rhs1 + rhs2 + rhs3)
  regr_coeff <- coef(fit)
  

  for (each_month in (last_non_na_infl_value_idx + 1):infl_series_length){
    if(g_p_gasoline_m_sa[each_month] != na_fill_value){
      f_g_p[each_month] <- as.numeric(cbind(1, f_g_p_core[each_month], g_p_gasoline_m_sa[each_month], f_g_p_food[each_month]) %*% 
        c(regr_coeff[1], regr_coeff[2], regr_coeff[3], regr_coeff[4]))
    }
    else{
      f_g_p <- fn_make_forecast_ma(f_g_p)
      break
    }
  }
  return(f_g_p)
}

