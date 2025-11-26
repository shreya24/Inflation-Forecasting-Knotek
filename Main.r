if (!require("midasr")) {
  install.packages("midasr") 
  library(midasr)
}
library(zoo)
library(dplyr)
if (!require("anytime")) {
  install.packages("anytime") 
  library(anytime)}
library(lubridate)
library(ggplot2)
if (!require("forecast")) {
  install.packages("forecast") 
  library(forecast)
}
library(readxl)
library(openxlsx)
library(knitr)

###################
# Before running below function, manually all observation dates were set to 
# start at: 1947 Jan and end at: 2025 Aug
source("Load_Data_Series.R")
cat("Finished loading inflation series\n")
###################

###################
# Setting up some variables to be used for various exercises in the paper
last_quarter <- 2015.2 # final quarter for which have data
last_month <- 2015.06 # final month for which have data
last_quarter_with_revisions <- 2014.4 # final quarter that has been subject to revisions--note, this will likely be determined by CPI,
# which is revised at the beginning of the year--choose the earlier of the series
last_month_with_revisions <- 2014.12 # final month that has been subject to revisions, again based on CPI
first_quarter_for_revisions <- 2000.2 # first quarter in which have both CPI and PCE real-time data
first_month_for_revisions <- 2000.06 # first month in which have both CPI and PCE real-time data
exclude_2008q4_switch <- 1 # toggle is on, exclude 2008Q4 from quarterly exercise
pce_core_2001_switch_m <- 1 # 9/11 toggle is on for monthly data, exclude 9/2001 and 10/2001
pce_core_2001_switch_q <- 1 # 9/11 toggle is on for quarterly data, exclude 2001.3 and 2001.4
pce_2001_switch_m <- 1 # 9/11 toggle is on for monthly data, exclude 9/2001 and 10/2001
pce_2001_switch_q <- 1 # 9/11 toggle is on for quarterly data, exclude 2001.3 and 2001.4
h <- 2 # number of months into the future to go to look back and compute inflation
# h=0 means use first release
pce_switch <- 1 # PCE toggle is on, compute PCE nowcasts
start_month <- 2000.09 # real-time PCE starts 8/2000
end_month <- 2015.06 # month to end the analysis
start_month_yoy_modugno <- 2001.01 # per Modugno; month to end the analysis
end_month_yoy_modugno <- 2011.12 # per Modugno 
start_quarter <- 2000.4 # real-time PCE starts 8/2000
end_quarter <- 2015.2 # quarter to end the analysis
final_data_switch <- 0 # Toggle for pseudo real-time analysis is off, use actual real-time data

# Quarters to use for Blue Chip comparison (CPI only)
start_quarter_bcei <- 1999.2 # real-time CPI starts 2/1999
end_quarter_bcei <- 2015.2 # quarter to end the analysis

# Quarters to use for Survey of Professional Forecasters
start_quarter_spf <- 1999.2 # SPF core CPI, PCE, and core PCE start 2007.1
end_quarter_spf <- 2015.2 # quarter to end the analysis

# Quarters to use for Greenbook
start_quarter_gb <- 1999.2 # PCE and core PCE start 2000.1
end_quarter_gb <- 2009.4 # quarter to end the analysis

na_fill_value <- 1e10 # number instead of NaNs
J_ma <- 12 # number of monthly observations for moving averages (=12 in spirit of Atkeson/Ohanian)
tau <- 24 # length of window to estimate model, months
tau_L <- 60 # length of rolling window to estimate the 2-stage oil-gasoline error correction model, months=ly observations
sf_window_years <- 3 # We construct a seasonal factor for month t in year Y by taking the average difference between the
# nonseasonally adjusted & seasonally adjusted measures for the same month in the preceding 3 years (to seasonally adjust measure of gasoline price inflation)
rw_oil_p_Extension_months <- 1 # number of months over which gasoline prices return to the last observed oil price
###################

###################
source("PreProcessing_Series.R")
###################

###################
# remove pure seasonals; next release comes out shortly afterward
cpi_rt <- delete_no_new_data_only_sf(CPI_Headline)
cpi_core_rt <- delete_no_new_data_only_sf(CPI_Core)
cpi_food_rt <- delete_no_new_data_only_sf(Food_CPI)
cpi_gasoline_rt <- delete_no_new_data_only_sf(CPI_gasoline_combined)
pce_rt <- delete_no_new_data_only_sf(PCE_Headline)
pce_core_rt <- delete_no_new_data_only_sf(PCE_Core)
# For both PCE Headline and PCE Core,
# 20031223 real-time vintage. too short column. above fn corrects it.
# 20090804 real-time vintage. too short column. above fn corrects it.
price_oil_daily_rt <- daily_oil_df
price_gasoline_weekly_rt <- weekly_gasoline_df
cpi_nsa_rt <- CPI_NSA[,2]
cpi_core_nsa_rt <- CPI_Core_NSA[,2]

# line up vintages across series
i1 <- ncol(cpi_rt)
i2 <- ncol(cpi_core_rt)
i3 <- ncol(cpi_food_rt)
i4 <- ncol(cpi_gasoline_rt)
sizes <- c(i1, i2, i3, i4)
pp <- which.min(sizes)
if (pp == 1) {
  res <- align_vintages_across_series(cpi_rt, cpi_core_rt, cpi_food_rt, cpi_gasoline_rt)
  cpi_core_rt    <- res$z1
  cpi_food_rt    <- res$z2
  cpi_gasoline_rt <- res$z3
}
if (pp == 2) {
  res <- align_vintages_across_series(cpi_core_rt, cpi_rt, cpi_food_rt, cpi_gasoline_rt)
  cpi_rt         <- res$z1
  cpi_food_rt    <- res$z2
  cpi_gasoline_rt <- res$z3
}
if (pp == 3) {
  res <- align_vintages_across_series(cpi_food_rt, cpi_rt, cpi_core_rt, cpi_gasoline_rt)
  cpi_rt         <- res$z1
  cpi_core_rt    <- res$z2
  cpi_gasoline_rt <- res$z3
}
if (pp == 4) {
  res <- align_vintages_across_series(cpi_gasoline_rt, cpi_rt, cpi_core_rt, cpi_food_rt)
  cpi_rt      <- res$z1
  cpi_core_rt <- res$z2
  cpi_food_rt <- res$z3
}
cat("Finished pre-processing inflation series\n")
###################

###################
date_m <- cpi_rt[1:nrow(cpi_rt), 1]

date_q <- outer(1947:round(last_quarter), c(0.1, 0.2, 0.3, 0.4), FUN = "+")
date_q <- as.vector(t(date_q))
date_q <- date_q[date_q <= last_quarter]

date_w <- weekly_gasoline_dates[weekly_gasoline_index]
date_d <- daily_oil_dates[daily_oil_index]
###################

###################
na_fill_value_m <- rep(na_fill_value, length(date_m))
na_fill_value_q <- rep(na_fill_value, length(date_q))

price_oil_daily_rt[is.na(price_oil_daily_rt)] <- na_fill_value
price_gasoline_weekly_rt[is.na(price_gasoline_weekly_rt)] <- na_fill_value
cpi_rt[is.na(cpi_rt)] <- na_fill_value #nrow=944 #ncol=317
cpi_core_rt[is.na(cpi_core_rt)] <- na_fill_value #nrow=944 #ncol=317 
cpi_food_rt[is.na(cpi_food_rt)] <- na_fill_value #nrow=944 #ncol=317
cpi_gasoline_rt[is.na(cpi_gasoline_rt)] <- na_fill_value #nrow=944 #ncol=317
pce_rt[is.na(pce_rt)] <- na_fill_value #nrow=944 #ncol=303 
pce_core_rt[is.na(pce_core_rt)] <- na_fill_value #nrow=944 #ncol=303
cpi_nsa_rt[is.na(cpi_nsa_rt)] <- na_fill_value #dataframe #nrow=944 #ncol=1
cpi_core_nsa_rt[is.na(cpi_core_nsa_rt)] <- na_fill_value #dataframe #nrow=944 #ncol=1
###################

###################
source("fn_compute_metric_monthly.r")
# Compute growth rate for truth value 2 months ahead
# Monthly--use simple (non-annualized) percent change
# For each observation date, find one growth rate percentage change
# for the series released 
# inflation series released are just inflation values. Needed ton be converted to growth rates
res_cpi <- fn_compute_metric_m(date_m,cpi_rt,h)
g_cpi_metric      <- res_cpi$g_x
g_cpi_metric_yoy <- res_cpi$g_x_yoy
g_cpi_metric_dln <- res_cpi$g_x_dln
g_cpi_metric_yoy_dln <- res_cpi$g_x_yoy_dln

res_cpi_core <- fn_compute_metric_m(date_m,cpi_core_rt,h)
g_cpi_core_metric      <- res_cpi_core$g_x
g_cpi_core_metric_yoy <- res_cpi_core$g_x_yoy
g_cpi_core_metric_dln <- res_cpi_core$g_x_dln
g_cpi_core_metric_yoy_dln <- res_cpi_core$g_x_yoy_dln

res_pcepm <- fn_compute_metric_m(date_m,pce_rt,h)
g_pcepm_metric      <- res_pcepm$g_x
g_pcepm_metric_yoy <- res_pcepm$g_x_yoy
g_pcepm_metric_dln <- res_pcepm$g_x_dln
g_pcepm_metric_yoy_dln <- res_pcepm$g_x_yoy_dln

res_pcepm_core <- fn_compute_metric_m(date_m,pce_core_rt,h)
g_pcepm_core_metric <- res_pcepm_core$g_x
g_pcepm_core_metric_yoy <- res_pcepm_core$g_x_yoy
g_pcepm_core_metric_dln <- res_pcepm_core$g_x_dln
g_pcepm_core_metric_yoy_dln <- res_pcepm_core$g_x_yoy_dln
###################

###################
# Year-over-year metric for NSA CPI is special
g_cpi_nsa_metric_yoy      <- rep(na_fill_value, length(date_m))
g_cpi_nsa_metric_yoy_dln  <- rep(na_fill_value, length(date_m))
g_cpi_core_nsa_metric_yoy <- rep(na_fill_value, length(date_m))

cpi_nsa_rt <- cpi_nsa_rt[[1]]
cpi_core_nsa_rt <- cpi_core_nsa_rt[[1]]
idx <- which(cpi_nsa_rt != na_fill_value)
i1  <- min(idx)
i2  <- max(idx)

if ((i1 + 12) <= i2) {
  for (i3 in (i1 + 12):i2) {
    g_cpi_nsa_metric_yoy[i3]      <- 100 * (cpi_nsa_rt[i3] / cpi_nsa_rt[i3 - 12] - 1)
    g_cpi_nsa_metric_yoy_dln[i3]  <- 100 * log(cpi_nsa_rt[i3] / cpi_nsa_rt[i3 - 12])
    g_cpi_core_nsa_metric_yoy[i3] <- 100 * (cpi_core_nsa_rt[i3] / cpi_core_nsa_rt[i3 - 12] - 1)
  }
}
###################

###################
# Exclusions
# Determine monthly exclusions
if (pce_core_2001_switch_m == 1) {  # excluding them
  cond2 <- date_m != 2001.09 & date_m != 2001.10
} else {
  cond2 <- rep(TRUE, length(date_m))
}

if (pce_2001_switch_m == 1) {
  cond4 <- date_m != 2001.09 & date_m != 2001.10
} else {
  cond4 <- rep(TRUE, length(date_m))
}

if (pce_core_2001_switch_m == 1 && pce_2001_switch_m == 1) {
  cond6 <- date_m != 2001.11
} else {
  cond6 <- rep(TRUE, length(date_m))
}

# Determine quarterly exclusions
if(exclude_2008q4_switch == 1){
  cond1 <- date_q != 2008.4
} else{
  cond1 <- rep(TRUE, length(date_q))
}

if(pce_core_2001_switch_q == 1){
  cond3 <- date_q != 2001.3 & date_q != 2001.4
} else{
  cond3 <- rep(TRUE, length(date_q))
}

if(pce_2001_switch_q == 1){
  cond5 <- date_q != 2001.3 & date_q != 2001.4
} else{
  cond5 <- rep(TRUE, length(date_q))
}
###################

###################
# Set metrics to assess performance
g_cpi_metrics_m_yoy       <- cbind(g_cpi_metric, g_cpi_nsa_metric_yoy)
g_cpi_core_metrics_m_yoy  <- cbind(g_cpi_core_metric, g_cpi_core_nsa_metric_yoy)
g_pcepm_metrics_m_yoy     <- cbind(g_pcepm_metric, g_pcepm_metric_yoy)
g_pcepm_core_metrics_m_yoy <- cbind(g_pcepm_core_metric, g_pcepm_core_metric_yoy)
###################

# g_cpi_metrics_m_yoy <- cbind(
#   metric = as.numeric(unlist(g_cpi_metric, use.names = FALSE)),
#   yoy    = as.numeric(unlist(g_cpi_nsa_metric_yoy, use.names = FALSE))
# )

###################
# For the monthly nowcasting exercise, there are 6 cases as outlined in paper:
# Case 1. Day before the month begins--have no data for the current month,but assume you have CPI and PCE for two months earlier.
# Case 2. Day #8 of month--have one week of data (oil and gasoline prices).
# Case 3. Day #15 of the month--assume that CPI for the previous month is  released no later than this day.
# Case 4. Day #22 of month--have three weeks of data (oil and gasoline prices) and previous month's CPI
# Case 5. Final day of the month--assume that PCE for the previous month is released no later than this day.
# Case 6. Middle of next month--receive CPI for the month being nowcasted (for PCE forecasting case).
no_cases_m <- 6

# Monthly statistical models
# Alternative cases to compare against the model
# 1. Random walk
no_alt_cases1 <- 1

# Other monthly nowcasting models
# 1. Small MIDAS model
# 2. Dynamic factor model (Modugno)
no_alt_cases2 <- 2

no_alt_cases <- no_alt_cases1 + no_alt_cases2
###################

###################
# Set 4-D arrays to store inflation nowcasts
# Dimension 1 is time
# Dimension 2 is cases
# Dimension 3 is the model; =1 is baseline, =2 is random walk, =3 is MIDAS, =4 is dynamic factor model
# Dimension 4 is the inflation measure; =1 for month-over-month and =2 for year-over-year

g_cpi_nowcasts <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_cpi_core_nowcasts <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_pcepm_nowcasts <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_pcepm_core_nowcasts <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_cpi_nowcasts_last <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_cpi_core_nowcasts_last <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_pcepm_nowcasts_last <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
g_pcepm_core_nowcasts_last <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))


# Directional forecast accuracy matrices
dfa_g_cpi_forecast_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_cpi_data_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_cpi_core_forecast_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_cpi_core_data_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_pcepm_forecast_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_pcepm_data_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_pcepm_core_forecast_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
dfa_g_pcepm_core_data_direction <- na_fill_value * array(1,dim = c(length(na_fill_value_m), no_cases_m, 1 + no_alt_cases, 2))
###################

###################
cat("Starting date-case loop\n")
source("fn_compute_g_monthly.r")
for (mcount in which(date_m == start_month) : which(date_m == end_month)) {
  yyyymm <- date_m[mcount]                 # date of month of interest in date_m
  yyyymm <- as.numeric(yyyymm)
  yy <- round(yyyymm)                      # year
  mm <- round(100 * yyyymm - 100 * round(yyyymm))  # month
  ff <- mcount  # position of month of interest
  for (case_count in 1:no_cases_m) {

    # Case 1: 
    # right before beginning of month, 
    # no gasoline or oil price data, 
    # missing 2 months of CPI data,
    # missing 2 months of PCE data
    if (case_count == 1) {
      date_cutoff <- yy * 10000 + (mm - 1) * 100 + 31
      ff_cpi <- ff - 2   
      ff_pcepm <- ff - 2 
    }
    
    # Case 2: 
    # day 8 of the month, 
    # some gasoline and oil price data, 
    # missing 2 months of CPI data,
    # missing 2 months of PCE data
    if (case_count == 2){
    date_cutoff <- yy * 10000 + (mm) * 100 + 08
    ff_cpi <- ff-2
    ff_pcepm <- ff-2
    }
    
    # Case 3: 
    # day 15 of the month, 
    # some gasoline and oil price data, 
    # assume get CPI for previous month on 15th (missing 1 month),
    # missing 2 months of PCE data
    if (case_count == 3){
    date_cutoff <- yy * 10000 + (mm) * 100 + 15
    ff_cpi <- ff-1
    ff_pcepm <- ff-2
    }
    
    # Case 4: 
    # day 22 of the month, 
    # some gasoline and oil price data, 
    # missing 1 month of CPI data,
    # missing 2 months of PCE data
    if (case_count == 4){
    date_cutoff <- yy * 10000 + (mm) * 100 + 22
    ff_cpi <- ff-1
    ff_pcepm <- ff-2
    }
    
    # Case 5: 
    # last day of the month, 
    # all gasoline and oil price data, 
    # missing 1 month of CPI data,
    # assume get PCE for previous month on last day (missing 1 month)
    if (case_count == 5){
    date_cutoff <- yy * 10000 + (mm+1) * 100 + 00
    ff_cpi <- ff-1
    ff_pcepm <- ff-1
    }
    
    # Case 6: 
    # middle of the following month, 
    # all gasoline and oil price data, 
    # assume get CPI for previous month on 15th (missing 0 months),
    # missing 1 month of PCE data
    if (case_count==6){
    date_cutoff <- yy * 10000 + (mm+1) * 100 + 15
    ff_cpi  <- ff
    ff_pcepm <- ff-1
    }
    
    # Set up available data needed for headline inflation nowcasting
    col_no_cpi <- min(which(cpi_rt[ff_cpi, -1] != na_fill_value)) #f1 is column index for row ff_cpi
    mcount_cpi <- 1 + col_no_cpi # 1 added as first column is observation_date
    
    if (pce_switch) {
      col_no_pce <- min(which(pce_rt[ff_pcepm, -1] != na_fill_value))
      mcount_pcepm <- 1 + col_no_pce # 1 added as first column is observation_date
      
      col_no_pce_core <- min(which(pce_core_rt[ff_pcepm, -1] != na_fill_value))
      mcount_pcepm_core  <- 1 + col_no_pce_core
    }
    
    wcount <- max(which(date_w <= date_cutoff))
    dcount <- max(which(date_d <= date_cutoff))
    
    p_oil_d <- rep(na_fill_value, length(date_d))
    p_oil_d[1:dcount] <- price_oil_daily_rt[1:dcount, 2]
    
    p_gasoline_w <- rep(na_fill_value, length(date_w))
    p_gasoline_w[1:wcount] <- price_gasoline_weekly_rt[1:wcount,2]
    
    # Extract inflation measures series as dataframes, as fn_compute_g_monthly expects dataframes
    cpi  <- data.frame(value = cpi_rt[1:nrow(cpi_rt), mcount_cpi])
    cpi_core <- data.frame(value = cpi_core_rt[1:nrow(cpi_core_rt), mcount_cpi])
    cpi_food <- data.frame(value = cpi_food_rt[1:nrow(cpi_food_rt), mcount_cpi])
    cpi_gasoline <- data.frame(value = cpi_gasoline_rt[1:nrow(cpi_gasoline_rt), mcount_cpi])
    
    # Compute monthly growths
    res_cpi_g_monthly <- fn_compute_g_monthly(cpi)
    g_cpi     <- res_cpi_g_monthly$g_x
    g_cpi_dln <- res_cpi_g_monthly$g_x_dln
    
    res_cpi_core_g_monthly <- fn_compute_g_monthly(cpi_core)
    g_cpi_core     <- res_cpi_core_g_monthly$g_x
    g_cpi_core_dln <- res_cpi_core_g_monthly$g_x_dln
    
    res_cpi_food_g_monthly <- fn_compute_g_monthly(cpi_food)
    g_cpi_food     <- res_cpi_food_g_monthly$g_x
    g_cpi_food_dln <- res_cpi_food_g_monthly$g_x_dln
    
    res_cpi_gasoline_g_monthly <- fn_compute_g_monthly(cpi_gasoline)
    g_cpi_gasoline     <- res_cpi_gasoline_g_monthly$g_x
    g_cpi_gasoline_dln <- res_cpi_gasoline_g_monthly$g_x_dln
    
    g_cpi_food_at_home <- g_cpi_food
    g_cpi_food_at_home_dln <- g_cpi_food_dln
    
    if (pce_switch) {
      # Slice column mcount_pcepm, rows 1:n, and wrap as 1-col data frames
      pcepm       <- data.frame(value = pce_rt[1:nrow(pce_rt), mcount_pcepm])
      res_pce_g_monthly         <- fn_compute_g_monthly(pcepm)
      g_pcepm     <- res_pce_g_monthly$g_x
      g_pcepm_dln <- res_pce_g_monthly$g_x_dln
      
      pcepm_core       <- data.frame(value = pce_core_rt[1:nrow(pce_core_rt), mcount_pcepm_core])
      res_pce_core_g_monthly              <- fn_compute_g_monthly(pcepm_core)
      g_pcepm_core     <- res_pce_core_g_monthly$g_x
      g_pcepm_core_dln <- res_pce_core_g_monthly$g_x_dln
      
      # No real-time PCE goods–food; reuse CPI–food results
      g_pcepm_goods_food     <- g_cpi_food
      g_pcepm_goods_food_dln <- g_cpi_food_dln
    }

    # NSA data for year-over-year exercises
    i1 <- cpi != na_fill_value
    cpi_nsa <- na_fill_value_m
    cpi_core_nsa <- na_fill_value_m
    cpi_nsa[i1] <- cpi_nsa_rt[i1] # Manually checked: cpi_nsa_rt and cpi have 944 rows. 
    cpi_core_nsa[i1] <- cpi_core_nsa_rt[i1] # Manually checked: cpi_core_nsa_rt is aligned to cpi (index i1 is derived from cpi)

    source("fn_nowcasting.r")
    # Make nowcasts
    date_m <- as.numeric(date_m)
    # date_d and date_w are numeric
    res_nowcast <- fn_nowcasting(
      date_m,date_d,date_w,p_gasoline_w,p_oil_d,g_cpi,g_cpi_core,g_cpi_food,g_cpi_gasoline,g_cpi_food_at_home,g_pcepm,g_pcepm_core,g_pcepm_goods_food,pce_switch)	
    f_g_cpi     <- res_nowcast$f_g_cpi
    f_g_cpi_core <- res_nowcast$f_g_cpi_core
    f_g_pcepm     <- res_nowcast$f_g_pcepm
    f_g_pcepm_core <- res_nowcast$f_g_pcepm_core
  
  
    # Baseline model position =1
    model_counter <- 1
  
    # Save the nowcasts
    f_cpi <- cpi
    f_cpi_core <- cpi_core
  
    idx <- which(cpi != na_fill_value)
    last_non_na_cpi_value_idx <- max(idx)
    # converting back to price levels now
    if (last_non_na_cpi_value_idx + 1 <= ff) {
      for (i1 in (last_non_na_cpi_value_idx + 1):ff) {
        f_cpi[[1]][i1]       <- f_cpi[[1]][i1 - 1]       * (1 + f_g_cpi[[1]][i1]       / 100)
        f_cpi_core[[1]][i1]  <- f_cpi_core[[1]][i1 - 1]  * (1 + f_g_cpi_core[[1]][i1]  / 100)
      }
    }
  
    # month-over-month
    g_cpi_nowcasts[mcount, case_count, model_counter, 1] <- f_g_cpi[ff]
  
    # year-over-year
    g_cpi_nowcasts[mcount, case_count, model_counter, 2] <- 
      100 * (f_cpi[[1]][ff] / f_cpi[[1]][ff - 12] - 1)
  
    # last month MoM
    g_cpi_nowcasts_last[mcount, case_count, model_counter, 1] <- f_g_cpi[ff - 1]
    # last month YoY
    g_cpi_nowcasts_last[mcount, case_count, model_counter, 2] <- 
      100 * (f_cpi[[1]][ff - 1] / f_cpi[[1]][ff - 1 - 12] - 1)
    # core CPI MoM
    g_cpi_core_nowcasts[mcount, case_count, model_counter, 1] <- f_g_cpi_core[ff]
    # core CPI YoY
    g_cpi_core_nowcasts[mcount, case_count, model_counter, 2] <- 
      100 * (f_cpi_core[[1]][ff] / f_cpi_core[[1]][ff - 12] - 1)
    # last month core CPI MoM
    g_cpi_core_nowcasts_last[mcount, case_count, model_counter, 1] <- f_g_cpi_core[ff - 1]
    # last month core CPI YoY
    g_cpi_core_nowcasts_last[mcount, case_count, model_counter, 2] <- 
      100 * (f_cpi_core[[1]][ff - 1] / f_cpi_core[[1]][ff - 1 - 12] - 1)
  
    if (pce_switch) {
      f_pcepm      <- pcepm
      f_pcepm_core <- pcepm_core
      
      # find last valid index
      idx_pce <- which(pcepm != na_fill_value)
      last_non_na_pce_value_idx <- max(idx_pce)
      # forward fill with growth rates
      if (last_non_na_pce_value_idx + 1 <= ff) {
        for (i1 in (last_non_na_pce_value_idx + 1):ff) {
          f_pcepm[[1]][i1]      <- f_pcepm[[1]][i1 - 1]      * (1 + f_g_pcepm[i1]      / 100)
        }
      }
      
      idx_pce_core <- which(pcepm_core != na_fill_value)
      last_non_na_pce_core_value_idx <- max(idx_pce_core)
      if (last_non_na_pce_core_value_idx + 1 <= ff) {
        for (i1 in (last_non_na_pce_core_value_idx + 1):ff) {
          f_pcepm_core[[1]][i1] <- f_pcepm_core[[1]][i1 - 1] * (1 + f_g_pcepm_core[i1] / 100)
        }
      }
      
      # month-over-month
      g_pcepm_nowcasts[mcount, case_count, model_counter, 1] <- f_g_pcepm[ff]
      # year-over-year
      g_pcepm_nowcasts[mcount, case_count, model_counter, 2] <- 
        100 * (f_pcepm[[1]][ff] / f_pcepm[[1]][ff - 12] - 1)
      
      g_pcepm_nowcasts_last[mcount, case_count, model_counter, 1] <- f_g_pcepm[ff - 1]
      g_pcepm_nowcasts_last[mcount, case_count, model_counter, 2] <- 
        100 * (f_pcepm[[1]][ff - 1] / f_pcepm[[1]][ff - 1 - 12] - 1)
      
      g_pcepm_core_nowcasts[mcount, case_count, model_counter, 1] <- f_g_pcepm_core[ff]
      g_pcepm_core_nowcasts[mcount, case_count, model_counter, 2] <- 
        100 * (f_pcepm_core[[1]][ff] / f_pcepm_core[[1]][ff - 12] - 1)
      
      g_pcepm_core_nowcasts_last[mcount, case_count, model_counter, 1] <- f_g_pcepm_core[ff - 1]
      g_pcepm_core_nowcasts_last[mcount, case_count, model_counter, 2] <- 
        100 * (f_pcepm_core[[1]][ff - 1] / f_pcepm_core[[1]][ff - 1 - 12] - 1)
    }
  
    # Random walk
    model_counter <- 2
  
    # Month-over-month: using most recent monthly reading
    # Find the last index where g_cpi != na_fill_value
    idx_cpi <- which(g_cpi != na_fill_value)
    last_non_na_g_cpi_value_idx <- max(idx_cpi)            # assumes at least one match; add a check if needed
    
    idx_cpi_core <- which(g_cpi_core != na_fill_value)
    last_non_na_g_cpi_core_value_idx <- max(idx_cpi_core) 
    
    f_g_cpi <- g_cpi
    f_g_cpi_core <- g_cpi_core
    
    f_g_cpi[(last_non_na_g_cpi_value_idx + 1):ff] <- g_cpi[last_non_na_g_cpi_value_idx]
    f_g_cpi_core[(last_non_na_g_cpi_core_value_idx + 1):ff] <- g_cpi_core[last_non_na_g_cpi_core_value_idx]
    
    g_cpi_nowcasts[mcount, case_count, model_counter, 1]       <- f_g_cpi[ff]
    g_cpi_nowcasts_last[mcount, case_count, model_counter, 1]  <- f_g_cpi[ff - 1]
    g_cpi_core_nowcasts[mcount, case_count, model_counter, 1]  <- f_g_cpi_core[ff]
    g_cpi_core_nowcasts_last[mcount, case_count, model_counter, 1] <- f_g_cpi_core[ff - 1]
  
    if (pce_switch) {
      idx_pce <- which(g_pcepm != na_fill_value)
      last_non_na_g_pce_value_idx <- max(idx_pce)
      
      idx_pce_core <- which(g_pcepm_core != na_fill_value)
      last_non_na_g_pce_core_value_idx <- max(idx_pce_core)
      
      f_g_pcepm <- g_pcepm
      f_g_pcepm_core <- g_pcepm_core
      
      f_g_pcepm[(last_non_na_g_pce_value_idx + 1):ff] <- g_pcepm[last_non_na_g_pce_value_idx]
      f_g_pcepm_core[(last_non_na_g_pce_core_value_idx + 1):ff] <- g_pcepm_core[last_non_na_g_pce_core_value_idx]
      
      g_pcepm_nowcasts[mcount, case_count, model_counter, 1]       <- f_g_pcepm[ff]
      g_pcepm_nowcasts_last[mcount, case_count, model_counter, 1]  <- f_g_pcepm[ff - 1]
      g_pcepm_core_nowcasts[mcount, case_count, model_counter, 1]  <- f_g_pcepm_core[ff]
      g_pcepm_core_nowcasts_last[mcount, case_count, model_counter, 1] <- f_g_pcepm_core[ff - 1]
    }
  
    # Year-over-year: use most recent year-over-year reading
    idx_cpi <- which(g_cpi != na_fill_value)
    last_non_na_g_cpi_value_idx <- max(idx_cpi)
    
    idx_cpi_core <- which(g_cpi_core != na_fill_value)
    last_non_na_g_cpi_core_value_idx <- max(idx_cpi_core)
    
    g_cpi_nowcasts[mcount, case_count, model_counter, 2] <-
      100 * (cpi[[1]][last_non_na_g_cpi_value_idx] / cpi[[1]][last_non_na_g_cpi_value_idx - 12] - 1)
    
    g_cpi_core_nowcasts[mcount, case_count, model_counter, 2] <-
      100 * (cpi_core[[1]][last_non_na_g_cpi_core_value_idx] / cpi_core[[1]][last_non_na_g_cpi_core_value_idx - 12] - 1)
  
    f_cpi      <- cpi
    f_cpi_core <- cpi_core
  
    if (last_non_na_g_cpi_value_idx + 1 <= ff) {
      for (i1 in (last_non_na_g_cpi_value_idx + 1):ff) {
        f_cpi[[1]][i1]      <- f_cpi[[1]][i1 - 12]      * (1 + g_cpi_nowcasts[mcount, case_count, model_counter, 2] / 100)
      }
    }
    if (last_non_na_g_cpi_core_value_idx + 1 <= ff) {
      for (i1 in (last_non_na_g_cpi_core_value_idx + 1):ff) {
        f_cpi_core[[1]][i1] <- f_cpi_core[[1]][i1 - 12] * (1 + g_cpi_core_nowcasts[mcount, case_count, model_counter, 2] / 100)
      }
    }
    g_cpi_nowcasts_last[mcount, case_count, model_counter, 2] <-
      100 * (f_cpi[[1]][ff - 1] / f_cpi[[1]][ff - 1 - 12] - 1)
    
    g_cpi_core_nowcasts_last[mcount, case_count, model_counter, 2] <-
      100 * (f_cpi_core[[1]][ff - 1] / f_cpi_core[[1]][ff - 1 - 12] - 1)
    
    if (pce_switch) {
      last_non_na_g_pce_value_idx <- max(which(g_pcepm != na_fill_value))
      g_pcepm_nowcasts[mcount, case_count, model_counter, 2] <-
        100 * (pcepm[[1]][last_non_na_g_pce_value_idx] / pcepm[[1]][last_non_na_g_pce_value_idx - 12] - 1)
      
      last_non_na_g_pce_core_value_idx <- max(which(g_pcepm_core != na_fill_value))
      g_pcepm_core_nowcasts[mcount, case_count, model_counter, 2] <-
        100 * (pcepm_core[[1]][last_non_na_g_pce_core_value_idx] / pcepm_core[[1]][last_non_na_g_pce_core_value_idx - 12] - 1)
    
    
      f_pcepm      <- pcepm
      f_pcepm_core <- pcepm_core
      
      if (last_non_na_g_pce_value_idx + 1 <= ff) {
        for (i1 in (last_non_na_g_pce_value_idx + 1):ff) {
          f_pcepm[[1]][i1] <-
            f_pcepm[[1]][i1 - 12] * (1 + g_pcepm_nowcasts[mcount, case_count, model_counter, 2] / 100)
        }
      }
      
      if (last_non_na_g_pce_core_value_idx + 1 <= ff) {
        for (i1 in (last_non_na_g_pce_core_value_idx + 1):ff) {
          f_pcepm_core[[1]][i1] <-
            f_pcepm_core[[1]][i1 - 12] * (1 + g_pcepm_core_nowcasts[mcount, case_count, model_counter, 2] / 100)
        }
      }
      
      g_pcepm_nowcasts_last[mcount, case_count, model_counter, 2] <-
        100 * (f_pcepm[[1]][ff - 1] / f_pcepm[[1]][ff - 1 - 12] - 1)
      
      g_pcepm_core_nowcasts_last[mcount, case_count, model_counter, 2] <-
        100 * (f_pcepm_core[[1]][ff - 1] / f_pcepm_core[[1]][ff - 1 - 12] - 1)
    }
    
    # # Directional forecast accuracy
    # for (model_counter in 1:(1 + no_alt_cases1)) {
    #   for (i1 in 1:2) {
    #     
    #     # CPI, nowcast
    #     if (g_cpi_nowcasts[mcount, case_count, model_counter, i1] -
    #         g_cpi_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #       dfa_g_cpi_forecast_direction[mcount, case_count, model_counter, i1] <- 1L
    #     } else {
    #       dfa_g_cpi_forecast_direction[mcount, case_count, model_counter, i1] <- 0L
    #     }
    #     
    #     # CPI, data
    #     if (g_cpi_metrics_m_yoy[ff, i1] -
    #         g_cpi_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #       dfa_g_cpi_data_direction[mcount, case_count, model_counter, i1] <- 1L
    #     } else {
    #       dfa_g_cpi_data_direction[mcount, case_count, model_counter, i1] <- 0L
    #     }
    #     
    #     # Core CPI, nowcast
    #     if (g_cpi_core_nowcasts[mcount, case_count, model_counter, i1] -
    #         g_cpi_core_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #       dfa_g_cpi_core_forecast_direction[mcount, case_count, model_counter, i1] <- 1L
    #     } else {
    #       dfa_g_cpi_core_forecast_direction[mcount, case_count, model_counter, i1] <- 0L
    #     }
    #     
    #     # Core CPI, data
    #     if (g_cpi_core_metrics_m_yoy[ff, i1] -
    #         g_cpi_core_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #       dfa_g_cpi_core_data_direction[mcount, case_count, model_counter, i1] <- 1L
    #     } else {
    #       dfa_g_cpi_core_data_direction[mcount, case_count, model_counter, i1] <- 0L
    #     }
    #     
    #     if (pce_switch) {
    #       # PCE, nowcast
    #       if (g_pcepm_nowcasts[mcount, case_count, model_counter, i1] -
    #           g_pcepm_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #         dfa_g_pcepm_forecast_direction[mcount, case_count, model_counter, i1] <- 1L
    #       } else {
    #         dfa_g_pcepm_forecast_direction[mcount, case_count, model_counter, i1] <- 0L
    #       }
    #       
    #       # PCE, data
    #       if (g_pcepm_metrics_m_yoy[ff, i1] -
    #           g_pcepm_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #         dfa_g_pcepm_data_direction[mcount, case_count, model_counter, i1] <- 1L
    #       } else {
    #         dfa_g_pcepm_data_direction[mcount, case_count, model_counter, i1] <- 0L
    #       }
    #       
    #       # Core PCE, nowcast
    #       if (g_pcepm_core_nowcasts[mcount, case_count, model_counter, i1] -
    #           g_pcepm_core_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #         dfa_g_pcepm_core_forecast_direction[mcount, case_count, model_counter, i1] <- 1L
    #       } else {
    #         dfa_g_pcepm_core_forecast_direction[mcount, case_count, model_counter, i1] <- 0L
    #       }
    #       
    #       # Core PCE, data
    #       if (g_pcepm_core_metrics_m_yoy[ff, i1] -
    #           g_pcepm_core_nowcasts_last[mcount, case_count, model_counter, i1] > 0) {
    #         dfa_g_pcepm_core_data_direction[mcount, case_count, model_counter, i1] <- 1L
    #       } else {
    #         dfa_g_pcepm_core_data_direction[mcount, case_count, model_counter, i1] <- 0L
    #       }
    #     }
    #   }
    # }
  }
}
###################

# Directional forecast accuracy
# pt_tests_m_cpi <- array(NA_real_, dim = c(3, no_cases_m, 1 + no_alt_cases, 2))
# pt_tests_m_cpi_core <- array(NA_real_, dim = c(3, no_cases_m, 1 + no_alt_cases, 2))
# pt_tests_m_pcepm <- array(NA_real_, dim = c(3, no_cases_m, 1 + no_alt_cases, 2))
# pt_tests_m_pcepm_core <- array(NA_real_, dim = c(3, no_cases_m, 1 + no_alt_cases, 2))
# 
# for (i3 in 1:2) {
#   for (i2 in 1:(1 + no_alt_cases1)) {
#     for (i1 in 1:no_cases_m) {
#       # CPI
#       f1 <- (dfa_g_cpi_forecast_direction[, i1, i2, i3] != na_fill_value) &
#         (dfa_g_cpi_data_direction[,     i1, i2, i3] != na_fill_value)
#       resnwPT_test_CPI <- nwPT_test(
#         dfa_g_cpi_forecast_direction[f1, i1, i2, i3],
#         dfa_g_cpi_data_direction[    f1, i1, i2, i3]
#       )
#       pt_tests_m_cpi[, i1, i2, i3] <- resnwPT_test_CPI
#       
#       # CPI core
#       f1 <- (dfa_g_cpi_core_forecast_direction[, i1, i2, i3] != na_fill_value) &
#         (dfa_g_cpi_core_data_direction[,     i1, i2, i3] != na_fill_value)
#       resnwPT_test_CoreCPI <- nwPT_test(
#         dfa_g_cpi_core_forecast_direction[f1, i1, i2, i3],
#         dfa_g_cpi_core_data_direction[    f1, i1, i2, i3]
#       )
#       pt_tests_m_cpi_core[, i1, i2, i3] <- resnwPT_test_CoreCPI
#       
#       # PCEPM
#       f1 <- (dfa_g_pcepm_forecast_direction[, i1, i2, i3] != na_fill_value) &
#         (dfa_g_pcepm_data_direction[,     i1, i2, i3] != na_fill_value)
#       resnwPT_test_PCE <- nwPT_test(
#         dfa_g_pcepm_forecast_direction[f1, i1, i2, i3],
#         dfa_g_pcepm_data_direction[    f1, i1, i2, i3]
#       )
#       pt_tests_m_pcepm[, i1, i2, i3] <- resnwPT_test_PCE
#       
#       # PCEPM core
#       f1 <- (dfa_g_pcepm_core_forecast_direction[, i1, i2, i3] != na_fill_value) &
#         (dfa_g_pcepm_core_data_direction[,     i1, i2, i3] != na_fill_value)
#       resnwPT_test_PCECore <- nwPT_test(
#         dfa_g_pcepm_core_forecast_direction[f1, i1, i2, i3],
#         dfa_g_pcepm_core_data_direction[    f1, i1, i2, i3]
#       )
#       pt_tests_m_pcepm_core[, i1, i2, i3] <- resnwPT_test_PCECore
#     }
#   }
# }

###################
cat("Starting computing forecast errors\n")
# Compute forecast errors
rmses_m_cpi        <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
rmses_m_cpi_core   <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
gwstat_sig_m_cpi_comp      <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
gwstat_sig_m_cpi_core_comp <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))

if (pce_switch) {
  rmses_m_pcepm        <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
  rmses_m_pcepm_core   <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
  gwstat_sig_m_pcepm_comp      <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
  gwstat_sig_m_pcepm_core_comp <- array(NA_real_, dim = c(1 + no_alt_cases, no_cases_m, 2))
}

source("CPA_test.r")
for (i3 in 1:2) {
  for (i2 in 1:(1 + no_alt_cases1)) {
    for (i1 in 1:no_cases_m) {
      # CPI
      f2 <- g_cpi_nowcasts[, i1, i2, i3]
      a1 <- g_cpi_metrics_m_yoy[, i3]
      f3 <- (f2 != na_fill_value) & (a1 != na_fill_value)
      r1 <- sqrt(mean((f2[f3] - a1[f3])^2))
      rmses_m_cpi[i2, i1, i3] <- r1
      
      # if (i2 > 1) {
      #   f1 <- g_cpi_nowcasts[, i1, 1, i3]
      #   f3 <- (f1 != na_fill_value) & (f2 != na_fill_value) & (a1 != na_fill_value)
      #   # errors
      #   e1 <- f1[f3] - a1[f3]
      #   e2 <- f2[f3] - a1[f3]
      #   # GW test
      #   gw <- CPA_test((e1^2 - e2^2), matrix(1, nrow = sum(f3), ncol = 1), 1)
      #   gwstat_sig_m_cpi_comp[i2, i1, i3] <- gw$pval
      # }
      
      # Core CPI
      f2 <- g_cpi_core_nowcasts[, i1, i2, i3]
      a1 <- g_cpi_core_metrics_m_yoy[, i3]
      f3 <- (f2 != na_fill_value) & (a1 != na_fill_value)
      r1 <- sqrt(mean((f2[f3] - a1[f3])^2))
      rmses_m_cpi_core[i2, i1, i3] <- r1
      
      # if (i2 > 1) {
      #   f1 <- g_cpi_core_nowcasts[, i1, 1, i3]
      #   f3 <- (f1 != na_fill_value) & (f2 != na_fill_value) & (a1 != na_fill_value)
      #   # errors
      #   e1 <- f1[f3] - a1[f3]
      #   e2 <- f2[f3] - a1[f3]
      #   # GW test
      #   gw <- CPA_test((e1^2 - e2^2), matrix(1, nrow = sum(f3), ncol = 1), 1)
      #   gwstat_sig_m_cpi_core_comp[i2, i1, i3] <- gw$pval
      # }
      
      if (pce_switch) {
        # PCE
        f2 <- g_pcepm_nowcasts[, i1, i2, i3]
        a1 <- g_pcepm_metrics_m_yoy[, i3]
        f3 <- (f2 != na_fill_value) & (a1 != na_fill_value) & cond4 & cond6
        r1 <- sqrt(mean((f2[f3] - a1[f3])^2))
        rmses_m_pcepm[i2, i1, i3] <- r1
        
        # if (i2 > 1) {
        #   f1 <- g_pcepm_nowcasts[, i1, 1, i3]
        #   f3 <- (f1 != na_fill_value) & (f2 != na_fill_value) & (a1 != na_fill_value) & cond4 & cond6
        #   # errors
        #   e1 <- f1[f3] - a1[f3]
        #   e2 <- f2[f3] - a1[f3]
        #   # GW test
        #   gw <- CPA_test((e1^2 - e2^2), matrix(1, nrow = sum(f3), ncol = 1), 1)
        #   gwstat_sig_m_pcepm_comp[i2, i1, i3] <- gw$pval
        # }
        
        # Core PCE
        f2 <- g_pcepm_core_nowcasts[, i1, i2, i3]
        a1 <- g_pcepm_core_metrics_m_yoy[, i3]
        f3 <- (f2 != na_fill_value) & (a1 != na_fill_value) & cond2 & cond6
        r1 <- sqrt(mean((f2[f3] - a1[f3])^2))
        rmses_m_pcepm_core[i2, i1, i3] <- r1
        
        # if (i2 > 1) {
        #   f1 <- g_pcepm_core_nowcasts[, i1, 1, i3]
        #   f3 <- (f1 != na_fill_value) & (f2 != na_fill_value) & (a1 != na_fill_value) & cond2 & cond6
        #   # errors
        #   e1 <- f1[f3] - a1[f3]
        #   e2 <- f2[f3] - a1[f3]
        #   # GW test
        #   gw <- CPA_test((e1^2 - e2^2), matrix(1, nrow = sum(f3), ncol = 1), 1)
        #   gwstat_sig_m_pcepm_core_comp[i2, i1, i3] <- gw$pval
        # }
      } # end if pce_switch
    }
  }
}
###################

###################

table_3 <- rbind(
  rmses_m_cpi[,,1],
  rmses_m_cpi_core[,,1],
  rmses_m_pcepm[,,1],
  rmses_m_pcepm_core[,,1]
)

table_3[1:8, 6] <- NA   # set column 6 rows 1:8 to NA
rownames(table_3) <- c(
  "CPI - Baseline", "CPI - Random walk", "CPI - MIDAS", "CPI - DFM",
  "Core CPI - Baseline", "Core CPI - Random walk", "Core CPI - MIDAS", "Core CPI - DFM",
  "PCE - Baseline", "PCE - Random walk", "PCE - MIDAS", "PCE - DFM",
  "Core PCE - Baseline", "Core PCE - Random walk", "Core PCE - MIDAS", "Core PCE - DFM"
)
colnames(table_3) <- paste0("Case ", 1:6)
###################