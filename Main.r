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

###################
# Monthly SA CPI core inflation
CPI_Core <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPILFESL_2.xlsx", sheet = 'Vintages Starting 1996-12-12')
# The first column contains the observation dates for which the data values are measured. 
# The first row contains the vintage dates that specify dates in history and what data actually existed on past dates. 
# The interior cells contain data values for specific combinations of observation dates and vintage dates.
colnames(CPI_Core)[-1] <- sapply(colnames(CPI_Core)[-1], function(x){
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x                # keep unchanged if no underscore
  }
}) # changes real-time vintage column names from CPILFESL_19961212 to 19961212
CPI_Core <- CPI_Core %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
for (day in 1:nrow(CPI_Core)) {
  value <- as.numeric(CPI_Core[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  CPI_Core[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1957.01
###################

###################
# Monthly SA CPI headline inflation
CPI_Headline <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPIAUCSL_2.xlsx", sheet = 'Vintages Starting 1972-07-21')
colnames(CPI_Headline)[-1] <- sapply(colnames(CPI_Headline)[-1], function(x) {
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x                # keep unchanged if no underscore
  }
}) # changes real-time vintage column names from CPIAUCSL_19961212 to 19961212

CPI_Headline <- CPI_Headline %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
# Note: print(CPI_Headline) makes the values in cells appear to have no values after decimal. But that's just R's way of displaying. View(CPI_Headline) shows values after decimal point.
for (day in 1:nrow(CPI_Headline)) {
  value <- as.numeric(CPI_Headline[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  CPI_Headline[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1947.01
###################

###################
# food CPI(SA)
Food_CPI <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPIUFDSL_2.xlsx", sheet = 'Vintages Starting 1996-12-12')
colnames(Food_CPI)[-1] <- sapply(colnames(Food_CPI)[-1], function(x) {
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x                # keep unchanged if no underscore
  }
}) # changes real-time vintage column names from CPIUFDSL_19961212 to 19961212

Food_CPI <- Food_CPI %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701

for (day in 1:nrow(Food_CPI)) {
  value <- as.numeric(Food_CPI[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  Food_CPI[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1947.01
###################

###################
# Gasoline CPI(SA)
CPI_gasoline <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CUSR0000SETB01_2.xlsx", sheet = 'Vintages Starting 2011-04-15')
colnames(CPI_gasoline)[-1] <- sapply(colnames(CPI_gasoline)[-1], function(x) {
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x
  }
}) # changes real-time vintage column names from CUSR0000SETB01_20110415 to 20110415

CPI_gasoline <- CPI_gasoline %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 1967-01-01 00:00:00 to 19670101
###################

###################
# Haver Analytics has to be used to extend this back to January 1999
# Data from Haver Analytics is as below
CPI_gasoline_Haver <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCUTPMG.xlsx", skip = 2, sheet = 'PCUTPMG')
# Since Haver Analytics data had some difference from the other inflation series data downloaded from ALFRED, below code was written by an LLM
# Prompt given: I want first row to be read as a date and time to be ignored. I also want the dates in first row to be converted into this format, yyyymmdd. 
# Extract original column names
old_names <- names(CPI_gasoline_Haver)
# converted real-time vintage column names from Jul-14-1998 08:33 to 19980714
new_names <- old_names %>%
  # Try parsing with lubridate
  parse_date_time(orders = "b-d-Y H:M", locale = "C") %>% 
  # Format as yyyymmdd (removes time)
  format("%Y%m%d")
# Fix names: keep first column name as-is, rest converted
names(CPI_gasoline_Haver) <- c("observation_date", new_names[-1])

CPI_gasoline_Haver <- CPI_gasoline_Haver %>%
  bind_rows(tibble(observation_date = as.POSIXct("2025-08-01 00:00:00")))
# added a new row as Haver Analytics dataset was only till 7/1/2025. And CPI gasoline data from ALFRED was till 2025-08-01
CPI_gasoline_Haver <- CPI_gasoline_Haver %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 1967-01-01 00:00:00 to 19670101
###################

###################
# col 2 to 143 from CPI_gasoline_Haver is needed to extend gasoline CPI back in time
cols_to_insert <- CPI_gasoline_Haver %>%
  select(2:143)

CPI_gasoline_combined <- CPI_gasoline %>%
  bind_cols(cols_to_insert, .) %>%
  select(
    observation_date,
    everything())
  # Reorder so it’s observation_date plus all cols

for (day in 1:nrow(CPI_gasoline_combined)) {
  value <- as.numeric(CPI_gasoline_combined[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  CPI_gasoline_combined[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1947.01
###################

###################
# Monthly SA PCE core inflation
PCE_Core <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCEPILFE_2.xlsx", sheet = 'Vintages Starting 2000-08-01')
colnames(PCE_Core)[-1] <- sapply(colnames(PCE_Core)[-1], function(x){
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x                # keep unchanged if no underscore
  }
}) # changes real-time vintage column names from CPILFESL_19961212 to 19961212
PCE_Core <- PCE_Core %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
for (day in 1:nrow(PCE_Core)) {
  value <- as.numeric(PCE_Core[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  PCE_Core[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1959.01
###################

###################
# Monthly SA CPE headline inflation
PCE_Headline <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCEPI_2.xlsx", sheet = 'Vintages Starting 2000-08-01')
colnames(PCE_Headline)[-1] <- sapply(colnames(PCE_Headline)[-1], function(x){
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x                # keep unchanged if no underscore
  }
}) # changes real-time vintage column names from CPILFESL_19961212 to 19961212
PCE_Headline <- PCE_Headline %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
for (day in 1:nrow(PCE_Headline)) {
  value <- as.numeric(PCE_Headline[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  PCE_Headline[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1959.01
###################

###################
CPI_NSA <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPIAUCNS.xlsx", sheet = 'Monthly')
CPI_NSA <- CPI_NSA %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
for (day in 1:nrow(CPI_NSA)) {
  value <- as.numeric(CPI_NSA[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  CPI_NSA[day, 1] <- sprintf("%d.%02d", year, month)
}
CPI_Core_NSA <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPILFENS.xlsx", sheet = 'Monthly')
CPI_Core_NSA <- CPI_Core_NSA %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
for (day in 1:nrow(CPI_Core_NSA)) {
  value <- as.numeric(CPI_Core_NSA[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  CPI_Core_NSA[day, 1] <- sprintf("%d.%02d", year, month)
}
###################

###################
last_quarter=2015.2 # final quarter for which have data
last_month=2015.06 # final month for which have data
last_quarter_with_revisions=2014.4 # final quarter that has been subject to revisions--note, this will likely be determined by CPI,
# which is revised at the beginning of the year--choose the earlier of the series
last_month_with_revisions=2014.12 # final month that has been subject to revisions, again based on CPI
first_quarter_for_revisions=2000.2 # first quarter in which have both CPI and PCE real-time data
first_month_for_revisions=2000.06 # first month in which have both CPI and PCE real-time data
exclude_2008q4_switch=1 # toggle is on, exclude 2008Q4 from quarterly exercise
pce_core_2001_switch_m=1 # 9/11 toggle is on for monthly data, exclude 9/2001 and 10/2001
pce_core_2001_switch_q=1 # 9/11 toggle is on for quarterly data, exclude 2001.3 and 2001.4
pce_2001_switch_m=1 # 9/11 toggle is on for monthly data, exclude 9/2001 and 10/2001
pce_2001_switch_q=1 # 9/11 toggle is on for quarterly data, exclude 2001.3 and 2001.4
h=2 # number of months into the future to go to look back and compute inflation
# h=0 means use first release
pce_switch=1 # PCE toggle is on, compute PCE nowcasts
start_month=2000.09 # real-time PCE starts 8/2000
end_month=2015.06 # month to end the analysis
start_month_yoy_modugno=2001.01 # per Modugno; month to end the analysis
end_month_yoy_modugno=2011.12 # per Modugno 
start_quarter=2000.4 # real-time PCE starts 8/2000
end_quarter=2015.2 # quarter to end the analysis
final_data_switch=0 # Toggle for pseudo real-time analysis is off, use actual real-time data

# Quarters to use for Blue Chip comparison (CPI only)
start_quarter_bcei=1999.2 # real-time CPI starts 2/1999
end_quarter_bcei=2015.2 # quarter to end the analysis

# Quarters to use for Survey of Professional Forecasters
start_quarter_spf=1999.2 # SPF core CPI, PCE, and core PCE start 2007.1
end_quarter_spf=2015.2 # quarter to end the analysis

# Quarters to use for Greenbook
start_quarter_gb=1999.2 # PCE and core PCE start 2000.1
end_quarter_gb=2009.4 # quarter to end the analysis

junk_nos=1e10 # number instead of NaNs
J_=12 # number of monthly observations for moving averages (=12 in spirit of Atkeson/Ohanian)
tau=24 # length of window to estimate model, months
tau_L=60 # length of window to estimate the oil-gasoline error correction model, months
sa_years=3 # number of years to use for computing seasonal factors 
extra_months=1 # number of months over which gasoline prices return to the last observed oil price
###################

###################
# Loading Daily Oil price
# Brent crude oil prices from US Energy Information Association
daily_oil <- read.csv("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/Europe_Brent_Spot_Price_FOB.csv", skip = 4)
daily_oil <- daily_oil %>%
  rename(date = 1, brent = 2) %>%
  mutate(date = anytime(date),brent = as.numeric(brent)) %>% 
  arrange(date)
daily_oil <- daily_oil[nrow(daily_oil):1,]
daily_oil <- daily_oil[daily_oil$date > '01/1/1987',] #redundant as data starts in 1987 itself
daily_oil <- zoo(daily_oil$brent, order.by = daily_oil$date) # ts was not working as holidays and few other days in a year were missed in dataset
# Converting to a time-series object and then back to dataframe
# Converting to a zoo object explicitly associates each observation with its date index.
# makes it easier to handle irregular time series, perform time-based operations, or merge with other time series
daily_oil_df <- data.frame(
  date  = as.Date(index(daily_oil)), 
  brent = as.numeric(coredata(daily_oil))
)
daily_oil_df <- daily_oil_df %>%
  mutate(date = format(as.Date(date), "%Y%m%d"))

daily_oil_dates <- daily_oil_df[1:nrow(daily_oil_df), 1]
daily_oil_dates <- as.integer(daily_oil_dates)

cutoff <- (last_month + 0.01) * 10000
daily_oil_index <- daily_oil_dates < cutoff
daily_oil_df <- daily_oil_df[daily_oil_index,]
###################

###################
# Weekly Gasoline price
weekly_gasoline <- read.csv("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/Weekly_U.S._All_Grades_All_Formulations_Retail_Gasoline_Prices.csv", skip = 4)
weekly_gasoline <- weekly_gasoline %>% rename(date = 1, gasoline = 2) %>% mutate(date = anytime(date),gasoline = as.numeric(gasoline)) %>% arrange(date)
weekly_gasoline <- weekly_gasoline[nrow(weekly_gasoline):1,]
weekly_gasoline <- weekly_gasoline[weekly_gasoline$date > '01/1/1993',] #redundant as data starts in 1993 
weekly_gasoline <- zoo(weekly_gasoline$gasoline, order.by = weekly_gasoline$date) # ts was not working as holidays and few other days in a year were missed in dataset
weekly_gasoline_df <- data.frame(
  date  = as.Date(index(weekly_gasoline)),
  gasoline = as.numeric(coredata(weekly_gasoline))# values come from coredata
)
weekly_gasoline_df <- weekly_gasoline_df %>%
  mutate(date = format(as.Date(date), "%Y%m%d"))

# Processing start and end date for weekly gasoline prices
weekly_gasoline_dates <- weekly_gasoline_df[1:nrow(weekly_gasoline_df), 1]
weekly_gasoline_dates <- as.integer(weekly_gasoline_dates)

cutoff <- (last_month + 0.01) * 10000
weekly_gasoline_index <- weekly_gasoline_dates < cutoff
weekly_gasoline_df <- weekly_gasoline_df[weekly_gasoline_index,]
###################

###################
delete_no_new_data_only_sf <- function(z_in) {
  # The function loads the raw inflation series data and deletes columns that only revise old seasonal factors.
  # Example, for observation_date: 12/1/2004
  # But CPILFESL_20050218 did not have any new data added, only revision basis seasonal factor and other factors.
  # CPIAUCSL_20050223 extended real-time column by one row from the last, i.e. added new data.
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

###################
# remove pure seasonals; next release comes out shortly afterward
cpi_rt=delete_no_new_data_only_sf(CPI_Headline)
cpi_core_rt=delete_no_new_data_only_sf(CPI_Core)
cpi_food_rt=delete_no_new_data_only_sf(Food_CPI)
cpi_gasoline_rt=delete_no_new_data_only_sf(CPI_gasoline_combined)
pce_rt=delete_no_new_data_only_sf(PCE_Headline)
pce_core_rt=delete_no_new_data_only_sf(PCE_Core)
price_oil_daily_rt=daily_oil_df
price_gasoline_weekly_rt=weekly_gasoline_df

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
###################

###################
date_m <- cpi_rt[2:nrow(cpi_rt), 1]

date_q <- outer(1947:round(last_quarter), c(0.1, 0.2, 0.3, 0.4), FUN = "+")
date_q <- as.vector(t(date_q))
date_q <- date_q[date_q <= last_quarter]

date_w <- weekly_gasoline_dates[weekly_gasoline_index]
date_d <- daily_oil_dates[daily_oil_index]
###################

###################
junk_nos_m <- rep(junk_nos, length(date_m))
junk_nos_q <- rep(junk_nos, length(date_q))

price_oil_daily_rt[is.na(price_oil_daily_rt)] <- junk_nos
price_gasoline_weekly_rt[is.na(price_gasoline_weekly_rt)] <- junk_nos
cpi_rt[is.na(cpi_rt)] <- junk_nos
cpi_core_rt[is.na(cpi_core_rt)] <- junk_nos
cpi_food_rt[is.na(cpi_food_rt)] <- junk_nos
cpi_gasoline_rt[is.na(cpi_gasoline_rt)] <- junk_nos
pce_rt[is.na(pce_rt)] <- junk_nos
pce_core_rt[is.na(pce_core_rt)] <- junk_nos

