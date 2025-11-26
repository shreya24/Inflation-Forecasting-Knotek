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
# For all datasets below:
# The first column contains the observation dates for which the data values are measured. 
# The first row contains the vintage dates that specify dates in history and what data actually existed on past dates. 
# The interior cells contain data values for specific combinations of observation dates and vintage dates.

# Monthly SA CPI core inflation
# Paper: monthly core CPI coverage begins with November 1996
# Monthly Core CPI price index(SA) - https://alfred.stlouisfed.org/series?seid=CPILFESL
CPI_Core <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPILFESL_2.xlsx", sheet = 'Vintages Starting 1996-12-12')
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
# Research: Real-time monthly headline CPI coverage begins with June 1972
# Monthly Headline CPI price index(SA) - https://alfred.stlouisfed.org/series?seid=CPIAUCSL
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
# Research: ALFRED has the real-time food CPI starting with November 1996.
# real-time food CPI(SA) - https://alfred.stlouisfed.org/series?seid=CPIUFDSL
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
# Research: Combining data from ALFRED and Haver Analytics, we have real-time coverage of the gasoline CPI back to January 1999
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
new_names <- old_names[-1] %>%
  # Try parsing with lubridate
  parse_date_time(orders = "b-d-Y H:M", locale = "C") %>% 
  # Format as yyyymmdd (removes time)
  format("%Y%m%d")
# Fix names: keep first column name as-is, rest converted
names(CPI_gasoline_Haver) <- c("observation_date", new_names)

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
# Paper: real-time vintages for the monthly PCE price index and core PCE price index starting with the June 2000 readings
# Monthly Core PCE price index(SA) - https://alfred.stlouisfed.org/series?seid=PCEPILFE
PCE_Core <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCEPILFE_2.xlsx", sheet = 'Vintages Starting 2000-08-01')
colnames(PCE_Core)[-1] <- sapply(colnames(PCE_Core)[-1], function(x){
  parts <- strsplit(x, "_")[[1]]
  if (length(parts) > 1) {
    tail(parts, 1)   # keep only the last part
  } else {
    x                # keep unchanged if no underscore
  }
}) # changes real-time vintage column names from CPILFESL_19961212 to 19961212
# Exclude columns where the first row equals 20031223 or 20090804
PCE_Core <- PCE_Core %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
# remove columns named exactly "20031223" or "20090804"
bad <- c("20031223", "20090804")
PCE_Core <- PCE_Core[, !(names(PCE_Core) %in% bad), drop = FALSE]
for (day in 1:nrow(PCE_Core)) {
  value <- as.numeric(PCE_Core[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  PCE_Core[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1959.01
###################

###################
# Monthly SA CPE headline inflation
# Paper: real-time vintages for the monthly PCE price index and core PCE price index starting with the June 2000 readings
# Monthly Headline PCE price index(SA) - https://alfred.stlouisfed.org/series?seid=PCEPI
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
bad <- c("20031223", "20090804")
PCE_Headline <- PCE_Headline[, !(names(PCE_Headline) %in% bad), drop = FALSE]
for (day in 1:nrow(PCE_Headline)) {
  value <- as.numeric(PCE_Headline[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  PCE_Headline[day, 1] <- sprintf("%d.%02d", year, month)
} # bringing it to the format 1959.01
###################

###################
# Refer: https://fred.stlouisfed.org/series/CPIAUCNS
CPI_NSA <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/CPIAUCNS.xlsx", sheet = 'Monthly')
CPI_NSA <- CPI_NSA[CPI_NSA$observation_date >= '1946-12-01',]
CPI_NSA <- CPI_NSA %>%
  mutate(observation_date = format(as.Date(observation_date), "%Y%m%d")) # changes observation date format from 2000-07-01 00:00:00 to 20000701
for (day in 1:nrow(CPI_NSA)) {
  value <- as.numeric(CPI_NSA[day, 1])
  year  <- floor(value / 10000)
  month <- floor((value - (year * 10000)) / 100)
  CPI_NSA[day, 1] <- sprintf("%d.%02d", year, month)
}

# Refer: https://fred.stlouisfed.org/series/CPILFENS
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
# Loading Daily Oil price
# Paper: For oil prices, we use Brent crude spot prices from the Financial Times.
# The daily oil price data start in 1987
# Here, used: Brent crude oil prices from US Energy Information Association(FT not available)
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
##################

###################
# Weekly Gasoline price
# Paper: Every Monday, the Energy Information Administration (EIA) 
# publishes average retail gasoline prices for all grades based on a survey of 
# approximately 800 retail gasoline outlets, with the weekly series beginning in 1993.
weekly_gasoline <- read.csv("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/Weekly_U.S._All_Grades_All_Formulations_Retail_Gasoline_Prices.csv", skip = 4)
weekly_gasoline <- weekly_gasoline %>% rename(date = 1, gasoline = 2) %>% mutate(date = anytime(date),gasoline = as.numeric(gasoline)) %>% arrange(date)
weekly_gasoline <- weekly_gasoline[nrow(weekly_gasoline):1,] #the series in excel was time-reversed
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

cutoff <- (last_month + 0.01) * 10000 # last_month <- 2015.06
weekly_gasoline_index <- weekly_gasoline_dates < cutoff
weekly_gasoline_df <- weekly_gasoline_df[weekly_gasoline_index,]
###################
