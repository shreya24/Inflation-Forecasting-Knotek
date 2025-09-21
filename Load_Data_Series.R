# all series below are real-time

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
})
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
})
# Note: print(CPI_Headline) makes the values in cells appear to have no values after decimal. But that's just R's way of displaying. View(CPI_Headline) shows values after decimal point.
###################

###################
# Monthly SA PCE core inflation
PCE_Core <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCEPILFE_2.xlsx", sheet = 'Vintages Starting 2000-08-01')
###################

###################
# Monthly SA CPE headline inflation
PCE_Headline <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCEPI_2.xlsx", sheet = 'Vintages Starting 2000-08-01')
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
})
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
})
###################

###################
# Haver Analytics has to be used to extend this back to January 1999
# Data from Haver Analytics is as below
CPI_gasoline_Haver <- read_xlsx("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/PCUTPMG.xlsx", skip = 2, sheet = 'PCUTPMG')
# Since Haver Analytics data had some difference from the other inflation series data downloaded from ALFRED, below code was written by an LLM
# Prompt given: I want first row to be read as a date and time to be ignored. I also want the dates in first row to be converted into this format, yyyymmdd. 
# Extract original column names
old_names <- names(CPI_gasoline_Haver)
# Convert those that look like dates
new_names <- old_names %>%
  # Try parsing with lubridate
  parse_date_time(orders = "b-d-Y H:M", locale = "C") %>% 
  # Format as yyyymmdd (removes time)
  format("%Y%m%d")
# Fix names: keep first column name as-is, rest converted
names(CPI_gasoline_Haver) <- c("observation_date", new_names[-1])

CPI_gasoline_Haver <- CPI_gasoline_Haver %>%
  bind_rows(tibble(observation_date = as.POSIXct("2025-08-01 00:00:00")))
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
###################

# Weekly Gasoline price
# First column is real-time dates, second column is prices
weekly_gasoline <- read.csv("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/Weekly_U.S._All_Grades_All_Formulations_Retail_Gasoline_Prices.csv", skip = 4)
weekly_gasoline <- weekly_gasoline %>% rename(date = 1, gasoline = 2) %>% mutate(date = anytime(date),gasoline = as.numeric(gasoline)) %>% arrange(date)
weekly_gasoline <- weekly_gasoline[nrow(weekly_gasoline):1,]
weekly_gasoline <- weekly_gasoline[weekly_gasoline$date > '01/1/1993',] #redundant as data starts in 1993 
weekly_gasoline <- zoo(weekly_gasoline$gasoline, order.by = weekly_gasoline$date) # ts was not working as holidays and few other days in a year were missed in dataset
weekly_gasoline_df <- tibble(
  date  = as.Date(index(weekly_gasoline)),
  gasoline = as.numeric(coredata(weekly_gasoline))# values come from coredata
)
weekly_gasoline_df <- weekly_gasoline_df %>%
  mutate(
    year = year(date)
  )
ggplot(weekly_gasoline_df, aes(x = date, y = gasoline)) +
  geom_line(color = "steelblue") +
  facet_wrap(~ year(date), scales = "free") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  labs(x = "Month", y = "Gasoline Price", title = "Weekly Gasoline Prices by Year") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), strip.text = element_text(size = 8))
# Only the x-axis ticks are per month. Data is plotted weekly

# Daily Oil price
daily_oil <- read.csv("/Users/shreya/Documents/UCDavis/Thesis_Prep/Research_Papers/Knotek_datasets/Europe_Brent_Spot_Price_FOB.csv", skip = 4)
daily_oil <- daily_oil %>% rename(date = 1, brent = 2) %>% mutate(date = anytime(date),brent = as.numeric(brent)) %>% arrange(date)
daily_oil <- daily_oil[nrow(daily_oil):1,]
daily_oil <- daily_oil[daily_oil$date > '01/1/1987',] #redundant as data starts in 1987 itself
daily_oil <- zoo(daily_oil$brent, order.by = daily_oil$date) # ts was not working as holidays and few other days in a year were missed in dataset
daily_oil_df <- tibble(
  date  = as.Date(index(daily_oil)), 
  brent = as.numeric(coredata(daily_oil))
)
daily_oil_df <- daily_oil_df %>%
  mutate(
    year = year(date)
  )
ggplot(daily_oil_df, aes(x = date, y = brent)) +
  geom_line(color = "steelblue") +
  facet_wrap(~ year(date), scales = "free") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  labs(x = "Month", y = "Oil Price", title = "Daily Oil Prices by Year") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), strip.text = element_text(size = 8))
# Only the x-axis ticks are per month. Data is plotted daily
