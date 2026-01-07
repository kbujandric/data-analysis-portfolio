library(Hmisc)
library(psych)
library(tidyverse)
library(dplyr)
library(readr)
library(lubridate)



# TO DO: Consider restructuring. E.g., in assessment/cleaning, summary() shows 
# skewness, then should I investigate it then and there or only later in Analysis?


# DATA LOADING: TRAFFIC---------------------------------------------------------
# Reading in the data and correcting column types
dataFiles_traffic <- lapply(Sys.glob("airport_traffic_20*.csv"), read.csv)
d <- bind_rows(dataFiles_traffic)
head(d)
colnames(d)
str(d)
problems(d)
nrow(d)
ncol(d)

# Most variables are self-explanatory, but it's important to highlight the 
# difference within the last 6 variables introduced by the IFR infix. 
# These IFR variables (as opposed to FLT_DEP_1, FLT_ARR_1, FLT_TOT_1) 
# correspond to the number of flights as reported by the airports themselves, 
# and not by the EUROCONTROL, the Network Manager and the source of the 
# data sets at hand. Any discrepancies between these 2 groups of variables 
# could arise due to a lack of reporting from the airport (resulting in NAs), 
# a difference in cutoff times (e.g., how are midnight flights handled) or 
# other methodological discrepancies.

# Going on, I will be working with the Network Manager number of flights,
# simply because there is more data there.
# One of the objectives will be to describe this IFR data more broadly and
# compare those values that do exist in the dataset to the corresponding 
# Network Manager values.

## Categorical variables to factors -----
d <- d %>% mutate_at(c('MONTH_MON', 'APT_ICAO', 'APT_NAME', 'STATE_NAME'
                       # , 'MONTH_NUM', 'YEAR'
                       
), as.factor)

## Format date  ----
d$FLT_DATE <- ymd(d$FLT_DATE)


# ASSESSMENT / CLEANING: TRAFFIC --------------------------------------------------------
summary(d) 
# Shows us that there are missing values only in the _IFR_ variables.
# In addition, the number of flights is highly positively skewed -- just a small
# number of rows seem to have far larger values than the rest.
# I will examine why this trend appears later.

## Duplicates ----
duplicates <- d %>% 
  group_by_all() %>% 
  filter(n() > 1) %>%
  ungroup()

nrow(duplicates) # only 1 duplicate

d <- distinct(d) # saving only non-duplicated values

## Missing values ----

missing_all <- d %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "VAR_NAME", values_to = "SUM_NA") %>%
  mutate(PCT_NA = SUM_NA / nrow(d) * 100)
missing_all

# As the summary(d) showed us above, only the IFR variables have missing values.
# _IFR variables have only "simultaneous" missing -- when one variable has NA 
# in a given row, all of them have it 

## Number of unique levels per factor -----
d %>% 
  select(where(is.factor)) %>% 
  map_int(nlevels) %>% 
  sort()
# More unique airport names than there are acronyms,
# Suggesting that maybe an airport changed names over the years?



### Airport Code to Airport Name mapping - 1:1? -----
# Names that map to multiple codes
name_to_code <- d %>%
  distinct(APT_ICAO, APT_NAME) %>% #unique combinations of vars
  count(APT_ICAO) %>% #how many rows per airport name
  filter(n > 1) #name appears more than once: 1 name corresponds to 
                #more than 1 code

# Codes that map to multiple names
code_to_name <- d %>%
  distinct(APT_NAME, APT_ICAO) %>%
  count(APT_NAME) %>%
  filter(n > 1)

name_to_code # 2 airport names map onto 2 codes each
code_to_name # All codes have only 1 name associated with them

# create frequency table showing combinations of code and name
mult <- table(d$APT_ICAO, d$APT_NAME) %>% 
  as.data.frame() %>% 
  rename(APT_ICAO = Var1, APT_NAME = Var2)

mult[(mult$APT_ICAO %in% name_to_code$APT_ICAO) & (mult$Freq > 0),]
# Tel Aviv and Istanbul airports changed names at some point
# https://en.wikipedia.org/wiki/Lists_of_airports#By_code shows that the current names are:
# LLBG = Ben Gurion International Airport
# LTFM = Istanbul Airport

d %>% mutate(APT_NAME = ifelse(APT_ICAO == "LLBG", "Ben Gurion International Airport", APT_NAME))
d %>% mutate(APT_NAME = ifelse(APT_ICAO == "LTFM", "Istanbul Airport", APT_NAME))

# Confirming that this worked
d$APT_NAME[d$APT_ICAO == 'LLBG']
d$APT_NAME[d$APT_ICAO == 'LTFM']

rm(mult)

# TRANSFORMATIONS: TRAFFIC --------------------------------------------------------------
## Day of week -----
Sys.setlocale("LC_TIME", "C")
d$WEEKDAY_N <- wday(d$FLT_DATE, week_start = 1) 
d$WEEKDAY_S <- wday(d$FLT_DATE, week_start = 1, label = TRUE) # str instead of num

head(d)

## Weekend vs. workday -----
d <- d %>% mutate(WEEKEND = ifelse(WEEKDAY_N > 5, TRUE, FALSE))
d[, c('WEEKDAY_N', 'WEEKDAY_S', 'WEEKEND', 'FLT_DATE')]




# DATA LOADING: DELAY ---------------------------------------------------------
# Reading in the data and correcting column types
dataFiles_delay <- lapply(Sys.glob("ert_dly_fir_*.csv"), read.csv)
d <- bind_rows(dataFiles_traffic)
head(d)
colnames(d)
str(d)
problems(d)
nrow(d)
ncol(d)


# ASSESSMENT / CLEANING: DELAY ----------------------------------------------
# TRANSFORMATIONS: DELAY ---------------------------------------------------------



# ANALYSIS ----------
## 0. General descriptives ----
# How many airports are there per country in 2025?
# TO DO: maybe there's a change within 2025??
d[d$YEAR == 2025,] %>% 
  group_by(STATE_NAME) %>%
  summarize(num_airports = n_distinct(APT_ICAO)) %>% 
  arrange(desc(num_airports))

# Change in number of airports over years
num_airports <- d %>% group_by(YEAR) %>% 
  summarise(total_airports = n_distinct(APT_ICAO))
range(num_airports$total_airports) 

# per country
d %>% 
  group_by(STATE_NAME, YEAR) %>%
  summarize(num_airports = n_distinct(APT_ICAO)) %>% 
  arrange(STATE_NAME, YEAR) 
# not exactly easy to parse, so pivoting
d %>% 
  group_by(STATE_NAME, YEAR) %>%
  summarize(num_airports = n_distinct(APT_ICAO)) %>%
  pivot_wider(names_from = YEAR, values_from = num_airports) %>%
  arrange(desc('2025')) %>% 
  print(n = nrow(.))  




# Data spans from 2016-01-01 to 30-09-2025 (for now)
# France, Spain, and Norway have the most airports
# The distribution of number of departures is highly positively skewed
hist(d$FLT_TOT_1)
mean(d$FLT_TOT_1)
var(d$FLT_TOT_1)
summary(d$FLT_TOT_1)
Hmisc::describe(d$FLT_TOT_1)
quantile(d$FLT_TOT_1, seq(0, 1, .01))


## 1. Busiest airports, country, airport per country -----------------------------
# Median total flights per airport
med_flt_tot <- d %>%
  group_by(APT_NAME) %>%
  summarise(median_flights = median(FLT_TOT_1, na.rm = TRUE)) %>% 
  arrange(desc(median_flights)) 

head(med_flt_tot)
tail(med_flt_tot)
quantile(med_flt_tot$median_flights)


## 2. Busiest countries and busiest airports within them ------
busy_country <- d %>%
  group_by(STATE_NAME) %>%
  summarise(mean = mean(FLT_TOT_1)) %>%
  arrange(desc(mean)) %>% 
  ungroup()


## 3. Traffic trends over years (2016-2025) ----
# Total number of flights per day (or week to smooth a bit) 

# Line chart, each point is total flights that week.

# Box plot with years as groups to show variability as well.


## 4. Monthly traffic trends (JAN-DEC) ----
# Which months are the busiest? Total number of flights per month

# Line chart or bar chart?

# MAYBE TO DO: weight totals by number of days in month?

# We have to take COVID-19 into account:
# if the big dip in Mar/Apr 2020 is something that impacted our monthly estimates,
# we should be able to see this in a greater SD, IQR and difference between 
# mean and median for specifically these months when we look at different years.
# Again, problems with such a highly skewed variable??

monthly <- d %>% group_by(MONTH_MON, MONTH_NUM) %>%
  summarise(Sum_FLT_TOT = sum(FLT_TOT_1),
            Mean_FLT_TOT = mean(FLT_TOT_1),
            Median_FLT_TOT = median(FLT_TOT_1),
            SD_FLT_TOT = sd(FLT_TOT_1),
            IQR_FLT_TOT = IQR(FLT_TOT_1),
            lowerSE = mean(FLT_TOT_1) - (sd(FLT_TOT_1) / sqrt(n())),
            upperSE = mean(FLT_TOT_1) + (sd(FLT_TOT_1) / sqrt(n())),
            Q_1 = quantile(median(FLT_TOT_1), .25),
            Q_3 = quantile(median(FLT_TOT_1), .75),
            n = n()
  ) %>%
  arrange(MONTH_NUM)

# Plot hist for each month separately
d %>%
  ggplot( aes(x=FLT_TOT_1, fill=MONTH_MON)) +
  geom_histogram( color="#e9ecef", alpha=0.6, position = 'identity') +
  labs(fill="") # doesn't really tell us anything 

# Tests of homoscedasticity?


# mon_mean_plt <- ggplot(month, aes(x = MONTH_NUM, y = Mean_FLT_TOT)) +
#   geom_line() +
#   geom_ribbon(aes(ymin = lower, ymax = upper), 
#               alpha = 0.2, fill="lightpink", color="lightpink")
# mon_mean_plt
# 
# mon_mdn_plt <- ggplot(month, aes(x = MONTH_NUM, y = Median_FLT_TOT)) +
#   geom_line() 
# mon_mdn_plt
# 
# mon_sum_plt <- ggplot(month, aes(x = MONTH_NUM, y = Sum_FLT_TOT)) +
#   geom_line() 
# mon_sum_plt


## 5. Weekly traffic trends ----
# Which days of the week see the most traffic?
# Is there a marked difference between workday and weekend?

# Box plots for each day, with color-coded workday and weekend?

# In order to have a fair comparison (bc there are only 2 days on weekend)
# we would have to get a total number of flights per day,
# grouped into workday/weekend.
# So my idea is to divide each no of flights that happen on a workday by 5
# and those that happen on weekend by 2.
# However, this would inevitably lead to having a decimal number of flights :D

# TO DO: Create dataframe with weighted FLT_TOT_1

## 6. YOY trends overall and per country ----
## For each year and country, find the total number of flights, sort by state
year_country <- d %>% 
  group_by(YEAR, STATE_NAME) %>% 
  summarise(TOTAL_STATE = sum(FLT_TOT_1)) %>%
  ungroup() %>%
  arrange(STATE_NAME)


# To get country-specific YOY trends, we take the dataset sorted by country and 
# then, within country, compare the current row with previous one to get pct change
yoy_country <- year_country %>%
  group_by(STATE_NAME) %>% 
  mutate(YOY_STATE = round((TOTAL_STATE / lag(TOTAL_STATE) -1) * 100, 2)) %>% 
  ungroup()

# Now, overall totals per year regardless of country
yoy_overall <- year_country %>%
  group_by(YEAR) %>%
  summarise(TOTAL_OVERALL = sum(TOTAL_STATE)) %>%
  mutate(YOY_OVERALL = round((TOTAL_OVERALL / lag(TOTAL_OVERALL) - 1) * 100, 2))

yoy <- merge(yoy_country, yoy_overall, by = "YEAR", all.x = TRUE)

# rm(yoy_country, yoy_overall)

## 7. Distribution of traffic per airports (large vs small) ----
# Show distribution with density plot

# Top X have more flights than lower Y combined


## 8. Length of delays and their causes over time ----
# Area plot - x = time, y = delay length in mins, color = cause




# REJECTED FOR NOW ----
## IFR vs Network Manager data availability time/region patterns -----
## IFR vs Network Manager reliability/consistency -------------------------------
# When both measures are reported, how much do they differ? I.e., is it valid
# to consider only one of them in similar analyses?

# don't yet have an idea of which measures to use. Simple correlation doesn't
# tell us whether it's a 1:1 mapping
# linear regression is okay because the equation itself should be as close to 0+1x 
# but more logical and simpler would be something like % of difference;
# for example:
# Airport 1: NM 100 -- IFR 99
# when we take NM as baseline, % difference is (99-100)/100 = -0.01

# we keep it a relative % difference: maybe it's a consistent over/underestimation
# or we can make it absolute % difference


## EU vs Non-EU countries -------------------------------------------------------
# Not relevant or interesting? But possible because last country joined in 2013



# TO DO:
# import list of dates for easter holidays (catholic vs orthodox)
# ORTHODOX: Serbia, Montenegro, North Macedonia, Georgia, Greece, Ukraine, Russia)



# Saving datasets to use in Tableau -----
write.csv2(yoy, file = 'yoy.csv', row.names = FALSE)
write.csv2(d, file = 'airport_traffic.csv', row.names = FALSE)