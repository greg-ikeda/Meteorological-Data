# Data obtained from https://www-k12.atmos.washington.edu/k12/grayskies/nw_weather.html

rm(list = ls())
library(tidyverse)
library(lubridate)
library(readxl)
library(here)
library(plotly)
library(zoo)

uw_rain_raw <- read_csv("~/February 2024/Met Data/LFEM_data-.csv", 
                                      skip = 1)

uw_rain <- uw_rain_raw %>%
  mutate(Date = ymd(Date),
         datetime_PST= with_tz(ymd_hms(paste(Date, Time)), tzone = "America/Los_Angeles"),
         rainfall_in = SumRain - lag(SumRain),
         cumu_rainfall = cumsum(ifelse(is.na(rainfall_in), 0, rainfall_in)),
         year = year(Date),
         month = month(Date),
         weeknum = week(Date),
         day = day(Date)) %>%
  filter(Date < mdy("1-1-2024")) %>%
  select(Date, datetime_PST, SumRain, rainfall_in, cumu_rainfall, year, month, weeknum, day)

# Creating df with daily rainfall data ---------------------------------------------

uw_rain_daily <- uw_rain %>%
  group_by(Date) %>%
  summarize(daily_rainfall = sum(rainfall_in, na.rm = T),
            daily_sum_uwcalc = max(SumRain)) %>%
  mutate(cumulative_rainfall = cumsum(ifelse(is.na(daily_rainfall), 0, daily_rainfall)), 
         year = year(Date),
         month = month(Date),
         weeknum = week(Date),
         day = day(Date)) %>%
  select(-daily_sum_uwcalc)

write_csv(uw_rain_daily,
          "daily_rainfall.csv")


# Monthly -------------------------------------------------------------------------

uw_rain_monthly <- uw_rain %>%
  group_by(month) %>%
  summarize(monthly_rainfall = sum(rainfall_in, na.rm = T))
            
            ,
  mutate(cumulative_rainfall = cumsum(ifelse(is.na(daily_rainfall), 0, daily_rainfall)), 
         year = year(Date),
         month = month(Date),
         weeknum = week(Date),
         day = day(Date)) %>%
  select(-daily_sum_uwcalc)


# Creating df with weekly rainfall data  ----------------------------------------------------------------

uw_rain_weekly <- uw_rain %>%
  group_by(weeknum) %>%
  summarize(weekly_rainfall = sum(daily_rainfall, na.rm = T)) %>%
  mutate(cumulative_rainfall = cumsum(ifelse(is.na(weekly_rainfall), 0, weekly_rainfall)))



# plotting ----------------------------------------------------------------

# Hourly
hourly_plot <- ggplot(uw_rain)+
  geom_line(aes(x = Date,
                y = SumRain))

