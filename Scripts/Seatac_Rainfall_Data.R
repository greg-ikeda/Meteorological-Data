# Handles meteorological data from 
# https://www.ncdc.noaa.gov/cdo-web/datasets/GHCND/stations/GHCND:USW00024233/detail

#### Setup #### 
rm(list = ls())
graphics.off()

# Load packages
library(tidyverse)
library(lubridate)
library(plotly) #Enables interactive plots
library(htmlwidgets)
library(here)
library(pracma)
library(svDialogs)

userdef_save_directory <- here("output")
met_dir <- here("data")

files <- list.files(userdef_save_directory)

# fpath <- choose.files(caption = "Select file")
fpath <- here("data", "SeaTac_Met_1-1-1948-9-30-2025.csv")

metdata_full <- read_csv(fpath)

# Prepare Data  --------------------------------------------------------------------

metdata <- metdata_full %>%
  mutate(DATE = ymd(DATE), # Turns the date from a character string to a true date format
         monthday_string = paste0(format(as.Date(DATE, format="%Y-%m-%d"), format = "%m-%d")), # Strips the month and day our of the date as a character string in format MM-DD.
         year = as.factor(year(DATE)), # The year, factorized
         month = as.numeric(month(DATE)), # the month, as a numerical value
         wateryear = ifelse(month >= 10, year(DATE) + 1, year(DATE)),# Creates the water year column. If the month is greater than or equal to 10 (Oct), the year is +1 (aka 10-05-2022 has water year 2023)
         fakedate_string = paste0(year(max(DATE)), "-", monthday_string), # Creates a string of the fake dates, assigning 2022 as the year for all data. 
         fakedate = ymd(fakedate_string)) %>% # Turns the fakedate string into a date format
  select(DATE, year, PRCP, SNOW, TAVG, TMAX, TMIN, monthday_string, fakedate, month, wateryear)

current_year <- max(year(metdata$DATE))

metdata_working <- metdata %>%
  group_by(year) %>%
  mutate(PRCP = ifelse(is.na(PRCP), 0, PRCP),
         cumu_rain = ifelse(monthday_string == "01-01", PRCP, cumsum(PRCP)))

cumulative_rainfall_average <- metdata_working %>%
  group_by(monthday_string) %>%
  summarize(mean_cumulative_rainfall = mean(cumu_rain)) %>%
  mutate(fakedate = ymd(paste0(current_year, "-", monthday_string)))


# Plotting cumulative rainfall for latest year in dataset ----------------------------------------------------------------

cumu <- ggplot(metdata_working) +
  geom_point(aes(x = fakedate,
                 y = cumu_rain,
                 color = as.factor(year)),
             alpha = 0.15) +
  geom_line(data = cumulative_rainfall_average,
             aes(x = fakedate,
                 y = mean_cumulative_rainfall),
             color = "white",
             alpha = 0.7,
             linewidth = 3.3) +
  geom_point(data = metdata_working %>%
               filter(year == current_year - 1),
             aes(x = fakedate,
                 y = cumu_rain),
             color = "red4",
             size = 1.7,
             alpha = 0.7) +
  geom_point(data = metdata_working %>%
               filter(year == current_year),
             aes(x = fakedate,
                 y = cumu_rain),
             color = "black",
             size = 2.2) +
  xlab("Date") +
  ylab("Cumualtive Rainfall (in)") +
  theme(legend.position = "none") +
  labs(title = paste("Cumulative Rainfall (black = current year, red = previous year)")) +
  scale_color_viridis_d()

# ggplotly(`cumu`)

cumu

ggsave(here("output", "2025_cumulative_rainfall.png"),
       cumu,
       width = 16,
       height = 10)

saveWidget(ggplotly(`cumu`),
           here(paste0(current_year, "_cumulative_precip.html")))
print(paste0("Saved as ",  here(paste0(current_year, "_cumulative_precip.html"))))
