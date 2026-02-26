# Pulls daily discharge data from USGS via the dataRetrieval package
# Rivers in "site_names" and "site_nums" match the gauge numbers used in the BAR

rm(list=ls())
library(tidyverse)
library(lubridate)
library(plotly) #Enables interactive plots
library(htmlwidgets)
library(dataRetrieval)
library(here)
library(zoo)
library(ggbraid)

userdef_save_directory <- here("output", "discharge")

# Import Data with USGS Data R Package ---------------------------------------------------------------

site_names <- c("Skagit",
                "Stillaguamish",
                "Snohomish",
                "Cedar",
                "Green",
                "Puyallup")
site_nums <- c("12200500",
               "12167000",
               "12150800",
               "12119000",
               "12113000",
               "12101500")
parameters <- c("72137", # 72137 = discharge, cubic ft/second, tidally averaged (for Duwamish Station)
                "00060") # 00060 = discharge, cubic ft/second
start_date <- "1994-01-01"
end_date <- Sys.Date()

# Setting up Discharge Dataset --------------------------------------------

discharge_data_raw <- readNWISdv(siteNumbers = site_nums,
                                 parameterCd = parameters,
                                 startDate = start_date,
                                 endDate = end_date) 

discharge_data <- discharge_data_raw %>%
  mutate(monthday_string = paste0(format(as.Date(Date, format="%Y-%m-%d"), format = "%m-%d")), 
         year = as.factor(year(Date)),
         month = as.numeric(month(Date)),
         fakedate = ymd(paste0(1492, monthday_string))) %>%
  mutate(river = case_when(site_no == site_nums[1] ~ site_names[1],
                           site_no == site_nums[2] ~ site_names[2],
                           site_no == site_nums[3] ~ site_names[3],
                           site_no == site_nums[4] ~ site_names[4],
                           site_no == site_nums[5] ~ site_names[5],
                           site_no == site_nums[6] ~ site_names[6],
                           site_no == site_nums[7] ~ site_names[7],
                           site_no == site_nums[8] ~ site_names[8])) %>%
  mutate(`total_discharge` = X_00060_00003) %>%
  select(Date, river, total_discharge, year, month, monthday_string, fakedate)


discharge_data_wide <- discharge_data %>%
  pivot_wider(names_from = river, values_from = total_discharge) %>%
  mutate(cumulative_discharge = Puyallup + Green + Cedar + Snohomish + Stillaguamish + Skagit)

baseline_discharge <- discharge_data_wide %>%
  group_by(monthday_string) %>%
  summarize(baseline_discharge = mean(cumulative_discharge, na.rm = TRUE),
            Puyallup_baseline = mean(Puyallup, na.rm = TRUE),
            Green_baseline = mean(Green, na.rm = TRUE),
            Cedar_baseline = mean(Cedar, na.rm = TRUE),
            Snohomish_baseline = mean(Snohomish, na.rm = TRUE),
            Stillaguamish_baseline = mean(Stillaguamish, na.rm = TRUE),
            Skagit_baseline = mean(Skagit, na.rm = TRUE)) %>%
  mutate(Date = ymd(paste0("1492", monthday_string)),
         rolling_baseline_discharge = rollapply(baseline_discharge, width = 7, fill = NA, partial = T, na.rm = TRUE, FUN = mean))

discharge_data_joined <- full_join(discharge_data_wide, baseline_discharge,
                                   by = "monthday_string") 

discharge_data_full <- discharge_data_joined %>%
  mutate(Puyallup_anomaly = Puyallup - Puyallup_baseline, 
         Green_anomaly = Green - Green_baseline, 
         Cedar_anomaly = Cedar - Cedar_baseline, 
         Snohomish_anomaly = Snohomish - Snohomish_baseline, 
         Stillaguamish_anomaly = Stillaguamish - Stillaguamish_baseline, 
         Skagit_anomaly = Skagit - Skagit_baseline,
         total_anomaly = cumulative_discharge - baseline_discharge,
         rolling_total_anomaly = rollapply(total_anomaly, width = 7, fill = NA, partial = T, na.rm = TRUE, FUN = mean),
         Date = Date.x)

# 2023 - 2025 anomaly ------------------------------------------------------------

min_year = 2025
max_year = year(Sys.Date())

discharge_anomaly <- ggplot(discharge_data_full %>%
                              mutate(sign = case_when(rolling_total_anomaly > 0 ~ "positive",
                                                      rolling_total_anomaly == 0 ~ "neutral",
                                                      rolling_total_anomaly < 0 ~ "negative")) %>%
                              filter(year(Date) >= min_year,
                                     year(Date) <= max_year)) + 
  geom_braid(aes(x = Date,
                 ymin = 0,
                 ymax = rolling_total_anomaly,
                 fill = sign)) + 
  scale_fill_manual(values = c("red", "blue"),
                    breaks = c("positive", "negative")) +
  scale_fill_manual(values = c("red", "blue"),
                    breaks = c("positive", "negative")) +
  theme_bw() +
  scale_x_date(date_breaks = '2 months', date_labels = "%b-%Y") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1.1, hjust = 1)) +
  labs(title = "7-day rolling Cumulative Discharge Anomaly (Baseline 1994 - 2025)") +
  theme(legend.position = "none") +
  xlab("2023 - 2025") +
  ylab("Discharge (cubic ft/second)") +
  labs(caption = "Puyallup, Green, Cedar, Snohomish, Stillaguamish, Skagit")

ggsave(here("output", "2025_Discharge_anomaly.png"),
       discharge_anomaly,
       width = 16,
       height = 10)

# 2025 data ---------------------------------------------------------------

discharge_2025 <- discharge_data %>%
  filter(year(Date) == 2025)

# All data prior to 2023
discharge_past <- discharge_data %>%
  filter(Date < ymd("2025-01-01"))

# Plotting Data 2025 -----------------------------------------------------------

rivers_2025 <- ggplot(discharge_2025)+
  geom_line(aes(x = as.POSIXct(Date),
                y = total_discharge,
                color = river),
            size = 1.4)+
  ylab("Discharge (ft3/sec)") +
  scale_color_viridis_d() +
  scale_x_datetime(date_labels = "%b",
                   date_breaks = '1 month')

ggplotly(rivers_2025)

ggsave(path = userdef_save_directory, 
       "2025_RiverDischarge.png", 
       dpi = 300, height = 8.5, width = 16)

saveWidget(ggplotly(rivers_2025),
           paste0(userdef_save_directory, "/",
                  "2025_RiverDischarge.html"))


# Plotting Previous Years Data averages --------------------------------------------

# Calculates an average of each day's discharge for each river across the period of data downloaded
pastdata_avg <- tibble()
for(station in unique(discharge_data$river)){
  tempdata <- discharge_data %>%
    filter(river == station) %>%
    group_by(monthday_string) %>%
    summarize(mean = mean(total_discharge),
              river = station)
  pastdata_avg <- rbind(pastdata_avg, tempdata)
}

pastdata_avg <- pastdata_avg %>%
  mutate(fakedate = ymd(paste0("2025-", monthday_string)))

past_river_avg <- ggplot(pastdata_avg)+
  geom_point(aes(x = fakedate,
                 y = mean,
                 color = river))+
  geom_line(data = discharge_2025, 
            aes(x = Date,
                y = total_discharge,
                color = river),
            linewidth = 1.5)
ggplotly(past_river_avg)

discharge2025_withpastaverages <- left_join(discharge_2025, pastdata_avg, by = c("Date" = "fakedate", "river" = "river")) %>%
  mutate(delta = total_discharge - mean)

past_river_delta <- ggplot(discharge2025_withpastaverages)+
  geom_line(aes(x = Date,
                y = delta,
                color = river))+
  ylab("2025 Discharge - 30-year Mean (ft3/s)") +
  scale_color_viridis_d()

ggsave(path = userdef_save_directory, 
       "2025_RiverDischarge_Delta.png", 
       dpi = 300, height = 8.5, width = 16)

# Facet plots
facet_discharge2025_withpastaverages <- discharge2025_withpastaverages %>%
  mutate(deltasign = ifelse(delta < 0, "neg", "pos"))

(facet_past_river_delta <- ggplot(facet_discharge2025_withpastaverages)+
    geom_point(aes(x = Date,
                   y = delta,
                   color = deltasign)) +
    ylab("2025 Discharge - 30-year Mean (ft3/s)") +
    facet_wrap(~ river))
ggsave(path = userdef_save_directory, 
       "facet_2025_RiverDischarge_Delta.png", 
       dpi = 300, height = 8.5, width = 16)

ggplotly(past_river_delta)

saveWidget(ggplotly(past_river_delta),
           paste0(userdef_save_directory, "/",
                  "2025_RiverDischarge_Delta.html"))

