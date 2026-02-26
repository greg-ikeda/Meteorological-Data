#### SETUP ####
library(tidyverse)
library(janitor)
library(lubridate)
library(here)

# Date formats should be "YYYY-MM-DD"
start_date <- "2025-01-01"
end_date <- "2025-12-31"
years <- as.numeric(substr(start_date, 1, 4)):as.numeric(substr(end_date, 1, 4))

# OPTIONAL - specify y-axis limits for cross-figure comparability
# format is ylims <- c(lower, upper)
# set ylims <- NA if you don't want to specify limits
ylims <- c(-4, 10)
ylims <- NA

# Figure parameters
fig_width <- 16  # in
fig_height <- 4  # in

#### Load data and calculate daily avg ####

pw_data_file <- "C:\\Users\\gikeda\\R\\Mooring_QC\\data\\PointWilliams\\PW_QC_2025-01-01__2025-12-31.csv"
pw_data <- read_csv(pw_data_file) 

pw_wind <- pw_data %>%
  select(Date, DateTime, Wind_Direction_deg, Qual_Wind_Direction, Wind_Speed_m_sec, Qual_Wind_Speed) 

pw_data_averaged <- pw_data %>% 
  mutate(WSPD = ifelse(Wind_Speed_m_sec %in% c(99, 999), NA, Wind_Speed_m_sec), 
         WDIR = ifelse(Wind_Direction_deg %in% c(99, 999), NA, Wind_Direction_deg), 
         x = WSPD*cos((-WDIR+270)*pi/180), 
         y = WSPD*sin((-WDIR+270)*pi/180)) %>% 
  group_by(Date) %>% 
  summarize(xavg = mean(x, na.rm = TRUE), 
            yavg = mean(y, na.rm = TRUE))

#### Arrow plot - 1 week x-axis breaks ####
data_to_plot <- pw_data_averaged %>% 
  filter(between(Date, as.Date(start_date), as.Date(end_date)))
n <- nrow(data_to_plot)

df.sliced <- data_to_plot %>%
  mutate(rown = row_number(), 
         datelabel = paste(month.abb[month(Date)], day(Date))) %>% 
  slice(round(seq(1, n(), by = 7)))

plot_title = paste("Point Williams Wind - ", 
                   ifelse(length(years) > 1, 
                          paste0(years[1], "-", tail(years, 1)), 
                          years))

p <- ggplot(data_to_plot, 
            aes(x = 1:n, 
                y = 0,
                xend = 1:n + xavg,
                yend = yavg)) +
  theme_bw() +
  geom_segment(arrow = arrow(angle = 20, length = unit(.03, "npc"), type = "closed")) +
  labs(x = "", y = "Wind Velocity (m/s)", title = plot_title) + 
  scale_x_continuous(breaks = df.sliced$rown, 
                     labels = df.sliced$datelabel) + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.4))
if (!anyNA(ylims)) {
  p <- p + lims(y = ylims)
}

ggsave(here("output", paste0("PW_Wing_", start_date, "_", end_date, ".png")), 
       p, 
       dpi = 600, 
       height = fig_height, 
       width = fig_width)

