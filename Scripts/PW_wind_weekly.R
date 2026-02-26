#### SETUP ####
library(tidyverse)
library(janitor)
library(lubridate)
library(here)
library(patchwork)
library(magick)

# OPTIONAL - specify y-axis limits for cross-figure comparability
# format is ylims <- c(lower, upper)
# set ylims <- NA if you don't want to specify limits
ylims <- c(-4, 10)
# ylims <- NA

# Figure parameters
fig_width <- 25  # in
fig_height <- 6  # in

#### Load data and calculate daily avg ####

pw_data_file <- "C:\\Users\\gikeda\\R\\Mooring_QC\\data\\PointWilliams\\PW_QC_2025-01-01__2025-12-31.csv"
pw_data <- read_csv(pw_data_file) 

pw_wind <- pw_data %>%
  select(Date, DateTime, Wind_Direction_deg, Qual_Wind_Direction, Wind_Speed_m_sec, Qual_Wind_Speed) 

pw_data_averaged <- pw_wind %>% 
  mutate(WSPD = ifelse(Wind_Speed_m_sec %in% c(99, 999), NA, Wind_Speed_m_sec), 
         WDIR = ifelse(Wind_Direction_deg %in% c(99, 999), NA, Wind_Direction_deg), 
         hour = hour(DateTime),
         Date = Date,
         date_hour = as.factor(paste(Date, hour)),
         x = WSPD*cos((-WDIR+270)*pi/180), 
         y = WSPD*sin((-WDIR+270)*pi/180)) %>%
  group_by(DateTime) %>% 
  summarize(xavg = mean(x, na.rm = TRUE), 
            yavg = mean(y, na.rm = TRUE)) %>%
  mutate(Date = as.Date((DateTime)),
         week = isoweek(Date),
         month = month(Date),
         week = case_when(week == 1 & month == 12 ~ 52,
                          TRUE ~ week), 
         year = year(Date))

years <- unique(pw_data_averaged$year)

#### Arrow plot - 1 week x-axis breaks ####

for(sampleyear in years){
  yeardata <- pw_data_averaged %>%
    filter(year == sampleyear)
  
  months <- unique(pw_data_averaged$month)
  save_folder <- here("output", "PW_wind", sampleyear)
  weeks <- unique(yeardata$week)
  
  for(sampleweek in weeks){
    data_to_plot <- yeardata %>%
      filter(week == sampleweek)
  
    date_begin <- format(min(data_to_plot$Date, na.rm =  TRUE), format = "%b %d")
    date_end <- format(max(data_to_plot$Date, na.rm =  TRUE),  format = "%b %d")
    
    n <- nrow(data_to_plot)
    
    df.sliced <- data_to_plot %>%
      mutate(rown = row_number(), 
             datelabel = paste(month.abb[month(Date)], day(Date))) %>%
      slice(round(seq(1, n(), by = 49*2)))
    
    plot_title = paste0("Point Williams Wind, ", "Week ", sampleweek, " - ", date_begin, "-", date_end)
    
    p <- ggplot(data_to_plot, 
                aes(x = 1:n, 
                    y = 0,
                    xend = 1:n + xavg,
                    yend = yavg)) +
      theme_bw() +
      geom_segment(arrow = arrow(angle = 20, length = unit(.01, "npc"), type = "closed")) +
      labs(x = "", y = "Wind Velocity (m/s)", title = plot_title) + 
      scale_x_continuous(breaks = df.sliced$rown, 
                         labels = df.sliced$datelabel) +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.4))
    
    if (!anyNA(ylims)) {
      p <-p + lims(y = ylims)
    }
    
    ggsave(paste0(save_folder, "//", "PW_Wind_week_", sampleweek, " - ", date_begin, "-", date_end, ".png"), 
           p, 
           dpi = 600, 
           height = fig_height, 
           width = fig_width,
           limitsize = FALSE)
  }
}

# Stack monthly files -----------------------------------------------------

for(abb_month in month.abb){
  files <- list.files(save_folder)
  month_files <- str_subset(files, abb_month)
  
  stack_save <- paste0(save_folder, "/", "monthly/")
  monthnum <- match(abb_month, month.abb)
  
  for(file in month_files)
  images <- image_read(paste0(save_folder, "//", month_files))
  image_stack <- image_append(images, stack = TRUE)
  
  filename <- paste0(sampleyear, "_", monthnum, "_", abb_month, ".png")
  image_write(image_stack, path = paste0(stack_save,"/", filename), format = "png")
  
  # Clear the cache
  rm(images)
  rm(image_stack)
  temp_dir <- tempdir()
  temp_files <- list.files(temp_dir)
  file.remove(paste(temp_dir, temp_files, sep = "\\"))
}

shell.exec(stack_save)
