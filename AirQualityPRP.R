library(dplyr)
library(tidyr)
library(car)
library(rsq)
library(tidyverse)
library(ggplot2)
library(corrplot)
library(stargazer)
library(officer)
library(flextable)
library(xml2)
library(sandwich)
library(ggpattern)
library(janitor)
library(dplyr)
library(margins)
library(effects)
library(pscl)



# Combine AQ1 and AQ2 (≈5M rows) fast and safely
library(data.table)

setDT(AQ1); setDT(AQ2)

# tag source
AQ1[, source := "AQ1"]
AQ2[, source := "AQ2"]

# align schemas (handles missing cols / different orders)
all_cols <- union(names(AQ1), names(AQ2))
for (nm in setdiff(all_cols, names(AQ1))) AQ1[, (nm) := NA]
for (nm in setdiff(all_cols, names(AQ2))) AQ2[, (nm) := NA]
setcolorder(AQ1, all_cols)
setcolorder(AQ2, all_cols)x

# bind
AQ_combined <- rbindlist(list(AQ1, AQ2), use.names = TRUE, fill = TRUE)

# quick sanity check
AQ_combined[, .N, by = source][]   
dim(AQ_combined) 

AQ_combined[, Parameter.Name := fifelse(
  Parameter.Cd == 42101, "Carbon Monoxide",
  fifelse(Parameter.Cd == 42401, "Sulfur Dioxide",
          fifelse(Parameter.Cd == 42602, "Nitrogen Dioxide",
                  fifelse(Parameter.Cd == 44201, "Ozone",
                          fifelse(Parameter.Cd == 81102, "PM2.5",
                                  fifelse(Parameter.Cd == 85101, "PM10", "Other"))))))
]

AQ_combined %>%
  count(Parameter.Name, sort = TRUE)

fwrite(AQ_combined, "AQ_cleaned.txt", sep = "\t")
getwd()

open(AQ_cleaned)

library(dplyr)
library(lubridate)
library(janitor)

# Helper to parse hours like "13", "13:00", or "1300"
parse_hour <- function(x){
  x <- as.character(x)
  x <- sub(":.*$", "", x)                # "13:00" → "13"
  x[nchar(x) == 4] <- substr(x[nchar(x) == 4], 1, 2)  # "1300" → "13"
  as.integer(x)
}



# --- Monthly averages (pooled across all sites) ---
city_monthly <- city %>%
  group_by(pollutant, month_start) %>%
  summarise(
    avg_value = mean(value, na.rm = TRUE),
    n_obs = n(),
    .groups = "drop"
  )

# --- Yearly averages (pooled across all sites) ---
city_yearly <- city %>%
  group_by(pollutant, year) %>%
  summarise(
    avg_value = mean(value, na.rm = TRUE),
    n_obs = n(),
    .groups = "drop"
  )

library(ggplot2)

AQ_cleaned %>% count(Parameter.Name)

AQ_cleaned <- AQ_cleaned %>% 
  filter(Parameter.Name != "")
AQ_cleaned %>% count(Parameter.Name)

AQ_cleaned <- AQ_cleaned %>%
  mutate(Parameter.Name = case_when(
    Parameter.Cd == "42101" ~ "Carbon Monoxide",
    Parameter.Cd == "42602"  ~ "Nitrogen Dioxide",
    Parameter.Cd == "81102"  ~ "PM10",
    Parameter.Cd == "44201" ~ "Ozone",
    Parameter.Cd == "88101"  ~ "PM2.5",
    Parameter.Cd == "42401"  ~ "Sulfur Dioxide",
    TRUE ~ Parameter.Name  # keeps the original name if no match
  ))

AQ_cleaned <- AQ_cleaned %>% 
  mutate(
    # make sure Date is character, then parse yyyymmdd
    Date = ymd(as.character(Date)),
    
    # Time is "HH:MM" in 24h; convert to period then to POSIX if you want full datetime
    Time = hm(Time),
    
    # full datetime (optional, but sometimes useful)
    datetime = as_datetime(Date + Time),
    
    year  = year(Date),
    month = month(Date)
  )

AQ_cleaned <- AQ_cleaned %>% mutate(
  Value = if_else(Value < 0, NA_real_, Value)
)

AQ_yrlyavg <- AQ_cleaned %>% 
  group_by(Parameter.Name, year) %>% 
  summarise(
    mean_value = mean(Value, na.rm = TRUE),
    .groups = "drop"
  )

AQ_yrlyavg %>% 
  filter(Parameter.Name=="Carbon Monoxide") %>% 
  ggplot(aes(x = year, y = mean_value)) +
  geom_line() +
  geom_point()+
  labs(
    x = "Year",
    y = "Average CO (ppm)",
    title = "Carbon Monoxide (CO) Pollution (Yearly Average)",
    subtitle = "NAAQS 1-hr limit for CO is 35 ppm (not shown; above axis range)"
  ) +
  theme_linedraw()

AQ_yrlyavg %>% 
  filter(Parameter.Name=="Nitrogen Dioxide") %>% 
  ggplot(aes(x = year, y = mean_value)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Average NO2 (ppb)",
    title = "Nitrogen Dioxide (NO2) Pollution (Yearly Average)",
    subtitle = "NAAQS yearly average limit for NO2 is 53 ppb (not shown; above axis range)"
  ) +
  theme_linedraw()

AQ_yrlyavg %>% 
  filter(Parameter.Name=="PM2.5") %>% 
  ggplot(aes(x = year, y = mean_value)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 9,  color = "red",  linetype = "dashed", linewidth = 1) +
  geom_hline(yintercept = 15, color = "#0072B2", linetype = "dashed", linewidth = 1) +
  
  annotate("text",
           x = min(AQ_yrlyavg$year, na.rm = TRUE),
           y = 8,
           label = "Primary Standard (9 µg/m³)",
           color = "red",
           hjust = 0,
           size = 5) +
  
  annotate("text",
           x = min(AQ_yrlyavg$year, na.rm = TRUE),
           y = 14,
           label = "Secondary Standard (15 µg/m³)",
           color = "#0072B2",
           hjust = 0,
           size = 5) +
  labs(
    x = "Year",
    y = "Average PM 2.5 (µg/m³)",
    title = "Particulate Matter (PM 2.5) Pollution (Yearly Average)"
  ) +
  theme_linedraw()

AQ_yrlyavg %>% 
  filter(Parameter.Name=="PM10") %>% 
  ggplot(aes(x = year, y = mean_value)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 150,  color = "red",  linetype = "dashed", linewidth = 1) +

  annotate("text",
           x = min(AQ_yrlyavg$year, na.rm = TRUE),
           y = 145,
           label = "Standard (150 µg/m³)",
           color = "red",
           hjust = 0,
           size = 5) +
  labs(
    x = "Year",
    y = "Average PM 10 (µg/m³)",
    title = "Particulate Matter (PM 10) Pollution (Yearly Average)"
  ) +
  theme_linedraw()

AQ_yrlyavg %>% 
  filter(Parameter.Name=="Ozone") %>% 
  ggplot(aes(x = year, y = mean_value)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Average O3 (ppb)",
    title = "Ozone (O3) Yearly Average (Based on All Hourly Measurements)",
    subtitle = "NAAQS 8-hr limit for Ozone (O3) is 0.070 ppm (70 ppb) (not shown; above axis range)")+
  theme_linedraw()

AQ_yrlyavg %>% 
  filter(Parameter.Name=="Sulfur Dioxide") %>% 
  ggplot(aes(x = year, y = mean_value)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Average SO2 (ppb)",
    title = "Sulfur Dioxide (SO2) Yearly Average (Based on All Hourly Measurements)",
    subtitle = "Primary NAAQS 1-hr limit = 75 ppb | Secondary annual mean limit = 10 ppb (reference only, not shown)")+
  theme_linedraw()


AQ_monthly %>%
  filter(Parameter.Name == "Ozone") %>%      # << choose pollutant here
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  ggplot(aes(x = month_year_date, y = mean_value)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 0.9) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%b %Y",
    expand = c(0.01, 0)
  ) +
  
  labs(
    title = "Ozone (O3) Monthly Averages (Based on All Hourly Measurements)",
    subtitle = "NAAQS 8-hr limit for Ozone (O3) is 0.070 ppm (70 ppb) (not shown; above axis range)",
    x = "Month-Year",
    y = "Average O3 (ppb)"
  ) +
  
  theme_light(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.15),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 40, hjust = 1, size = 10),
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    plot.margin = margin(10, 10, 10, 10)
  )

AQ_monthly %>%
  filter(Parameter.Name == "Carbon Monoxide") %>%      # << choose pollutant here
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  ggplot(aes(x = month_year_date, y = mean_value)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 0.9) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%b %Y",
    expand = c(0.01, 0)
  ) +
  
  labs(
    title = "Carbon Monoxide (CO)) Monthly Averages (Based on All Hourly Measurements)",
    subtitle = "NAAQS 1-hr limit for CO is 35 ppm (not shown; above axis range)",
    x = "Month-Year",
    y = "Average CO (ppm)"
  ) +
  
  theme_light(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.15),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 40, hjust = 1, size = 10),
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    plot.margin = margin(10, 10, 10, 10)
  )

AQ_monthly %>%
  filter(Parameter.Name == "Sulfur Dioxide") %>%      # << choose pollutant here
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  ggplot(aes(x = month_year_date, y = mean_value)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 0.9) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%b %Y",
    expand = c(0.01, 0)
  ) +
  
  labs(
    title = "Sulfur Dioxide (SO2) Monthly Averages (Based on All Hourly Measurements)",
    subtitle = "Primary NAAQS 1-hr limit = 75 ppb | Secondary annual mean limit = 10 ppb (reference only, not shown)",
    x = "Month-Year",
    y = "Average SO2 (ppb)"
  ) +
  
  theme_light(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.15),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 40, hjust = 1, size = 10),
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    plot.margin = margin(10, 10, 10, 10)
  )

pm25_start_date <- AQ_monthly %>%
  filter(Parameter.Name == "PM2.5") %>%
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  summarise(x_start = min(month_year_date, na.rm = TRUE)) %>%
  pull(x_start)


AQ_monthly %>%
  filter(Parameter.Name == "PM2.5") %>%
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  ggplot(aes(x = month_year_date, y = mean_value)) +
  geom_line(linewidth = 0.4) +
  geom_point(size   = 0.9) +
  
  # NAAQS reference lines
  geom_hline(yintercept = 9,  color = "red",     linetype = "dashed", linewidth = .5) +
  geom_hline(yintercept = 15, color = "#0072B2", linetype = "dashed", linewidth = .5) +
  
  # Text labels, using the real Date we just computed
  annotate(
    "text",
    x = pm25_start_date,
    y = 6,
    label = "Primary Standard (9 µg/m³)",
    color = "red",
    hjust = 0,
    size = 5
  ) +
  annotate(
    "text",
    x = pm25_start_date,
    y = 23,
    label = "Secondary Standard (15 µg/m³)",
    color = "#0072B2",
    hjust = 0,
    size = 5
  ) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%b %Y",
    expand      = c(0.01, 0)
  ) +
  
  labs(
    title    = "Particulate Matter (PM 2.5) Monthly Averages (Based on All Hourly Measurements)",
    x        = "Month-Year",
    y        = "Average PM 2.5 (µg/m³)"
  ) +
  
  theme_light(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.15),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 40, hjust = 1, size = 10),
    plot.title       = element_text(face = "bold", size = 14, hjust = 0),
    plot.margin      = margin(10, 10, 10, 10)
  )

AQ_monthly %>%
  filter(Parameter.Name == "PM10") %>%
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  ggplot(aes(x = month_year_date, y = mean_value)) +
  geom_line(linewidth = 0.4) +
  geom_point(size   = 0.9) +
  
  # NAAQS reference lines
  geom_hline(yintercept = 150,  color = "red",     linetype = "dashed", linewidth = .5) +
  
  # Text labels, using the real Date we just computed
  annotate(
    "text",
    x = pm25_start_date,
    y = 140,
    label = "Primary Standard (150 µg/m³)",
    color = "red",
    hjust = 0,
    size = 5
  ) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%b %Y",
    expand      = c(0.01, 0)
  ) +
  
  labs(
    title    = "Particulate Matter (PM 10) Monthly Averages (Based on All Hourly Measurements)",
    x        = "Month-Year",
    y        = "Average PM 10 (µg/m³)"
  ) +
  
  theme_light(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.15),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 40, hjust = 1, size = 10),
    plot.title       = element_text(face = "bold", size = 14, hjust = 0),
    plot.margin      = margin(10, 10, 10, 10)
  )

AQ_monthly %>%
  filter(Parameter.Name == "Nitrogen Dioxide") %>%      # << choose pollutant here
  mutate(month_year_date = ymd(paste(year, month_num, "01", sep = "-"))) %>%
  ggplot(aes(x = month_year_date, y = mean_value)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 0.9) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%b %Y",
    expand = c(0.01, 0)
  ) +
  
  labs(
    title = "Nitrogen Dioxide (NO2) Monthly Averages (Based on All Hourly Measurements)",
    subtitle = "NAAQS yearly average limit for NO2 is 53 ppb (not shown; above axis range)",
    x = "Month-Year",
    y = "Average NO2 (ppb)"
  ) +
  
  theme_light(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.15),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 40, hjust = 1, size = 10),
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    plot.margin = margin(10, 10, 10, 10)
  )


AQ_monthly <- AQ_cleaned %>%
  mutate(
    Date      = lubridate::ymd(as.character(Date)),
    year      = lubridate::year(Date),
    month_num = lubridate::month(Date),                 # numeric 1–12
    month     = factor(month.abb[month_num],            # "Jan", "Feb", ...
                       levels = month.abb,
                       ordered = TRUE)
  ) %>%
  group_by(Parameter.Name, year, month, month_num) %>%  # one row = pollutant × year × month
  summarise(
    mean_value = mean(Value, na.rm = TRUE),
    .groups    = "drop"
  )
