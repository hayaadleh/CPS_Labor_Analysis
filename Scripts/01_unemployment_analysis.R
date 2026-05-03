#-------------------------------------------------------------------------------
# Title:        NYC Unemployment Rate Time-Series 
# Author:       Haya Adleh
# Date:         April 2026
# Description:  Calculates weighted monthly unemployment rates for NYC residents
#               aged 16+ using IPUMS-CPS microdata.
# Workflow:     Requires bms_data.rds in /data and prepare_nyc_cps() in /R.
#-------------------------------------------------------------------------------

# Load Libraries
library(tidyverse)
library(srvyr)
library(scales)

# Bring the prepare_nyc_cps function into this script's memory
source("R/clean_data.R")

# Load the Data
if (!file.exists("data/bms_data.rds")) {
  stop("Data file not found! Run the download script first.")
}
bms_data <- readRDS("data/bms_data.rds")

# Clean the data using the function created in the clean_data file
bms_nyc <- prepare_nyc_cps(bms_nyc)

# Create survey design, account for person-level weights (WTFINL)
bms_svy <- bms_nyc %>%
  as_survey_design(weights = WTFINL)

# Analysis - NYC Unemployment Rate
monthly_unemp_rate <- bms_svy %>%
  filter(AGE >= 16) %>% 
  group_by(YEAR, MONTH) %>%
  summarise(
    labor_force = survey_total(in_lf, na.rm = TRUE),
    unemployed_total  = survey_total(unemployed, na.rm = TRUE)) %>%
  mutate(
    unemp_rate = unemployed_total / labor_force,
    date = as.Date(sprintf("%d-%02d-01", YEAR, MONTH)))

# Visualization
ggplot(monthly_unemp_rate, aes(x = date, y = unemp_rate)) +
  geom_line(color = "#2c3e50", size = 1) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "New York City's Unemployment Rate (2015-2025)",
    subtitle = "Weighted estimates for the 16+ civilian population",
    x = NULL, 
    y = "Unemployment Rate",
    caption = "Source: IPUMS-CPS Basic Monthly Files") +
  theme_minimal()

ggsave("outputs/nyc_unemployment_plot.png", width = 10, height = 6)