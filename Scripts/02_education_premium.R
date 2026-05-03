#-------------------------------------------------------------------------------
# Title:        Earnings and Unemployment by Education (NYC)
# Author:       Haya Adleh
# Date:         April 2026
# Description:  Replication of the BLS "Earnings and Unemployment" framework
#               specifically for NYC residents aged 25+.
#-------------------------------------------------------------------------------

# 1. Load Libraries
library(tidyverse)
library(srvyr)
library(Hmisc)  
library(gridExtra)
library(grid)
library(scales)

# Source logic and doad data
source("R/clean_data.R")

if (!file.exists("data/bms_data.rds")) {
  stop("Data not found. Please run the download script.")
}

bms_nyc <- readRDS("data/bms_nyc.rds") %>% prepare_nyc_cps()

# Here, I replicating the Bureau of Labor Statistics (BLS) "Earnings and 
# Unemployment" framework using weighted NYC-specific microdata.
# Reference: https://www.bls.gov/emp/chart-unemployment-earnings-education.htm

# My analysis is restricted to NYC residents, age 25+, using IPUMS-CPS 
# person-level weights (WTFINL).

# First, calculate median usual weekly earnings by education level
earnings <- bms_nyc %>%
  filter(AGE >= 25, employed == TRUE, weekly_earnings > 0) %>%
  group_by(educ_detail) %>%
  summarise(
    median_earnings = wtd.quantile(weekly_earnings, weights = WTFINL, probs = 0.5),
    .groups = "drop") %>%
  filter(!is.na(educ_detail))

# Calculate unemployment rate for each educational tier
unemp <- bms_nyc %>%
  filter(AGE >= 25, in_lf == TRUE, !is.na(educ_detail)) %>%
  as_survey_design(weights = WTFINL) %>%
  group_by(educ_detail) %>%
  summarise(
    lf = survey_total(in_lf, na.rm = TRUE),
    unemp_count = survey_total(unemployed, na.rm = TRUE)) %>%
  mutate(unemp_rate = unemp_count / lf)

# Benchmarking - calculate all worker's reference lines for context
ref_earnings <- bms_nyc %>%
  filter(AGE >= 25, employed == TRUE, weekly_earnings > 0) %>%
  summarise(med = wtd.quantile(weekly_earnings, weights = WTFINL, probs = 0.5)) %>%
  pull(med)

ref_unemp <- bms_nyc %>%
  filter(AGE >= 25, in_lf == TRUE) %>%
  as_survey_design(weights = WTFINL) %>%
  summarise(lf = survey_total(in_lf), unemp_count = survey_total(unemployed)) %>%
  mutate(rate = unemp_count / lf) %>%
  pull(rate)

# Merge datasets for combined visualization
plot_data <- left_join(earnings, unemp, by = "educ_detail")


# Earnings Panel - vertical bar chart showing income premium of higher education
p_earnings <- ggplot(plot_data, aes(x = median_earnings, y = educ_detail)) +
  geom_col(fill = "#4472C4", width = 0.6) +
  geom_text(aes(label = comma(round(median_earnings))), hjust = -0.15, size = 3.5, fontface = "bold") +
  geom_vline(xintercept = ref_earnings, linetype = "dashed", color = "gray40") +
  scale_x_continuous(limits = c(0, max(plot_data$median_earnings) * 1.3), expand = c(0, 0)) +
  labs(caption = "Median usual weekly earnings ($)", x = NULL, y = NULL) +
  theme_minimal() +
  theme(panel.grid = element_blank(), axis.text.x = element_blank(),
        plot.caption = element_text(face = "bold", hjust = 0.5, size = 10))

# Unemployment Panel - vertical bar chart showing inverse relationship between education and unemployment
p_unemp <- ggplot(plot_data, aes(x = unemp_rate, y = educ_detail)) +
  geom_col(fill = "#70AD47", width = 0.6) +
  geom_text(aes(label = percent(unemp_rate, accuracy = 0.1)), hjust = -0.15, size = 3.5, fontface = "bold") +
  geom_vline(xintercept = ref_unemp, linetype = "dashed", color = "gray40") +
  scale_x_continuous(limits = c(0, max(plot_data$unemp_rate) * 1.4), expand = c(0, 0)) +
  labs(caption = "Unemployment rate (%)", x = NULL, y = NULL) +
  theme_minimal() +
  theme(panel.grid = element_blank(), axis.text.x = element_blank(), axis.text.y = element_blank(),
        plot.caption = element_text(face = "bold", hjust = 0.5, size = 10))

# Combine panels into a graphic
final_plot <- grid.arrange(
  p_earnings, p_unemp, ncol = 2,
  top = textGrob("NYC Earnings & Unemployment by Education", gp = gpar(fontface = "bold", fontsize = 14)),
  bottom = textGrob("Source: IPUMS-CPS (2015-2025). Restricted to NYC residents age 25+.", 
                    gp = gpar(fontsize = 8, col = "gray40"), hjust = 0, x = 0.05))

ggsave("outputs/education_premium_nyc.png", final_plot, width = 10, height = 6, bg = "white")