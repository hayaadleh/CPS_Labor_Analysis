#-------------------------------------------------------------------------------
# Description:  Pull CPS data through an API call. 
#-------------------------------------------------------------------------------

library(ipumsr)
library(tidyverse)
library(haven)

# Authenticate with the IPUMS API using a personal access key
set_ipums_api_key(Sys.getenv("IPUMS_API_KEY"), save = TRUE)

all_samples <- get_sample_info("cps")

# Identify all monthly CPS samples from 2015 to 2025
bms_samples <- all_samples %>%
  filter(str_detect(name, "cps201[5-9]|cps202[0-5]")) %>%
  filter(!(str_detect(name, "_03s$"))) %>%  # drop March ASEC sample
  pull(name)

bms_samples %>% sort()

# Define variables of interest
bms_vars <- c("YEAR", "MONTH", "SERIAL", "STATEFIP", "COUNTY", "WTFINL", "EARNWT",
              "AGE", "SEX", "HISPAN", "RACE", "EDUC", "EMPSTAT", "EARNWEEK", "DURUNEMP",
              "WHYUNEMP", "WNLOOK", "UNION", "IND", "OCC", "CLASSWKR")

# Define, submit, and download the data extract via IPUMS API
bms_extract_def <- define_extract_cps(
  description = "NYC BMS Data: 2015-2025",
  samples = bms_samples, 
  variables = bms_vars)

bms_submitted <- submit_extract(bms_extract_def)
bms_ready <- wait_for_extract(bms_submitted)
bms_files <- download_extract(bms_ready)
bms_data <- read_ipums_micro(bms_files)

# Since the bms_data file is really big, saving it would take lots of space
# So I will filter it for the NYC geography then save the smaller file

nyc_fips <- c(36005, 36047, 36061, 36081, 36085)

bms_nyc <- bms_data %>% 
  mutate(across(c(STATEFIP, COUNTY), 
                ~as.numeric(zap_labels(.x)))) %>% 
  filter(STATEFIP == 36, COUNTY %in% nyc_fips)
  
# Uncommit below to save file
# saveRDS(bms_nyc, "bms_nyc.rds")
