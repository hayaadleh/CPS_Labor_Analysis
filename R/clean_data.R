#-------------------------------------------------------------------------------
# Description:  A modular function to filter and recode raw IPUMS-CPS data 
#               specifically for the New York City labor market.
# Inputs:       Raw dataframe from read_ipums_micro()
# Outputs:      Cleaned dataframe with NYC-specific binary and factor variables.
#-------------------------------------------------------------------------------

prepare_nyc_cps <- function(data) {
  clean_data <- as_tibble(data) %>%
    mutate(across(any_of(c("AGE", "EDUC", "EMPSTAT", "EARNWEEK", "OCC", "SEX", 
                           "HISPAN", "RACE", "UNION", "DURUNEMP", "WHYUNEMP")), 
                  ~as.numeric(haven::zap_labels(.x)))) %>%
    filter(!is.na(WTFINL), WTFINL > 0) %>%
    mutate(
      # Basic Demographics
      female    = SEX == 2,
      hispanic  = HISPAN >= 100 & HISPAN <= 612,
      white     = HISPAN < 100 & RACE == 100,
      black     = HISPAN < 100 & RACE == 200,
      asian     = HISPAN < 100 & RACE == 651,
      
      # Education Tiers (Ordered Factor)
      educ_detail = factor(case_when(
        EDUC < 73 ~ "Less than HS",
        EDUC == 73 ~ "HS Diploma",
        EDUC %in% 81:92 ~ "Some College/Assoc",
        EDUC == 111 ~ "Bachelor's",
        EDUC >= 123 ~ "Advanced Degree",
        TRUE ~ NA_character_
      ), 
      levels = c("Less than HS", "HS Diploma", "Some College/Assoc", "Bachelor's", "Advanced Degree")),
      
      # Labor Force Status
      employed   = EMPSTAT %in% c(10, 12),
      unemployed = EMPSTAT %in% c(20, 21, 22),
      in_lf      = EMPSTAT %in% c(10, 12, 20, 21, 22),
      
      # Advanced Labor Metrics
      longterm_unemp = ifelse(unemployed, DURUNEMP >= 27 & DURUNEMP < 999, FALSE),
      union_member   = UNION == 2 | UNION == 3,
      
      # Unemployment Reason
      unemp_reason = case_when(
        WHYUNEMP %in% 1:3 ~ "Job Loser/Layoff",
        WHYUNEMP == 4     ~ "Job Leaver",
        WHYUNEMP == 5     ~ "Re-entrant",
        WHYUNEMP == 6     ~ "New Entrant",
        TRUE              ~ "N/A"
      ),
      
      # Earnings (Cleaned)
      weekly_earnings = ifelse(EARNWEEK < 9999, EARNWEEK, NA_real_),
      
      
      occupation_group = case_when(
        # Security Services
        OCC == 3930 ~ "Security Guards",
        
        # Food Service
        OCC %in% c(4000:4160) ~ "Food Service Workers",
        
        # Building Cleaning & Maintenance
        OCC == 4220 ~ "Janitors/Cleaners",
        OCC == 4230 ~ "Housekeepers/Maids",
        OCC == 4200 ~ "Cleaning Supervisors",
        
        # Building Maintenance (47-0000, 49-0000 series)
        OCC %in% c(6200:6260) ~ "Construction Laborers",           
        OCC %in% c(7000:7640) ~ "Building Maintenance/Repair",
        
        # Transportation (53-0000 series)
        OCC %in% c(9121:9150) ~ "Bus/Shuttle/Taxi Drivers",        
        OCC %in% c(9030:9050) ~ "Airport Workers",               
        OCC %in% c(9210:9265) ~ "Railroad/Transit Workers", 
        
        # School Support Staff
        OCC == 2545 ~ "Teaching Assistants",  
        OCC == 3603 ~ "Nursing Assistants",  
        OCC == 3601 ~ "Home Health Aids",     
      
        TRUE ~ "Other Occupation"))
  
  
  # Validation Message
  n_months <- data %>% distinct(YEAR, MONTH) %>% nrow()
  pop_check <- (sum(clean_data$WTFINL, na.rm = TRUE) / n_months) / 10^6
  message(paste0("NYC Data Prepared. Avg Monthly Weighted Population: ", round(pop_check, 2), " Million"))
  
  return(clean_data)
}