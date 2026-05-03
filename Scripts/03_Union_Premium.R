#-------------------------------------------------------------------------------
# Author: Haya Adleh
# Date: May 2026
# Data: IPUMS-CPS Basic Monthly Survey, NYC 5 Boroughs, 2015–2025
# Research Question: Does union membership reduce racial wage gaps for low-wage 
#   service workers in New York City?
# Workflow: OLS regression of log weekly earnings on race × union membership
#   interaction, controlling for education, age, industry, and year. I then predict
#   wages for a typical worker profile to translate coefficients into dollar terms.
#-------------------------------------------------------------------------------

# Load Libraries
library(tidyverse)
library(broom)    
library(scales)    

# Prepare the sample by recoding and filtering
cps <- bms_nyc %>%
  # Filter: civilian employed adults, wage/salary workers only
  filter(EMPSTAT %in% c(10, 12), AGE >= 16, !CLASSWKR %in% c(10, 13, 14)) %>%
  filter(EARNWEEK > 0, EARNWEEK < 9999) %>%
  mutate(
    
    # log weekly earnings, allows coefficients to be interpreted as approximate
    # percentage changes rather than absolute dollar differences.
    log_wage = log(EARNWEEK),
    union_member = (UNION == 2),
    female = (SEX == 2),
    
    # Age-squared captures the non-linear (concave) relationship between
    # experience and earnings: wages rise with age but at a decreasing rate,
    # eventually flattening near retirement.    
    age_sq = AGE^2,
    
    # Workers not falling into these four groups are coded NA and excluded.
    # The "Other" category is too heterogeneous to interpret
    # meaningfully in a wage gap analysis, and the cell is too small for
    # reliable regression estimates in this NYC sample.
    race_eth = case_when(
      HISPAN %in% 100:412 ~ "Hispanic",
      RACE == 100         ~ "White (Non-Hispanic)",
      RACE == 200         ~ "Black (Non-Hispanic)",
      RACE %in% 650:652   ~ "Asian (Non-Hispanic)",
      TRUE                ~ NA_character_   
    ),
    
    # White Non-Hispanic is the reference group for gap comparisons
    race_eth = relevel(factor(race_eth), ref = "White (Non-Hispanic)"),
    
    # Education -- HS Diploma is the reference
    educ_cat = case_when(
      EDUC < 73            ~ "Less than HS",
      EDUC == 73           ~ "HS Diploma/GED",
      EDUC %in% 80:100     ~ "Some College/AA",
      EDUC == 111          ~ "Bachelor's",
      EDUC >= 123          ~ "Graduate Degree",
      TRUE                ~ NA_character_   
    ),
    educ_cat = relevel(factor(educ_cat), ref = "HS Diploma/GED"),
    
    # Industry grouping -— used as fixed effects to control for industry sorting
    industry_group = case_when(
      IND %in% 7680:7790 ~ "Building & Grounds Services",
      IND %in% 8660:8690 ~ "Food Service & Hospitality",
      IND %in% 9370:9590 ~ "Government",
      IND %in% 7970:8290 ~ "Healthcare & Social Assistance",
      IND %in% 7860:7890 ~ "Education",
      IND %in% 6070:6460 ~ "Transportation & Warehousing",
      IND %in% 0770:1060 ~ "Construction",
      TRUE               ~ "Other Industries"
    ),
    industry_group = relevel(factor(industry_group), ref = "Government"),
    
    # COVID flag —- used for robustness check
    covid_period = YEAR %in% 2020:2021
  )  %>% filter(!is.na(race_eth))   # drop from sample entirely


cat(sprintf("Sample: %s observations\n", format(nrow(cps), big.mark = ",")))


# quick diagnostic -- sample sizes by industry
# Weighted estimates from cells with n < 200 are unreliable — the variance
# is too high and results will be sensitive to individual observations.

cps %>%
  count(industry_group, name = "n_obs") %>%
  arrange(n_obs) %>%
  print(n = Inf)


# --- Regression Model -------
# Model: log(EARNWEEK) = β₀
#                 + β₁(race_eth) + β₂(union_member) + β₃(race × union)  -- key terms
#                 + β₄(industry) + β₅(education)               -- controls
#                 + β₆(female) + β₇(AGE) + β₈(AGE²) + β₉(YEAR) -- controls
#                 + ε

# The interaction term (race × union) lets the union premium vary by race,
      # which is my core research question.

race_union_model <- lm(
  log_wage ~ race_eth * union_member +
    industry_group +
    educ_cat +
    female +
    AGE + age_sq +
    factor(YEAR),     # year fixed effects — absorbs macro trends
  data = cps,
  weights = EARNWT
)

# Extract the overall union premium — this is the premium for the reference
# group (White Non-Hispanic workers), from which other groups' premiums
# deviate via the interaction terms.
overall_premium <- tidy(race_union_model, conf.int = TRUE) %>%
  filter(term == "union_memberTRUE") %>%
  mutate(
    pct  = (exp(estimate) - 1) * 100,
    pct_low = (exp(conf.low)  - 1) * 100,
    pct_high  = (exp(conf.high) - 1) * 100
  )

cat(sprintf(
  "\nOverall adjusted union premium: +%.1f%% (95%% CI: %.1f%%–%.1f%%, p = %.2e)\n",
  overall_premium$pct, overall_premium$pct_low,
  overall_premium$pct_high, overall_premium$p.value))

# Robustness: does the estimate hold if we exclude the COVID years?
model_nocovid <- update(race_union_model,
                        data = cps %>% filter(!covid_period))

covid_check <- tidy(model_nocovid, conf.int = TRUE) %>%
  filter(term == "union_memberTRUE") %>%
  mutate(pct = (exp(estimate) - 1) * 100)

cat(sprintf("Robustness check (excl. 2020–21): +%.1f%%\n", covid_check$pct))

# Since it is close to the main estimate, COVID is not driving the result.


# --- Predicted Wages by Race x Union Status -------

# Regression coefficients are in log-points and difficult to communicate
# to non-technical audiences. I will use the model to predict wages for a
# specific, realistic worker profile and express results in dollars.

# Profile: 35-year-old woman, HS diploma, Building & Grounds Services, 2023
profile <- expand.grid(
  race_eth       = levels(cps$race_eth),
  union_member   = c(FALSE, TRUE),
  educ_cat       = "HS Diploma/GED",
  female         = TRUE,
  AGE            = 35,
  age_sq         = 35^2,
  industry_group = "Building & Grounds Services",
  YEAR           = 2023
)

profile$pred_wage <- exp(predict(race_union_model, newdata = profile))

# Compute gap relative to White non-union worker
white_nonunion <- profile %>%
  filter(race_eth == "White (Non-Hispanic)", !union_member) %>%
  pull(pred_wage)

profile <- profile %>%
  filter(race_eth != "Other") %>%
  mutate(
    gap_pct      = (pred_wage / white_nonunion - 1) * 100,
    union_label  = ifelse(union_member, "Union Member", "Non-Union")
  )

# Clean summary table
profile %>%
  select(race_eth, union_label, pred_wage, gap_pct) %>%
  mutate(pred_wage = dollar(round(pred_wage)),
         gap_pct   = sprintf("%+.1f%%", gap_pct)) %>%
  arrange(union_label, gap_pct) %>%
  print()


# ---- Visualization --------

p <- profile %>%
  filter(race_eth != "Other") %>%
  mutate(race_eth = fct_reorder(race_eth, pred_wage)) %>%
  
  ggplot(aes(x = race_eth, y = pred_wage, fill = union_label)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = dollar(round(pred_wage, -1))),
            position = position_dodge(width = 0.7),
            vjust = -0.5, size = 3.2, fontface = "bold") +
  
  scale_fill_manual(values = c("Union Member" = "#1a5276",
                               "Non-Union"    = "#aed6f1")) +
  scale_y_continuous(labels = dollar,
                     expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Union Membership Narrows the Racial Wage Gap",
    subtitle = "Estimated weekly earnings in NYC Building & Grounds Services (35-year-old female, HS graduate).
    \nAdjusted for demographics and labor market trends (OLS regression, IPUMS-CPS 2015–2025)",
    x        = NULL,
    y        = "Predicted Weekly Earnings",
    fill     = NULL,
    caption  = paste0(
      "Source: IPUMS-CPS Basic Monthly Survey, NYC 5 boroughs, 2015–2025.\n",
      sprintf("Overall adjusted union premium: +%.1f%% (95%% CI: %.1f%%–%.1f%%).",
              overall_premium$pct, overall_premium$pct_low, overall_premium$pct_high)
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position    = "top",
    plot.title         = element_text(face = "bold", size = 14),
    plot.subtitle      = element_text(color = "gray30", size = 9),
    plot.caption       = element_text(color = "gray50", size = 7.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank()
  )

print(p)

ggsave("outputs/fig_race_union_wage_gap.png", p, width = 9, height = 6, dpi = 150)