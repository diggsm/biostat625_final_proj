# final_analysis.R
#
# The final analysis script for my BIOSTAT 625 final project. This project 
# explores whether there is geospatial clustering of drug overdose rates by
# county, looking across two 5-year periods spanning the start of the COVID-19 
# pandemic.

#### Setup ####

library(here)
library(readxl)
library(sf)
library(tigris)
library(ggplot2)
library(tidyverse)
library(tidycensus)
library(spdep)
library(gtsummary)
# pak::pak("connordonegan/geostan")
library(geostan)
library(patchwork)
library(kableExtra)

# Path to data
auth <- yaml::read_yaml(here("auth.yaml"))
data_path <- auth$data_path

#### Read and process data ####

source(here("R/helper_functions.R"))

# 2015-2019 CDC Wonder Data
cdc_data_15_19 <- read_xlsx(
  here(data_path, "overdose_deaths_by_county_midwest_2015-2019.xlsx"),
  range = "B1:J1056"
)

# 2020-2024 CDC Wonder Data
cdc_data_20_24 <- read_xlsx(
  here(data_path, "overdose_deaths_by_county_midwest_2020-2024.xlsx"),
  range = "B1:L1056"
)

# Clean and process data
# NOTE: 15_19 data has many crude rates suppressed as "Unreliable"
#       Overriding this by manually re-calculating crude rate
cdc_data_15_19 <- clean_cdc(cdc_data_15_19) |> 
  mutate(`Crude Rate` = round(Deaths/Population*100000, 1))
cdc_data_20_24 <- clean_cdc(cdc_data_20_24)

# Midwest states, by year
state_names <- cdc_data_15_19$State |> unique()
mid_states24 <- states(cb = T, year = 2024) |> 
  filter(NAME %in% state_names)
mid_states19 <- states(cb = T, year = 2019) |> 
  filter(NAME %in% state_names)

# Midwest counties, by year
mid_counties24 <- counties(state = state_names, cb = T, year = 2024)
mid_counties19 <- counties(state = state_names, cb = T, year = 2019)

# Merge cdc data to county
map_data_15_19 <- left_join(
  mid_counties19, cdc_data_15_19,
  join_by(GEOID == `County Code`)
)

map_data_20_24 <- left_join(
  mid_counties24, cdc_data_20_24,
  join_by(GEOID == `County Code`)
)

# Get variables table from the 2024 5-year American Community Survey (ACS)
acs5_vars24 <- load_variables(
  year = 2024, dataset = "acs5", cache = TRUE
)
acs5_vars_profile24 <- load_variables(
  year = 2024, dataset = "acs5/profile", cache = TRUE
)
acs5_vars_subject24 <- load_variables(
  year = 2024, dataset = "acs5/subject", cache = TRUE
)

# Get ACS estimates
midwest_acs_15_19 <- get_acs(
  geography = "county",
  variables = c(
    # Median income
    med_income = "DP03_0062", # "B19013_001"
    # Percent below poverty line
    perc_pov = "DP03_0119P",
    # Percent unemployed
    perc_unemp = "DP03_0009P",
    # Gini index of income inequality
    income_ineq = "B19083_001",
    # Total # households
    total_house = "B11001_001E",
    # Number of households living alone
    n_live_alone = "B11001_008E",
    # % ages 19-64 (working age) without health insurance
    perc_unins = "S2701_C05_012E"
  ),
  state = state_names,
  year = 2015,
  survey = "acs5",
  output = "wide"
) |> 
  mutate(
    perc_live_alone = (n_live_alone / total_house)*100
  )

midwest_acs_20_24 <- get_acs(
  geography = "county",
  variables = c(
    # Median income
    med_income = "DP03_0062", # "B19013_001"
    # Percent below poverty line
    perc_pov = "DP03_0119P",
    # Percent unemployed
    perc_unemp = "DP03_0009P",
    # Gini index of income inequality
    income_ineq = "B19083_001",
    # Total # households
    total_house = "B11001_001E",
    # Number of households living alone
    n_live_alone = "B11001_008E",
    # % ages 19-64 (working age) without health insurance
    perc_unins = "S2701_C05_012E"
  ),
  state = state_names,
  year = 2015,
  survey = "acs5",
  output = "wide"
) |> 
  mutate(
    perc_live_alone = (n_live_alone / total_house)*100
  )

# Merge ACS data to map data
# NOTE: -2 index is a quick fix to remove the NAME variable from ACS data
map_data_15_19 <- left_join(
  map_data_15_19, midwest_acs_15_19[, -2], join_by(GEOID)
) 

map_data_20_24 <- left_join(
  map_data_20_24, midwest_acs_20_24[, -2], join_by(GEOID)
) 

#### Descriptive Analyses ####

##### Descriptive Statistics #####

# N deaths
sum(map_data_15_19$Deaths, na.rm = T) + sum(map_data_20_24$Deaths, na.rm = T)
sum(map_data_15_19$Deaths, na.rm = T) 
sum(map_data_20_24$Deaths, na.rm = T)

# N states - 12
n_distinct(map_data_15_19$State)

# N counties - 1055
n_distinct(map_data_15_19$GEOID)
n_distinct(map_data_20_24$GEOID)

# % of counties with suppressed data
table(is.na(map_data_15_19$Deaths))
prop.table(table(is.na(map_data_15_19$Deaths)))*100
table(is.na(map_data_20_24$Deaths))
prop.table(table(is.na(map_data_20_24$Deaths)))*100

# Median income distribution, 2015-2019
summary(map_data_15_19$med_incomeE)

# Prevalence of poverty distribution, 2015-2019
summary(map_data_15_19$perc_povE)

# Prevalence of unemployment distribution, 2015-2019
summary(map_data_15_19$perc_unempE)

# Distribution of ACS variables by state, 2015-2019
map_data_15_19 |> 
  st_drop_geometry() |> 
  summarise(
    med_med_income = median(med_incomeE),
    med_perc_pov = median(perc_povE),
    med_perc_unemp = median(perc_unempE),
    .by = State
  ) |> 
  arrange(desc(med_med_income))

# Histogram of overdose mortality rates pre-post COVID, overall
bind_rows(map_data_15_19, map_data_20_24, .id = "years") |> 
  mutate(years = case_when(
    years == 1 ~ "2015-2019", years == 2 ~ "2020-2024"
  )) |> 
  ggplot(aes(x = `Crude Rate`, fill = years)) +
  geom_histogram(position = "identity", alpha = 0.5) +
  theme_minimal() +
  labs(x = "Crude Overdose Rate per 100,000", y = "Count")

# Histogram of overdose mortality rates pre-post COVID, by state
bind_rows(map_data_15_19, map_data_20_24, .id = "years") |> 
  mutate(years = case_when(
    years == 1 ~ "2015-2019", years == 2 ~ "2020-2024"
  )) |> 
  ggplot(aes(x = `Crude Rate`, fill = years)) +
  geom_histogram(position = "identity", alpha = 0.5) +
  facet_wrap(~State) +
  theme_minimal() +
  labs(x = "Crude Overdose Rate per 100,000", y = "Count")

# Summary of overdose mortality rates, overall
summary(map_data_15_19$`Crude Rate`)
summary(map_data_20_24$`Crude Rate`)

# Average mortality rates by state
bind_rows(map_data_15_19, map_data_20_24, .id = "years") |> 
  st_drop_geometry() |> 
  summarise(
    avg_rate = round(mean(`Crude Rate`, na.rm = T), 2),
    .by = c(State, years)
  ) |> 
  pivot_wider(names_from = years, values_from = avg_rate) |> 
  rename(
    "Avg. Rate per 100,000: 2015-2019" = `1`,
    "Avg. Rate per 100,000: 2020-2024" = `2`
  ) |> 
  arrange(desc(`Avg. Rate per 100,000: 2015-2019`)) |> 
  mutate(
    Difference = `Avg. Rate per 100,000: 2020-2024` - 
      `Avg. Rate per 100,000: 2015-2019`
  ) # |> 
  # Format as kable for report
  # knitr::kable()

# Top 20 counties with highest mortality rates
map_data_15_19 |> 
  st_drop_geometry() |> 
  slice_max(order_by = `Crude Rate`, n = 20) |> 
  select(County, State, Deaths, Population, `Crude Rate`)

map_data_20_24 |> 
  st_drop_geometry() |> 
  slice_max(order_by = `Crude Rate`, n = 20) |> 
  select(County, State, Deaths, Population, `Crude Rate`)

# Histogram changes in mortality rate pre-post COVID
full_join(
  st_drop_geometry(map_data_15_19[, c("GEOID", "Crude Rate")]), 
  st_drop_geometry(map_data_20_24[, c("GEOID", "Crude Rate")]),
  join_by(GEOID)
) |> 
  mutate(diff = `Crude Rate.y` - `Crude Rate.x`) |> 
  ggplot(aes(x = diff)) +
  geom_histogram(fill = "dodgerblue") +
  geom_vline(xintercept = 0, color = "gray25", linetype = "dashed") +
  theme_minimal() +
  labs(x = "Change in Mortality Rate, 2020-2024 vs. 2015-2019", y = "Count")

# Summary of changes in mortality rate pre-post COVID
full_join(
  st_drop_geometry(map_data_15_19[, c("GEOID", "Crude Rate")]), 
  st_drop_geometry(map_data_20_24[, c("GEOID", "Crude Rate")]),
  join_by(GEOID)
) |> 
  mutate(diff = `Crude Rate.y` - `Crude Rate.x`) |> 
  pull(diff) |> 
  summary()

# N counties that saw a rate increase
full_join(
  st_drop_geometry(map_data_15_19[, c("GEOID", "Crude Rate")]), 
  st_drop_geometry(map_data_20_24[, c("GEOID", "Crude Rate")]),
  join_by(GEOID)
) |> 
  mutate(incr_rate = (`Crude Rate.y` - `Crude Rate.x`) > 0) |> 
  pull(incr_rate) |> 
  summary()


##### Crude Maps #####

mapA <- crude_map(map_data_15_19, mid_states19, "2015-2019")
mapB <- crude_map(map_data_20_24, mid_states24, "2020-2024")

(mapA + mapB) +
  plot_annotation(tag_levels = "A")


#### Bayesian CAR Model ####

# Adjacency matrix
C_19 <- shape2mat(mid_counties19, style = "B")
C_24 <- shape2mat(mid_counties24, style = "B")

# Quick spatial diagnostics
sp_diag(map_data_15_19$`Crude Rate`, map_data_15_19, w = C_19, name = "Crude Rate")
sp_diag(map_data_20_24$`Crude Rate`, map_data_20_24, w = C_24, name = "Crude Rate")

# Prepare list of data for the conditional autoregressive (CAR) model
cars_19 <- prep_car_data(C_19)
cars_24 <- prep_car_data(C_24)

##### Fit models #####
fit_15_19 <- stan_car(Deaths ~ offset(log(Population)),
                      censor_point = 9,
                      data = map_data_15_19,
                      car_parts = cars_19,
                      family = poisson(),
                      seed = 625,
                      # Setting cores to 4 for parallelization
                      chains = 4,
                      cores = 4,
                      iter = 2000,
                      quiet = TRUE)

fit_20_24 <- stan_car(Deaths ~ offset(log(Population)),
                      censor_point = 9,
                      data = map_data_20_24,
                      car_parts = cars_24,
                      family = poisson(),
                      seed = 625,
                      # Setting cores to 4 for parallelization
                      chains = 4,
                      cores = 4,
                      iter = 2000,
                      quiet = TRUE)

# Timing model run
# bench::mark({
#   stan_car(Deaths ~ offset(log(Population)),
#            censor_point = 9,
#            data = map_data_15_19,
#            car_parts = cars_19,
#            family = poisson(),
#            # Setting chains and cores to 4 for parallelization
#            chains = 4,
#            cores = 4,
#            iter = 2000,
#            quiet = TRUE)
# })

# Quick model diagnostics
sp_diag(fit_15_19, map_data_15_19)
sp_diag(fit_20_24, map_data_20_24)

# Summary of model
print(fit_15_19)
print(fit_20_24)

# Get predictions
pred_map_data_15_19 <- cbind(map_data_15_19, fitted(fit_15_19))
pred_map_data_20_24 <- cbind(map_data_20_24, fitted(fit_20_24))


##### Predicted maps #####

re_max_limit <- max(
  c(
    pred_map_data_15_19$mean, 
    pred_map_data_20_24$mean
  )*100000
)

pred_mapA <- pred_map(
  pred_map_data_15_19, mid_states19, re_max_limit, "2015-2019"
)
pred_mapB <- pred_map(
  pred_map_data_20_24, mid_states24, re_max_limit, "2020-2024"
)

(pred_mapA + pred_mapB) +
  plot_annotation(tag_levels = "A")

##### Repeat Descriptive Analyses #####

# Histogram of overdose mortality rates pre-post COVID, overall
bind_rows(pred_map_data_15_19, pred_map_data_20_24, .id = "years") |> 
  mutate(
    years = case_when(
      years == 1 ~ "2015-2019", years == 2 ~ "2020-2024"
    )
  ) |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  ggplot(aes(x = `Predicted Rate`, fill = years)) +
  geom_histogram(position = "identity", alpha = 0.5) +
  theme_minimal() +
  labs(x = "Predicted Overdose Rate per 100,000", y = "Count")

# Histogram of overdose mortality rates pre-post COVID, by state
bind_rows(pred_map_data_15_19, pred_map_data_20_24, .id = "years") |> 
  mutate(
    years = case_when(
      years == 1 ~ "2015-2019", years == 2 ~ "2020-2024"
    )
  ) |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  ggplot(aes(x = `Predicted Rate`, fill = years)) +
  geom_histogram(position = "identity", alpha = 0.5) +
  facet_wrap(~State) +
  theme_minimal() +
  labs(x = "Predicted Overdose Rate per 100,000", y = "Count")

# Summary of overdose mortality rates, overall
summary(pred_map_data_15_19$mean*100000)
summary(pred_map_data_20_24$mean*100000)

# Average mortality rates by state
bind_rows(pred_map_data_15_19, pred_map_data_20_24, .id = "years") |> 
  st_drop_geometry() |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  summarise(
    avg_rate = round(mean(`Predicted Rate`, na.rm = T), 2),
    .by = c(State, years)
  ) |> 
  pivot_wider(names_from = years, values_from = avg_rate) |> 
  rename(
    "Avg. Rate per 100,000: 2015-2019" = `1`,
    "Avg. Rate per 100,000: 2020-2024" = `2`
  ) |> 
  arrange(desc(`Avg. Rate per 100,000: 2015-2019`)) |> 
  mutate(
    Difference = `Avg. Rate per 100,000: 2020-2024` - 
      `Avg. Rate per 100,000: 2015-2019`
  ) |> 
  # Format as kable for report
  knitr::kable()

# Top 20 counties with highest mortality rates
pred_map_data_15_19 |> 
  st_drop_geometry() |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  slice_max(order_by = mean, n = 20) |> 
  select(County, State, Deaths, Population, `Predicted Rate`)

pred_map_data_20_24 |> 
  st_drop_geometry() |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  slice_max(order_by = mean, n = 20) |> 
  select(County, State, Deaths, Population, `Predicted Rate`)

# Histogram changes in mortality rate pre-post COVID
full_join(
  st_drop_geometry(pred_map_data_15_19[, c("GEOID", "mean")]), 
  st_drop_geometry(pred_map_data_20_24[, c("GEOID", "mean")]),
  join_by(GEOID)
) |> 
  mutate(diff = (mean.y - mean.x)*10000) |> 
  ggplot(aes(x = diff)) +
  geom_histogram(fill = "dodgerblue") +
  geom_vline(xintercept = 0, color = "gray25", linetype = "dashed") +
  theme_minimal() +
  labs(x = "Change in Mortality Rate, 2020-2024 vs. 2015-2019", y = "Count")

# Summary of changes in mortality rate pre-post COVID
full_join(
  st_drop_geometry(pred_map_data_15_19[, c("GEOID", "mean")]), 
  st_drop_geometry(pred_map_data_20_24[, c("GEOID", "mean")]),
  join_by(GEOID)
) |> 
  mutate(diff = (mean.y - mean.x)*100000) |> 
  pull(diff) |> 
  summary()

# N counties that saw a rate increase
full_join(
  st_drop_geometry(pred_map_data_15_19[, c("GEOID", "mean")]), 
  st_drop_geometry(pred_map_data_20_24[, c("GEOID", "mean")]),
  join_by(GEOID)
) |> 
  mutate(incr_rate = (mean.y - mean.x) > 0) |> 
  pull(incr_rate) |> 
  summary()


##### Explore model fit #####

# Summarize residuals
pred_map_data_15_19 |> 
  mutate(resid = mean*100000 - Crude.Rate) |> 
  pull(resid) |> 
  summary()

pred_map_data_20_24 |> 
  mutate(resid = mean*100000 - Crude.Rate) |> 
  pull(resid) |> 
  summary()

# Histogram of residuals
pred_map_data_15_19 |> 
  mutate(resid = mean*100000 - Crude.Rate) |> 
  ggplot(aes(x = resid)) +
  geom_histogram(fill = "dodgerblue") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray25") +
  theme_minimal() +
  labs(x = "Residual (Observed - Predicted)", y = "Count")

pred_map_data_20_24 |> 
  mutate(resid = mean*100000 - Crude.Rate) |> 
  ggplot(aes(x = resid)) +
  geom_histogram(fill = "dodgerblue") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray25") +
  theme_minimal() +
  labs(x = "Residual (Observed - Predicted)", y = "Count")

# Average residual by state
avg_resid_state_1519 <- pred_map_data_15_19 |> 
  st_drop_geometry() |> 
  mutate(resid = mean*100000 - Crude.Rate) |> 
  summarise(
    Median = median(resid, na.rm = T),
    `Median (Q1, Q3): 2015-2019` = paste0(
      median(resid, na.rm = T) |> round(2), " (",
      quantile(resid, probs = 0.25, na.rm = T) |> round(2), ", ",
      quantile(resid, probs = 0.75, na.rm = T) |> round(2), ")"
    ),
    .by = State
  ) |> 
  arrange(desc(Median)) |> 
  select(-Median)

avg_resid_state_2024 <- pred_map_data_20_24 |> 
  st_drop_geometry() |> 
  mutate(resid = mean*100000 - Crude.Rate) |> 
  summarise(
    Median = median(resid, na.rm = T),
    `Median (Q1, Q3): 2020-2024` = paste0(
      median(resid, na.rm = T) |> round(2), " (",
      quantile(resid, probs = 0.25, na.rm = T) |> round(2), ", ",
      quantile(resid, probs = 0.75, na.rm = T) |> round(2), ")"
    ),
    .by = State
  )  |> 
  arrange(desc(Median)) |> 
  select(-Median) 

cbind(avg_resid_state_1519, avg_resid_state_2024) |> 
  # Format as kable for report
  knitr::kable()

# Residuals map
resid_mapA <- resid_map(pred_map_data_15_19, mid_states19, "2015-2019")
resid_mapB <- resid_map(pred_map_data_20_24, mid_states24, "2020-2024")

(resid_mapA + resid_mapB) +
  plot_annotation(tag_levels = "A")

# Observed vs. predicted figure
resid_figA <- obs_v_pred_fig(
  pred_map_data_15_19, pred_map_data_20_24, "2015-2019"
)
resid_figB <- obs_v_pred_fig(
  pred_map_data_20_24, pred_map_data_15_19, "2020-2024"
)

(resid_figA + resid_figB) +
  plot_annotation(tag_levels = "A")

# Explore counties with an observed rate of 0
pred_map_data_15_19 |> 
  filter(Crude.Rate == 0) |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  pull(`Predicted Rate`) |> 
  summary()

pred_map_data_20_24 |> 
  filter(Crude.Rate == 0) |> 
  mutate(`Predicted Rate` = mean*100000) |> 
  pull(`Predicted Rate`) |> 
  summary()

# Residuals vs. population
resid_pop_figA <- resid_v_pop_fig(pred_map_data_15_19, "2015-2019")
resid_pop_figB <- resid_v_pop_fig(pred_map_data_20_24, "2020-2024")

(resid_pop_figA + resid_pop_figB) +
  plot_annotation(tag_levels = "A")

# View counties with the highest residuals
view_top_resid(pred_map_data_15_19)
view_top_resid(pred_map_data_20_24)

# Summarize residuals
summary_resid(pred_map_data_15_19)
summary_resid(pred_map_data_20_24)


#### Spatial Analysis ####

##### Global Moran's I #####

# Generate neighbors list
neighbors19 <- poly2nb(mid_counties19)
neighbors24 <- poly2nb(mid_counties24)

# Calculate weights, standardized by row
weights19 <- nb2listw(neighbors19, style = "W")
weights24 <- nb2listw(neighbors24, style = "W")

# Calculate global Moran's I
# Global Moran's I gives a clustering value for the midwest region overall
g_moran_i_15_19 <- moran.test(pred_map_data_15_19$mean, weights19)
g_moran_i_15_19
g_moran_i_20_24 <- moran.test(pred_map_data_20_24$mean, weights24)
g_moran_i_20_24


##### LISA Analysis #####

# Local Moran's I gives a clustering value for each county
l_moran_i_15_19 <- localmoran(pred_map_data_15_19$mean, weights19)
l_moran_i_20_24 <- localmoran(pred_map_data_20_24$mean, weights24)

# Generate results
results_15_19 <- prep_lisa(pred_map_data_15_19, weights24, l_moran_i_15_19)
results_20_24 <- prep_lisa(pred_map_data_20_24, weights24, l_moran_i_20_24) 

# LISA analysis figures
lisaA <- lisa_map(results_15_19, mid_states19, "2015-2019")
lisaB <- lisa_map(results_20_24, mid_states24, "2020-2024")

(lisaA + lisaB) +
  plot_annotation(tag_levels = "A")


#### Predictive Model ####

# Explore correlation of candidate predictor variables
var_names = c(
  "Income Inequality Index", "Median Income", "% Living Alone",
  "% Below Poverty Line", "% Unemployed", "% Uninsured"
)

midwest_acs_15_19 |> 
  select(
    income_ineqE, perc_unins, med_incomeE, perc_povE, perc_unempE, perc_live_alone
  ) |> 
  rename(
    "Income Inequality Index" = income_ineqE,
    "Median Income" = med_incomeE,
    "% Living Alone" = perc_live_alone,
    "% Below Poverty Line" = perc_povE,
    "% Unemployed" = perc_unempE,
    "% Uninsured" = perc_unins
  ) |> 
  cor() |> 
  as_tibble(rownames = "pred1") |> 
  pivot_longer(
    cols = c(`Income Inequality Index`:`% Living Alone`), 
    names_to = "pred2", 
    values_to = "corr"
  ) |> 
  mutate(corr_lab = round(corr, 2)) |> 
  ggplot(aes(x = pred1, y = pred2, fill = corr)) +
  geom_tile(color = "white", linewidth = 0.8) +
  scale_fill_gradient2(
    low = "#0815A6", mid = "gray90", high = "#A61D08",
    midpoint = 0,
    na.value = "gray50",
    name = "Correlation"
  ) +
  geom_text(aes(label = corr_lab), size = 3.5, color = "black") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(x = NULL, y = NULL)

# Try fitting a logistic regression model to predict LISA quadrant change

lr_data <- bind_rows(results_15_19, results_20_24, .id = "years") |> 
  st_drop_geometry() |> 
  mutate(years = case_when(
    years == "1" ~ "15_19", years == "2" ~ "20_24"
  )) |> 
  select(years, GEOID, NAME, Deaths:mean, lm_quad) |> 
  pivot_wider(names_from = years, values_from = c(Deaths:lm_quad)) |> 
  mutate(
    # Track shifts in lm_quad, excluding changes to/from non-significance
    any_shift = case_when(
      lm_quad_15_19 != lm_quad_20_24 & 
        lm_quad_15_19 != "Non-significant" & 
        lm_quad_20_24 != "Non-significant" ~ 1,
      lm_quad_15_19 == lm_quad_20_24 &
        lm_quad_15_19 != "Non-significant" & 
        lm_quad_20_24 != "Non-significant" ~ 0
    )
  )

# Table of LISA quadrant shifts
# NOTE: The kinds of shifts that occurred were:
        # High-Low -> High-High (hotter)
        # Low-Low -> Low-High (hotter)
        # Low-High -> Low-Low (colder)
        # High-High -> Low-High (colder)
        # High-Low -> Low-High (neutral?)
lr_data |> 
  select(lm_quad_15_19, lm_quad_20_24, any_shift) |> 
  table(useNA = "always")

# Cleaner table of LISA quadrant shifts for report
lr_data |> 
  select(lm_quad_15_19, lm_quad_20_24) |> 
  table() |> 
  knitr::kable()

lr_data <- lr_data |> 
  mutate(
    # Track counties that experienced a shift colder/lower 
    # (either themselves, or the region around them)
    shift_type = case_when(
      (lm_quad_15_19 == "Low-High" & lm_quad_20_24 == "Low-Low") |
        (lm_quad_15_19 == "High-High" & lm_quad_20_24 == "Low-High") ~ "colder",
      (lm_quad_15_19 == "High-Low" & lm_quad_20_24 == "High-High") |
        (lm_quad_15_19 == "Low-Low" & lm_quad_20_24 == "Low-High") ~ "hotter",
      (lm_quad_15_19 == "High-Low" & lm_quad_20_24 == "Low-High") ~ "neutral"
    ),
    shift_cold = case_when(
      shift_type == "colder" ~ 1,
      shift_type %in% c("hotter", "neutral") ~ 0
    ),
    shift_hot = case_when(
      shift_type == "hotter" ~ 1,
      shift_type %in% c("colder", "neutral") ~ 0
    )
  )

# Table of hotter and colder shifts
table(lr_data$shift_type)

# Prep data
lr_data <- lr_data |> 
  mutate(
    income_ineqE_15_19 = income_ineqE_15_19*100,
    Population_15_19 = Population_15_19/10000
  )

# Cold shift model
model_cold <- glm(
    shift_cold ~ income_ineqE_15_19 + perc_povE_15_19 + perc_unins_15_19 + 
      perc_unempE_15_19 + perc_live_alone_15_19 + Population_15_19, 
    family = binomial(link = "logit"),
    data = lr_data
  )

# Summary of model
summary(model_cold)
tbl_regression(
  model_cold,
  exponentiate = TRUE,
  label = list(
    income_ineqE_15_19 = "Gini's Income Inequality Index (%)",
    perc_unins_15_19 = "Percent Uninsured",
    perc_povE_15_19 = "Percent Living Below Poverty Line",
    perc_unempE_15_19 = "Percent Unemployed",
    perc_live_alone_15_19 = "Percent Living Alone",
    Population_15_19 = "Population (10,000s)"
  )
) |> 
  as_kable(format = "markdown")

# Coefficients
summary(model_cold)$coefficients

# Income inequality index per +0.01
(coef(model_cold)[2]) |> exp()

# % unemployed change per +1% point
coef(model_cold)[5] |> exp()

# Population change per +10,000
(coef(model_cold)[7]*10000) |> exp()

# Hot shift model
model_hot <- glm(
  shift_hot ~ income_ineqE_15_19 + 
    perc_povE_15_19 + perc_unins_15_19 + perc_unempE_15_19 + 
    perc_live_alone_15_19 + Population_15_19,
  family = binomial(link = "logit"), 
  data = lr_data
)

# Summary of model
summary(model_hot)
tbl_regression(
  model_hot,
  exponentiate = TRUE,
  label = list(
    income_ineqE_15_19 = "Gini's Income Inequality Index (%)",
    perc_unins_15_19 = "Percent Uninsured",
    perc_povE_15_19 = "Percent Living Below Poverty Line",
    perc_unempE_15_19 = "Percent Unemployed",
    perc_live_alone_15_19 = "Percent Living Alone",
    Population_15_19 = "Population (10,000s)"
  )
) |> 
  as_kable(format = "markdown")

# Model coefficients
summary(model_hot)$coefficients

# % unemployed change per +1% point
coef(model_hot)[5] |> exp()

#### Save Results ####

# Overall results
saveRDS(results_15_19, here(data_path, "results_15_19.rds"))
saveRDS(results_20_24, here(data_path, "results_20_24.rds"))

# Global Moran's I
saveRDS(g_moran_i_15_19, here(data_path, "g_moran_i_15_19.rds"))
saveRDS(g_moran_i_20_24, here(data_path, "g_moran_i_20_24.rds"))
