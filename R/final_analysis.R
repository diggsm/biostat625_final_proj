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
# pak::pak("connordonegan/geostan")
library(geostan)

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


#### Descriptive Analyses ####

##### Descriptive Statistics #####

# N states - 12
n_distinct(map_data_15_19$State)

# N counties - 1055
n_distinct(map_data_15_19$GEOID)
n_distinct(map_data_20_24$GEOID)

# % of counties with suppressed data
prop.table(table(is.na(map_data_15_19$Deaths)))*100
prop.table(table(is.na(map_data_20_24$Deaths)))*100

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
  arrange(desc(`Avg. Rate per 100,000: 2015-2019`))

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


##### Crude Maps #####

crude_map(map_data_15_19, mid_states19, "2015-2019")
crude_map(map_data_20_24, mid_states24, "2020-2024")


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
                      # Setting chains and cores to 4 for parallelization
                      chains = 4,
                      cores = 4,
                      iter = 2000,
                      quiet = TRUE)

fit_20_24 <- stan_car(Deaths ~ offset(log(Population)),
                      censor_point = 9,
                      data = map_data_20_24,
                      car_parts = cars_24,
                      family = poisson(),
                      # Setting chains and cores to 4 for parallelization
                      chains = 4,
                      cores = 4,
                      iter = 2000,
                      quiet = TRUE)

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
    pred_map_data_re_18_24$mean, 
    pred_map_data_re_15_19$mean, 
    pred_map_data_re_20_24$mean
  )*100000
)

pred_map(pred_map_data_re_15_19, mid_states19, re_max_limit, "2015-2019")
pred_map(pred_map_data_re_20_24, mid_states24, re_max_limit, "2020-2024")


##### Explore model fit #####

# Residuals map
resid_map(pred_map_data_re_15_19, mid_states19)
resid_map(pred_map_data_re_20_24, mid_states24)

# Observed vs. predicted figure
obs_v_pred_fig(pred_map_data_re_15_19)
obs_v_pred_fig(pred_map_data_re_20_24)

# Residuals vs. population
resid_v_pop_fig(pred_map_data_re_15_19)
resid_v_pop_fig(pred_map_data_re_20_24)

# View counties with the highest residuals
view_top_resid(pred_map_data_re_15_19)
view_top_resid(pred_map_data_re_20_24)

# Summarize residuals
##### NOTE #####
# Could use this to compare different model fits, tbd which one I will use for 
# the final report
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
lisa_map(results_15_19, mid_states19, "2015-2019")
lisa_map(results_20_24, mid_states24, "2020-2024")


#### Save Results ####

# Overall results
saveRDS(results_18_24, here(data_path, "results_18_24.rds"))
saveRDS(results_15_19, here(data_path, "results_15_19.rds"))
saveRDS(results_20_24, here(data_path, "results_20_24.rds"))

# Global Moran's I
saveRDS(g_moran_i_18_24, here(data_path, "g_moran_i_18_24.rds"))
saveRDS(g_moran_i_15_19, here(data_path, "g_moran_i_15_19.rds"))
saveRDS(g_moran_i_20_24, here(data_path, "g_moran_i_20_24.rds"))
