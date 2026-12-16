# cdc_wonder_midwest_eda.R
#
# A script exploring CDC WONDER data on overdose-related deaths by county in the 
# U.S. Midwest. Overdose-related deaths were identified using ICD-10 codes 
# X40–X45 (Accidental), X60–X65 (Suicide), X85 (Homicide), and 
# Y10–Y15 (Unknown). The datasets explored span 2015-2019 (pre-covid period), 
# and 2020-2024 (post-covid period).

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

# Auth
auth <- yaml::read_yaml(here("auth.yaml"))
data_path <- auth$data_path
# NOTE: The code below only needs to be run once. You may need to restart R 
#       before using your API key for the first time.
# census_api_key(key = auth$api, install = TRUE)


#### Read and process data ####

# Source helper functions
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

# Process data
# NOTE: 15_19 data has many crude rates suppressed as "Unreliable"
#       Overriding this by manually re-calculating crude rate
cdc_data_15_19 <- clean_cdc(cdc_data_15_19) |> 
  mutate(`Crude Rate` = round(Deaths/Population*100000, 1))
cdc_data_20_24 <- clean_cdc(cdc_data_20_24)

# Midwest states, by year
state_names <- cdc_data_18_24$State |> unique()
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
# acs5_vars24 <- load_variables(
#   year = 2024, dataset = "acs5", cache = TRUE
# )
# acs5_vars_profile24 <- load_variables(
#   year = 2024, dataset = "acs5/profile", cache = TRUE
# )
# acs5_vars_subject24 <- load_variables(
#   year = 2024, dataset = "acs5/subject", cache = TRUE
# )


# Get ACS estimates
midwest_acs_20_24 <- get_acs(
  geography = "county",
  variables = c(
    # Median income
    med_income = "DP03_0062", # "B19013_001"
    # Percent below poverty line
    perc_pov = "DP03_0119P",
    # Percent unemployed
    perc_unemp = "DP03_0009P"
  ),
  state = state_names,
  year = 2024,
  survey = "acs5",
  output = "wide"
)

midwest_acs_15_19 <- get_acs(
  geography = "county",
  variables = c(
    # Median income
    med_income = "DP03_0062", # "B19013_001"
    # Percent below poverty line
    perc_pov = "DP03_0119P",
    # Percent unemployed
    perc_unemp = "DP03_0009P"
  ),
  state = state_names,
  year = 2019,
  survey = "acs5",
  output = "wide"
)

# Merge ACS data to map data
# NOTE: -2 index is a quick fix to remove the NAME variable from ACS data
map_data_15_19 <- left_join(
  map_data_15_19, midwest_acs_15_19[, -2], join_by(GEOID)
) 
map_data_20_24 <- left_join(
  map_data_20_24, midwest_acs_20_24[, -2], join_by(GEOID)
) 

#### Generate Maps ####

# Map - Crude Rate of Overdose-Related Deaths, by County
crude_map(map_data_15_19, mid_states19, "2015-2019")
crude_map(map_data_20_24, mid_states24, "2020-2024")

# Change in crude overdose rates pre- vs. post-pandemic
full_join(
  map_data_20_24,
  st_drop_geometry(map_data_15_19[, c("GEOID", "Crude Rate")]),
  join_by(GEOID)
) |> 
  mutate(change = `Crude Rate.x` - `Crude Rate.y`) |> 
  ggplot() + 
  geom_sf(aes(fill = change), color = "white", linewidth = 0.2) +
  scale_fill_gradient2(
    low = "#0815A6", mid = "gray90", high = "#A61D08",
    midpoint = 0,
    na.value = "gray",
    name = "Change in\nPredicted\nCrude Rate"
  ) +
  geom_sf(
    data = mid_states24,
    fill = NA, color = "white", linewidth = 0.5,
    inherit.aes = F
  ) +
  theme_void() +
  labs(title = paste(
    "Change in Overdose-Related Death Rate by County\n between 2015-2019 vs. 2020-2024"
  ))

# Median income
acs_map(
  map_data_15_19, mid_states19, 
  "med_incomeE", "Median Income", "2015-2019"
)
acs_map(
  map_data_20_24, mid_states24, 
  "med_incomeE", "Median Income", "2020-2024"
)

# Percent below the poverty line
acs_map(
  map_data_15_19, mid_states19, 
  "perc_povE", "Percent Below \nPoverty Line", "2015-2019"
)
acs_map(
  map_data_20_24, mid_states24, 
  "perc_povE", "Percent Below \nPoverty Line", "2020-2024"
)

# Percent unemployed
acs_map(
  map_data_15_19, mid_states19, 
  "perc_unempE", "Percent Unemployed", "2015-2019"
)
acs_map(
  map_data_20_24, mid_states24, 
  "perc_unempE", "Percent Unemployed", "2020-2024"
)

#### Use geostan to fill in missing counties ####

# Adjacency matrix
C_19 <- shape2mat(mid_counties19, style = "B")
C_24 <- shape2mat(mid_counties24, style = "B")

# Quick spatial diagnostics
sp_diag(map_data_15_19$`Crude Rate`, map_data_15_19, w = C_19, name = "Crude Rate")
sp_diag(map_data_20_24$`Crude Rate`, map_data_20_24, w = C_24, name = "Crude Rate")

# Prepare list of data for the conditional autoregressive (CAR) model
cars_19 <- prep_car_data(C_19)
cars_24 <- prep_car_data(C_24)


##### Fit crude model #####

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

# Predicted map
crude_max_limit <- max(
  c(pred_map_data_15_19$mean, pred_map_data_20_24$mean)*100000
)

pred_map(pred_map_data_15_19, mid_states19, crude_max_limit, "2015-2019")
pred_map(pred_map_data_20_24, mid_states24, crude_max_limit, "2020-2024")

# Change in predicted overdose rates pre- vs. post-pandemic
full_join(
  pred_map_data_20_24,
  st_drop_geometry(pred_map_data_15_19[, c("GEOID", "mean")]),
  join_by(GEOID)
) |> 
  mutate(change = (`mean.x` - `mean.y`)*100000) |> 
  ggplot() + 
  geom_sf(aes(fill = change), color = "white", linewidth = 0.2) +
  scale_fill_gradient2(
    low = "#0815A6", mid = "gray90", high = "#A61D08",
    midpoint = 0,
    na.value = "gray",
    name = "Change in\nPredicted\nCrude Rate"
  ) +
  geom_sf(
    data = mid_states24,
    fill = NA, color = "white", linewidth = 0.5,
    inherit.aes = F
  ) +
  theme_void() +
  labs(title = paste(
    "Change in Predicted Overdose-Related Death Rates by County\n between 2015-2019 vs. 2020-2024"
  ))

# Map of model residuals
resid_map(pred_map_data_15_19, mid_states19)
resid_map(pred_map_data_20_24, mid_states24)

# Plot of observed vs. predicted overdose rates
# Model appears to be doing an okay job predicting rates in the counties that
# have existing data. However, it overpredicts for counties whose observed rate
# was 0 and underpredicts for a few counties with high rates.
obs_v_pred_fig(pred_map_data_15_19)
obs_v_pred_fig(pred_map_data_20_24)

# Plot of residuals vs. population
resid_v_pop_fig(pred_map_data_15_19)
resid_v_pop_fig(pred_map_data_20_24)

# View the counties with the largest residuals
# Most of these appear to be in North Dakota
# view_top_resid(pred_map_data_15_19)
# view_top_resid(pred_map_data_20_24)


##### Fit model with county random effect ####
# WARNING - some warning messages about these fits

fit_re_15_19 <- stan_car(Deaths ~ offset(log(Population)),
                      re = ~GEOID,
                      censor_point = 9,
                      data = map_data_15_19,
                      car_parts = cars_19,
                      family = poisson(),
                      # Setting chains and cores to 4 for parallelization
                      chains = 4,
                      cores = 4,
                      iter = 2000,
                      quiet = TRUE)

fit_re_20_24 <- stan_car(Deaths ~ offset(log(Population)),
                      re = ~GEOID,
                      censor_point = 9,
                      data = map_data_20_24,
                      car_parts = cars_24,
                      family = poisson(),
                      # Setting chains and cores to 4 for parallelization
                      chains = 4,
                      cores = 4,
                      iter = 2000,
                      quiet = TRUE)

# Get predictions
pred_map_data_re_15_19 <- cbind(map_data_15_19, fitted(fit_re_15_19))
pred_map_data_re_20_24 <- cbind(map_data_20_24, fitted(fit_re_20_24))

# Predicted map
re_max_limit <- max(
  c(pred_map_data_re_15_19$mean, pred_map_data_re_20_24$mean)*100000
)

pred_map(pred_map_data_re_15_19, mid_states19, re_max_limit, "2015-2019")
pred_map(pred_map_data_re_20_24, mid_states24, re_max_limit, "2020-2024")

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
# view_top_resid(pred_map_data_re_15_19)
# view_top_resid(pred_map_data_re_20_24)


##### Fit model with predictors ####

fit_adj_15_19 <- stan_car(Deaths ~ offset(log(Population)) + med_incomeE +
                            perc_povE + perc_unempE,
                          censor_point = 9,
                          data = map_data_15_19,
                          car_parts = cars_19,
                          family = poisson(),
                          # Setting chains and cores to 4 for parallelization
                          chains = 4,
                          cores = 4,
                          iter = 2000,
                          quiet = TRUE)

# WARNING: R-hat was 1.63, transitions exceeded max treedepth, BFMI was low...
# Lots of errors for this particular model run.
fit_adj_20_24 <- stan_car(Deaths ~ offset(log(Population)) + med_incomeE +
                            perc_povE + perc_unempE,
                          re = ~GEOID,
                          censor_point = 9,
                          data = map_data_20_24,
                          car_parts = cars_24,
                          family = poisson(),
                          # Setting chains and cores to 4 for parallelization
                          chains = 4,
                          cores = 4,
                          iter = 2000,
                          quiet = TRUE)

# Get predictions
pred_map_data_adj_15_19 <- cbind(map_data_15_19, fitted(fit_adj_15_19))
pred_map_data_adj_20_24 <- cbind(map_data_20_24, fitted(fit_adj_20_24))

# Predicted map
adj_max_limit <- max(
  c(pred_map_data_adj_15_19$mean, pred_map_data_adj_20_24$mean)*100000
)

pred_map(pred_map_data_adj_15_19, mid_states19, adj_max_limit, "2015-2019")
pred_map(pred_map_data_adj_20_24, mid_states24, adj_max_limit, "2020-2024")

# Residuals map
resid_map(pred_map_data_adj_15_19, mid_states19)
resid_map(pred_map_data_adj_20_24, mid_states24)

# Observed vs. predicted figure
obs_v_pred_fig(pred_map_data_adj_15_19)
obs_v_pred_fig(pred_map_data_adj_20_24)

# Residuals vs. population
resid_v_pop_fig(pred_map_data_adj_15_19)
resid_v_pop_fig(pred_map_data_adj_20_24)

# View counties with the highest residuals
# view_top_resid(pred_map_data_adj_15_19)
# view_top_resid(pred_map_data_adj_20_24)

# Compare residuals across model fits
summary_resid(pred_map_data_15_19)
summary_resid(pred_map_data_re_15_19)
summary_resid(pred_map_data_adj_15_19)

summary_resid(pred_map_data_20_24)
summary_resid(pred_map_data_re_20_24)
summary_resid(pred_map_data_adj_20_24)


#### Clustering ####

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

moran.plot(x = pred_map_data_15_19$mean, 
           listw = weights19, 
           labels = pred_map_data_15_19$NAME, 
           ylab = "Spatially-lagged mean crude rate")
moran.plot(x = pred_map_data_20_24$mean, 
           listw = weights24, 
           labels = pred_map_data_20_24$NAME, 
           ylab = "Spatially-lagged mean crude rate")


# Local Moran's I gives a clustering value for each county
l_moran_i_15_19 <- localmoran(pred_map_data_15_19$mean, weights19)
l_moran_i_20_24 <- localmoran(pred_map_data_20_24$mean, weights24)

# LISA Analysis - following: 
# https://mkram01.github.io/EPI563-SpatialEPI/spatial-structure-and-clustering-i-morans-i-and-lisa.html
#
# Another resource:
# https://rpubs.com/Jqedwards/808832

# Generate results
results_15_19 <- prep_lisa(pred_map_data_15_19, weights24, l_moran_i_15_19)
results_20_24 <- prep_lisa(pred_map_data_20_24, weights24, l_moran_i_20_24) 

# LISA analysis figures
lisa_map(results_15_19, mid_states19, "2015-2019")
lisa_map(results_20_24, mid_states24, "2020-2024")


#### Save Results ####

# Overall results
saveRDS(results_15_19, here(data_path, "results_15_19.rds"))
saveRDS(results_20_24, here(data_path, "results_20_24.rds"))

# Global Moran's I
saveRDS(g_moran_i_15_19, here(data_path, "g_moran_i_15_19.rds"))
saveRDS(g_moran_i_20_24, here(data_path, "g_moran_i_20_24.rds"))

