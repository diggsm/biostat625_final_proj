# helper_functions.R
#
# A script that contains the helper functions used in this project.

# A helper function that cleans the CDC Wonder data
clean_cdc <- function(cdc_data) {
  cdc_data <- cdc_data |> 
    mutate(
      County = County |> 
        # CDC has counties formatted as "XYZ County, ST" - remove " County, ST"
        str_remove_all(" County, .."),
      County = County |> 
        # Three county names are spelled differently in CDC data vs. tigris 
        str_replace_all("Lagrange", "LaGrange") |> 
        str_replace_all("La Porte", "LaPorte") |> 
        str_replace_all("De Kalb", "DeKalb") |> 
        # One county in SD underwent a name and GEOID change
        replace_when(
          County == "Shannon" & State == "South Dakota" ~ 
            "Oglala Lakota"
        ),
      # One county in SD underwent a name and GEOID change
      `County Code` = `County Code` |> replace_when(
        County == "Oglala Lakota" ~ 46102
      ) |> as.character(),
      # Convert "Suppressed" to NA
      across(
        .cols = Deaths:`Crude Rate`, 
        .fns = ~replace_when(.x, .x %in% c("Suppressed", "Unreliable") ~ NA)
      ),
      # Change some data columns from chr to num
      across(
        .cols = Deaths:`Crude Rate`, 
        .fns = as.numeric
      )
    )
  
  return(cdc_data)
}

# A helper function that generates a map of the observed crude overdose rates
# per 100,000 people, by county
crude_map <- function(map_data, states, years_label) {
  
  # Get max overdose rate to fix color scale
  max_limit = max(c(
    map_data_15_19$`Crude Rate`, map_data_20_24$`Crude Rate`
  ), na.rm = T)
  
  map_data |> 
    ggplot() + 
    geom_sf(aes(fill = `Crude Rate`), color = "white", linewidth = 0.2) +
    scale_fill_viridis_c(
      na.value = "gray", 
      name = "Crude Rate\nof Overdose-\nRelated Death \n(per 100,000)",
      limits = c(0, max_limit)
    ) +
    geom_sf(
      data = states,
      fill = NA, color = "white", linewidth = 0.5,
      inherit.aes = F
    ) +
    theme_void() +
    labs(title = paste("Overdose-Related Deaths by County between", years_label)) +
    theme(plot.title = element_text(hjust = 0.5))
}

# Helper function that generates a figure of the model-predicted crude overdose 
# rates per 100,000 people, by county
pred_map <- function(pred_map_data, states, max_limit, years_label) {
  pred_map_data |> 
    mutate(mean_per_100k = mean*100000) |> 
    ggplot() +
    geom_sf(aes(fill = mean_per_100k), color = "white", size = 0.2) +
    geom_sf(
      data = states, 
      fill = NA, color = "white", linewidth = 0.5, 
      inherit.aes = F
    ) +
    theme_void() +
    scale_fill_viridis_c(
      na.value = "gray", 
      name = "Model-Predicted \nCrude Rate\nof Overdose-\nRelated Death \n(per 100,000)",
      limits = c(0, max_limit)
    ) +
    labs(title = paste("Overdose-Related Deaths by County between", years_label))
}

# Helper function to generate a summary of absolute values of model residuals
# Mean corresponds to Mean Absolute Error (MAE)
summary_resid <- function(data) {
  data |> 
    mutate(model_resid_abs = abs(mean*100000 - Crude.Rate)) |> 
    pull(model_resid_abs) |> 
    summary()
}


# A helper function that generates a map of the model residuals by county
resid_map <- function(data, states_data, year_label) {
  data |> 
    mutate(model_resid = mean*100000 - Crude.Rate) |> 
    ggplot() + 
    geom_sf(aes(fill = model_resid), color = "white", linewidth = 0.2) +
    scale_fill_gradient2(
      low = "#0815A6", mid = "gray90", high = "#A61D08",
      midpoint = 0,
      na.value = "gray50",
      name = "Model\nResidual "
    ) +
    geom_sf(
      data = states_data,
      fill = NA, color = "white", linewidth = 0.5,
      inherit.aes = F
    ) +
    theme_void() +
    labs(title = year_label) +
    theme(plot.title = element_text(hjust = 0.5))
}

# A helper function to plot the observed vs model predicted overdose rates with 
# a y=x identity line
obs_v_pred_fig <- function(primary_data, ref_data, year_label) {
  
  axis_max <- max(
    primary_data$Crude.Rate, 
    ref_data$Crude.Rate, 
    primary_data$mean*100000,
    ref_data$mean*100000,
    na.rm = T)
  
  primary_data |> 
    ggplot(aes(x = Crude.Rate, y = mean*100000)) +
    geom_point(alpha = 0.4, color = "#8736D6") +
    geom_abline(color = "gray25", linetype = "dashed") +
    xlim(0, axis_max) +
    ylim(0, axis_max) +
    theme_minimal() +
    labs(
      title = year_label,
      x = "Observed Rate", y = "Model-Predicted Rate"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
}

# A helper function to plot the model residual vs. log-population
resid_v_pop_fig <- function(data, year_label) {
  data |> 
    mutate(model_resid = mean*100000 - Crude.Rate) |> 
    ggplot(aes(x = log(Population), y = model_resid, color = mean*100000)) +
    geom_point(alpha = 0.4) +
    scale_color_viridis_c(
      name = "Model-Predicted \nCrude Overdose \nRate per 100,000", 
      option = "plasma",
      direction = -1
    ) +
    geom_hline(yintercept = 0, color = "gray25", linetype = "dashed") +
    theme_minimal() +
    labs(title = year_label, x = "Log(Population)", y = "Model Residual") +
    theme(plot.title = element_text(hjust = 0.5))
}

# Helper function to view the counties with the largest model residuals
view_top_resid <- function(data) {
  data |> 
    mutate(model_resid = mean*100000 - Crude.Rate) |> 
    arrange(desc(abs(model_resid))) |> 
    select(State, County, Deaths:sd, model_resid) |> 
    View()
}

# A helper function to prep my predicted map data for LISA analysis
prep_lisa <- function(pred_map_data, weights, l_moran_i) {
  pred_map_data |> 
    mutate(
      lag = lag.listw(weights, var = pred_map_data$mean),
      lm_pv = l_moran_i[,5],
      raw_std = as.numeric(scale(mean)), # scale means standardize to mean 0, 1 SD
      lag_std = as.numeric(scale(lag)),
      lm_quad = factor(case_when(  # All of this is assigning labels based on values
        raw_std >= 0 & lag_std >= 0 & lm_pv < 0.05 ~ 'High-High',
        raw_std <= 0 & lag_std <= 0 & lm_pv < 0.05 ~ 'Low-Low',
        raw_std <= 0 & lag_std >= 0 & lm_pv < 0.05 ~ 'Low-High',
        raw_std >= 0 & lag_std <= 0 & lm_pv < 0.05 ~ 'High-Low',
        lm_pv >= 0.05 ~ 'Non-significant'),
        levels = c('High-High','Low-Low','High-Low','Low-High','Non-significant'))
    )
}

# A helper function to generate a map of the LISA results
lisa_map <- function(lisa_data, states, years_label) {
  lisa_data |> 
    ggplot() +
    geom_sf(aes(fill = lm_quad), color = "white", size = 0.2, show.legend = T) +
    geom_sf(
      data = states, 
      fill = NA, color = "white", linewidth = 0.5, 
      inherit.aes = F
    ) +
    scale_fill_discrete(
      palette = c("#A61D08", "#0815A6", "#D67D78", "#787FD6", "gray75"), 
      drop = F,
      name = "LISA \nClusters"
    ) +
    theme_void() +
    labs(title = paste("LISA Analysis of Overdose Deaths between", years_label))
}

# A helper function to generate a map of ACS variables by county
acs_map <- function(map_data, states, var, var_label, years_label) {
  
  var <- sym(var)
  
  map_data |> 
    ggplot() + 
    geom_sf(aes(fill = {{ var }}), color = "white", linewidth = 0.2) +
    geom_sf(
      data = states,
      fill = NA, color = "white", linewidth = 0.5,
      inherit.aes = F
    ) +
    scale_fill_viridis_c(name = var_label) +
    theme_void() +
    labs(title = paste(
      "ACS 5-year Estimate of", var_label, "by County,", years_label
    ))
}
