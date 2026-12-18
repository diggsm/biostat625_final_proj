# app.R
#
# A Shiny app to explore the results of this analysis. NOTE: Before running this
# app, please source the final_analysis.R script to generate and save your
# analysis results.

library(shiny)
library(shinyWidgets)
library(bslib)
library(here)
library(tidyverse)
library(tigris)

# Auth
auth <- yaml::read_yaml(here("auth.yaml"))
data_path <- auth$data_path


#### Read in data ####

# Main results
results_15_19 <- readRDS(here(data_path, "results_15_19.rds"))
results_20_24 <- readRDS(here(data_path, "results_20_24.rds"))

# Global Moran's I
g_moran_15_19 <- readRDS(here(data_path, "g_moran_i_15_19.rds"))
g_moran_20_24 <- readRDS(here(data_path, "g_moran_i_20_24.rds"))

# Bind results data
results <- bind_rows(
  list(
    "2015-2019" = results_15_19, 
    "2020-2024" = results_20_24
  ),
  .id = "years"
)

# Process data
results <- results |> 
  mutate(
    mean_per_100k = mean*100000,
    metric = `Crude.Rate`
  )

# Get midwest states
mid_states24 <- states(cb = T, year = 2024) |> 
  filter(NAME %in% unique(results$State))
mid_states19 <- states(cb = T, year = 2019) |> 
  filter(NAME %in% unique(results$State))


#### UI ####

ui <- page_fluid(
  page_navbar(
    title = "A Spatial Analysis of Overdose Deaths in the U.S. Midwest",
    id = "page",
    theme = bs_theme(bootswatch = "flatly", version = 5),
    tags$head(
      tags$style(HTML("
      body {
        background-color: #f4f6f9;
      }
      .sidebar { background-color: #ffffff !important;
                   color: black !important;}
    "))
    ),
    
    ##### Sidebar #####
    
    sidebar = sidebar(
      open = "always",
      width = "250px",
      title = "Inputs",
      
      conditionalPanel(
        "input.page === 'main_panel'",
        # Input: Years
        radioButtons(
          "years", 
          label = "Time Frame",
          choices = c("2015-2019", "2020-2024"), 
          selected = "2015-2019"
        ),
        # Input: Disease
        pickerInput(
          "state",
          "States",
          choices = sort(unique(results$State)),
          options = pickerOptions(
            liveSearch = TRUE,
            actionsBox = TRUE,
            deselectAllText = "Unselect All",
            selectAllText = "Select All"
          ),
          multiple = TRUE,
          selected = unique(results$State)
        ),
        # Input: Metric
        radioButtons(
          "metric", 
          label = "Metric",
          choices = c(
            "Observed Data", 
            "Predicted Data", 
            "LISA Analysis"
          ), 
          selected = "Observed Data"
        )
      )
    ),
    
    ##### Map Figure #####
    
    nav_panel(
      "Home",
      value = "main_panel",
      layout_columns(
        col_widths = c(8, 4),
        # Figure
        card(plotOutput("map_fig")),
        layout_columns(
          col_widths = c(12, 12),
          # Spatial Analysis Results Summary
          card(
            card_header("Global Moran's I for Midwest Region:"),
            htmlOutput("results")
          ),
          # Top 5 Counties Table
          card(
            card_header(
              "Top 5 Counties by Crude Overdose Death Rate (per 100,000)"
            ),
            tableOutput("tbl")
          )
        )
      )
    )
  )
)


#### Server ####

server <- function(input, output, session) {
  
  ##### Reactives ####
  
  # States selected
  states_selected <- reactive({input$state})
  mid_states_filtered <- reactive({
    mid_states() |> 
      filter(NAME %in% input$state)
  })
  
  # Years selected
  years_selected <- reactive({input$years})
  results_filtered <- reactive({
    results |> 
      filter(years == input$years)
  })
  
  # Version of midwest states
  mid_states <- reactive({
    if (input$years == "2020-2024") {
      mid_states24
    } else if (input$years == "2015-2019") {
      mid_states19
    }
  })

  # Type of metric to display
  metric_data <- reactive({
    if (input$metric == "Observed Data") {
      results_filtered()$Crude.Rate
    } else if (input$metric == "Predicted Data") {
      results_filtered()$mean_per_100k
    } else if (input$metric == "LISA Analysis") {
      results_filtered()$lm_quad
    }
  })
  
  # Max rates for color scales
  max_rate <- reactive({
    if (input$metric == "Observed Data") {
      max(results$Crude.Rate, na.rm = T)
    } else if (input$metric == "Predicted Data") {
      max(results$mean_per_100k, na.rm = T)
    } 
  })
  
  # Map Figure
  output$map_fig <- renderPlot({
    p <- results_filtered() |>
      mutate(metric = metric_data()) |> 
      filter(State %in% states_selected()) |> 
      ggplot() +
      geom_sf(
        aes(fill = metric), color = "white", size = 0.2, show.legend = T
      ) +
      geom_sf(
        data = mid_states_filtered(),
        fill = NA, color = "white", linewidth = 0.7,
        inherit.aes = F
      ) +
      theme_void() +
      labs(
        title = paste(
          "Overdose-Related Deaths by County between", 
          years_selected())
      )
    
    if (input$metric == "Observed Data") {
      p <- p +
        scale_fill_viridis_c(
          na.value = "gray",
          name = "Observed Crude \nOverdose \nDeath Rates\n(per 100,000)",
          limits = c(0, max_rate())
        )
    }
    
    if (input$metric == "Predicted Data") {
      p <- p +
        scale_fill_viridis_c(
          na.value = "gray",
          name = "Predicted Crude \nOverdose \nDeath Rates\n(per 100,000)",
          limits = c(0, max_rate())
        )
    }
    
    if (input$metric == "LISA Analysis") {
      p <- p +
        scale_fill_discrete(
          palette = c("#A61D08", "#0815A6", "#D67D78", "#787FD6", "gray75"), 
          drop = F,
          name = "LISA \nClusters"
        )
    }
    p
  })
  
  # Global Moran's I results to display
  g_moran_summary <- reactive({
    
    if (input$metric == "Observed Data") {
      "A Global Moran's I statistic was not calculated using the observed data due to high rates of data suppression."
    } else if (input$metric == "Predicted Data" & input$years == "2015-2019") {
      HTML(paste0(
        "Z Statistic: ", round(g_moran_15_19$statistic, 2), "<br>",
        "P-value: ", round(g_moran_15_19$p.value, 4)
      ))
    } else if (input$metric == "Predicted Data" & input$years == "2020-2024")  {
      HTML(paste0(
        "Z Statistic: ", round(g_moran_20_24$statistic, 2), "<br>",
        "P-value: ", round(g_moran_20_24$p.value, 4)
      ))
    } else if (input$metric == "LISA Analysis") {
      "A Global Moran's I statistic is not available for the LISA analysis data."
    }
  })
  
  # Top 5 Counties
  tbl_data <- reactive({
    tbl_interim <- results_filtered() |> 
      as_tibble() |> 
      filter(State %in% states_selected()) |> 
      mutate(State = state.abb[match(State, state.name)])
    
    if (input$metric == "Observed Data") {
      tbl_interim |> 
        arrange(desc(Crude.Rate)) |> 
        rename(`Crude Obs. Rate` = Crude.Rate) |> 
        select(State, County, `Crude Obs. Rate`) |> 
        head(5)
    } else if (input$metric == "Predicted Data") {
      tbl_interim |> 
        arrange(desc(mean_per_100k)) |> 
        rename(`Crude Pred. Rate` = mean_per_100k) |> 
        select(State, County, `Crude Pred. Rate`) |> 
        head(5)
    } else if (input$metric == "LISA Analysis") {
      tbl_interim |> 
      arrange(desc(mean_per_100k)) |> 
        rename(`Crude Pred. Rate` = mean_per_100k) |> 
        select(State, County, `Crude Pred. Rate`) |> 
        head(5)
    }
  })
  
  # Results Summary
  output$results <- renderUI({
    g_moran_summary()
  })
  
  # Table
  output$tbl <- renderTable({
    tbl_data()
  }, rownames = TRUE)
  
}

#### Run App ####

shinyApp(ui = ui, server = server)
