# TODO:
# handle sparse data better

# Set CRAN mirror
options(repos = c(CRAN = "https://cran.rstudio.com"))

library(tidyverse)
library(shiny)
library(ggplot2)
library(plotly)
library(leaflet)
library(sf)
library(zoo)
library(rnaturalearth)
library(rnaturalearthdata)
library(htmltools)
library(shinythemes)
library(corrplot)
library(dplyr)

# Load spatial world data
world <- ne_countries(scale = "medium", returnclass = "sf") %>%
  select(name, geometry)

# Load dataset
df <- read.csv("https://catalog.ourworldindata.org/explorers/who/latest/monkeypox/monkeypox.csv") %>%
  mutate(date = as.Date(date))

# Get valid country list and filter
valid_countries <- world$name
df_countries <- df %>% filter(location %in% valid_countries)

# [MODIFIED] Add complete time series per location
all_dates <- seq(min(df$date), max(df$date), by = "day")  # [ADDED]
all_locations <- unique(df_countries$location)            # [ADDED]

# [MODIFIED] Create full date-location grid to fill sparse data
df_complete <- expand.grid(date = all_dates, location = all_locations) %>%
  left_join(df_countries, by = c("date", "location")) %>%
  arrange(location, date) %>%
  group_by(location) %>%
  fill(everything(), .direction = "downup")  # [ADDED] Fill missing values from existing data

df_countries <- df_complete  # [MODIFIED] Replace original sparse df

filtered_data <- reactive({
  df_countries %>%
    filter(
      (input$location == "All" | location %in% input$location),
      date >= input$date_range[1],
      date <= input$date_range[2]
    )
})

# Choices for user to select
metric_choices <- c(
  "Total Cases" = "total_cases",
  "New Cases" = "new_cases",
  "Total Deaths" = "total_deaths",
  "New Deaths" = "new_deaths"
)

primary_metric <- input$metric
secondary_metric <- input$secondary_metric

metric_label <- names(metric_choices)[metric_choices == primary_metric]
secondary_label <- names(metric_choices)[metric_choices == secondary_metric]

# UI
ui <- fluidPage(
  theme = shinytheme("lumen"),
  titlePanel("Monkeypox Dashboard"),
  sidebarLayout(
    sidebarPanel(
      selectizeInput("location", "Choose Country:", choices = c("All Countries" = "All", unique(df_countries$location)), multiple = TRUE),
      selectInput("metric", "Choose Metric:", choices = metric_choices),
      selectInput("secondary_metric", "Compare with (optional):", choices = c("None", metric_choices)),
      sliderInput("date_range", "Select Dates:",
                  min = min(df$date), max = max(df$date),
                  value = c(min(df$date), max(df$date))),
      textOutput("date_range_text"),
      checkboxInput("trendline", "Show 7-day moving average", value = FALSE),
      downloadButton("downloadPlot", "Download Chart"),
      downloadButton("downloadData", "Download Data"),
      tags$footer(
        class = "footer",
        tags$hr(),
        p("Made with ", tags$span("Shiny", style="color:#FF6347"), " by Riley Ngo | Data from ",
          tags$a(href="https://ourworldindata.org/explorers/monkeypox", "Our World in Data"))
      )
    ),
    mainPanel(
      leafletOutput("main_map"),
      plotlyOutput("cases_plot"),
      plotOutput("correlation_matrix", height = 600),
      plotOutput("top10_plot"),
      verbatimTextOutput("debug")
      # tabPanel("Insights",
      #          fluidRow(
      #            column(12, plotOutput("correlation_matrix", height = 600))
      #          ),
      #          fluidRow(
      #            column(6, plotOutput("top10_plot")),
      #            column(6, verbatimTextOutput("debug"))
      #          )
      # )
    )
  )
)

# SERVER
server <- function(input, output) {
  output$main_map <- renderLeaflet({
    req(input$metric, input$date_range)
    
    filtered_map_data <- df_countries %>%
      filter(date >= input$date_range[1], date <= input$date_range[2]) %>%
      group_by(location) %>%
      summarize(metric_value = sum(.data[[input$metric]], na.rm = TRUE), .groups = "drop") %>%
      left_join(world, by = c("location" = "name")) %>%
      st_as_sf()
    
    pal <- colorBin(palette = "viridis", domain = filtered_map_data$metric_value, na.color = "#808080", reverse = TRUE)
    
    labels <- sprintf(
      "<strong>%s</strong><br/>%s: %g",
      filtered_map_data$location,
      names(metric_choices)[metric_choices == input$metric],
      filtered_map_data$metric_value
    ) %>% lapply(HTML)
    
    leaflet(filtered_map_data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(metric_value),
        fillOpacity = 0.7,
        color = "white",
        weight = 1,
        label = labels,
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#666",
          bringToFront = TRUE
        )
      ) %>%
      addLegend(
        pal = pal,
        values = ~metric_value,
        title = names(metric_choices)[metric_choices == input$metric],
        opacity = 0.7,
        na.label = "No data"
      )
  })
  
  output$date_range_text <- renderText({
    paste("Selected range:", input$date_range[1], "to", input$date_range[2])
  })
  
  output$downloadPlot <- downloadHandler(
    filename = function() {"plot.png"},
    content = function(file) {
      ggsave(file, plot = last_plot(), device = "png", width = 10, height = 6)
    }
  )
  
  output$downloadData <- downloadHandler(
    filename = function() {"data.csv"},
    content = function(file) {
      write.csv(filtered_data(), file)
    }
  )
  
  output$debug <- renderPrint({
    cat("Selected location:", input$location, "\n")
    filtered <- df[df$location == input$location, ]
    cat("Number of rows:", nrow(filtered), "\n")
    print(head(filtered))
  })
  output$top10_plot <- renderPlot({
    req(input$date_range, input$metric)  # Ensure inputs exist before rendering
    metric_label <- names(metric_choices)[metric_choices == input$metric]
    # Filter the data for the selected date
    top10 <- df %>%
      filter(date >= input$date_range[1], date <= input$date_range[2]) %>%
      group_by(location) %>%
      summarize(val = sum(.data[[input$metric]], na.rm = TRUE)) %>%
      arrange(desc(val)) %>%
      slice_head(n = 10)
    
    # Check if there is data for top10
    if (nrow(top10) == 0) {
      return(ggplot() + 
               annotate("text", x = 1, y = 1, label = "No data for this date", size = 6, color = "red"))
    }
    
    ggplot(top10, aes(x = reorder(location, val), y = val)) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      labs(
        title = paste("Top 10 Countries by", metric_label, "on", input$date_range),
        x = NULL,
        y = input$metric
      ) +
      theme_minimal(base_size = 14)
  })
output$correlation_matrix <- renderPlot({
    req(df)  # Ensure df is available
    
    # Select only the numeric columns for correlation
    df_clean <- df %>%
      select(all_of(metric_choices)) %>%
      drop_na() %>%
      mutate(across(everything(), as.numeric))  # Ensure all selected columns are numeric
    
    # Check if data is valid
    if (ncol(df_clean) > 1) {  # Make sure there’s more than one column to correlate
      # Compute the correlation matrix
      correlation_matrix <- cor(df_clean, use = "complete.obs")
      
      # Plot the correlation matrix
      corrplot::corrplot(correlation_matrix, method = "circle", type = "upper", tl.cex = 1.2)
    } else {
      print("Not enough numeric data to compute correlation.")
    }
})
output$cases_plot <- renderPlotly({
  req(input$metric, input$location, input$date_range)
  metric_label <- names(metric_choices)[metric_choices == input$metric]
  
    # Global aggregate
    global_data <- df_countries %>%
      filter(date >= input$date_range[1], date <= input$date_range[2]) %>%
      group_by(date) %>%
      summarize(metric_value = sum(.data[[input$metric]], na.rm = TRUE), .groups = "drop") %>%
      mutate(location = "All Countries")
  
    selected_locations <- input$location
    show_global <- "All" %in% selected_locations
  
    # Base country data
    country_data <- df_countries %>%
      filter(date >= input$date_range[1],
             date <= input$date_range[2])
  
    if (show_global) {
      # Remove "All" from the list to avoid filtering by it later
      selected_locations <- setdiff(selected_locations, "All")
      
      # If user picked "All" *and* other countries
      if (length(selected_locations) > 0) {
        country_data <- country_data %>%
          filter(location %in% selected_locations) %>%
          group_by(date, location) %>%
          summarize(metric_value = sum(.data[[input$metric]], na.rm = TRUE), .groups = "drop")
        
        plot_data <- bind_rows(country_data, global_data)
      } else {
        # Only "All" selected
        plot_data <- global_data
      }
    } else {
      # Only countries selected
      plot_data <- country_data %>%
        filter(location %in% selected_locations) %>%
        group_by(date, location) %>%
        summarize(metric_value = sum(.data[[input$metric]], na.rm = TRUE), .groups = "drop")
    }
  
    # Detect peaks
    peaks <- plot_data %>%
      group_by(location) %>%
      filter(metric_value == max(metric_value, na.rm = TRUE)) %>%
      slice(1) %>%
      ungroup() %>%
      select(location, peak_date = date, peak_value = metric_value)
  
    # Plot
    p <- ggplot(plot_data, aes(x = date, y = metric_value, color = location)) +
      geom_line() +
      geom_vline(data = peaks, aes(xintercept = as.numeric(peak_date), color = location),
                 linetype = "dashed", show.legend = FALSE) +
      geom_text(data = peaks, aes(x = peak_date, y = peak_value, label = "Peak", color = location),
                vjust = -1, hjust = -0.1, show.legend = FALSE) +
      labs(
        title = paste("Monkeypox", metric_label, "Trends"),
        x = "Date", y = metric_label
      ) +
      theme_minimal()
  
    if (input$trendline && "ma7" %in% colnames(plot_data)) {
      p <- p + geom_line(aes(y = ma7), linetype = "dotdash", size = 1)
    }
  
    if (input$secondary_metric != "None" && "secondary_value" %in% colnames(plot_data)) {
      p <- p + geom_line(aes(y = secondary_value), linetype = "dotted", size = 0.8)
    }
  
    if (nrow(plot_data) == 0) {
      return(plotly_empty() %>% layout(title = "No data available for selected filters"))
    }
  
    ggplotly(p)
  })
}

shinyApp(ui = ui, server = server)