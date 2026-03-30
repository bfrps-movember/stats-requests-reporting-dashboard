#' @title Server logic for Stats Requests Dashboard
#' @description Handles data processing, year filtering, and chart generation

library(shiny)
library(tidyverse)
library(plotly)
library(lubridate)

server <- function(input, output, session) {
  
  # Read and process data
  df_raw <- reactive({
    read_csv("Stats_Requests_.csv") %>%
      mutate(
        created_date = dmy(`Created At`),
        year = year(created_date),
        month = month(created_date),
        month_name = factor(month.abb[month], levels = month.abb)
      ) %>%
      filter(!is.na(created_date))
  })
  
  # Reactive validation removed - now accepts all years
  
  # Filter data based on year selection
  df_filtered <- reactive({
    years_to_show <- as.numeric(input$year_filter)
    
    if (length(years_to_show) == 0) {
      years_to_show <- 2026
    }
    
    df_raw() %>%
      filter(year %in% years_to_show) %>%
      group_by(year, month, month_name) %>%
      summarise(count = n(), .groups = "drop") %>%
      arrange(year, month)
  })
  
  # Create the main chart
  output$requests_chart <- renderPlotly({
    
    data_plot <- df_filtered()
    
    if (nrow(data_plot) == 0) {
      plot_ly() %>%
        add_text(
          text = "No data available for selected years",
          x = 0.5, y = 0.5,
          showarrow = FALSE
        ) %>%
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        )
    } else {
      
      # Determine colors based on number of years
      # Latest year = black, others = greyscale from dark to light
      unique_years <- sort(unique(data_plot$year), decreasing = TRUE)
      
      if (length(unique_years) == 1) {
        colors <- setNames("black", unique_years[1])
      } else {
        # Create greyscale from dark to light for non-latest years
        n_grey_years <- length(unique_years) - 1
        grey_values <- colorRampPalette(c("darkgrey", "lightgrey"))(n_grey_years)
        
        color_map <- c("black", grey_values)
        colors <- setNames(color_map, as.character(unique_years))
      }
      
      # Initialize plot with height specified
      p <- plot_ly(height = 500)
      
      # Add bars for each year
      for (year_val in unique_years) {
        year_data <- data_plot %>% filter(year == year_val)
        color_val <- colors[as.character(year_val)]
        
        p <- p %>%
          add_bars(
            data = year_data,
            x = ~month_name,
            y = ~count,
            name = as.character(year_val),
            marker = list(color = color_val, line = list(color = "rgba(0,0,0,0)")),
            hovertemplate = "<b>%{x}</b><br>Requests: %{y}<extra></extra>"
          )
      }
      
      # Add average line if requested
      if (input$show_average) {
        avg_data <- df_raw() %>%
          group_by(year, month, month_name) %>%
          summarise(count = n(), .groups = "drop") %>%
          group_by(month, month_name) %>%
          summarise(avg_count = mean(count, na.rm = TRUE), .groups = "drop") %>%
          arrange(month)
        
        p <- p %>%
          add_trace(
            data = avg_data,
            x = ~month_name,
            y = ~avg_count,
            type = "scatter",
            mode = "lines+markers",
            name = "Average",
            line = list(color = "pink", width = 3),
            marker = list(color = "pink", size = 6),
            hovertemplate = "<b>%{x}</b><br>Average: %{y:.1f}<extra></extra>"
          )
      }
      
      # Apply layout
      p <- p %>%
        layout(
          barmode = "group",
          xaxis = list(
            title = list(text = "<b>Month</b>", font = list(size = 12)),
            showgrid = FALSE,
            zeroline = FALSE,
            categoryorder = "array",
            categoryarray = month.abb
          ),
          yaxis = list(
            title = list(text = "<b>Number of Stats Requests</b>", font = list(size = 12)),
            showgrid = TRUE,
            gridwidth = 1,
            gridcolor = "rgba(200, 200, 200, 0.2)",
            zeroline = FALSE
          ),
          legend = list(
            title = list(text = "<b>Year</b>"),
            orientation = "v",
            x = 1.02,
            y = 1,
            bgcolor = "rgba(255,255,255,0.8)",
            bordercolor = "#ccc",
            borderwidth = 1
          ),
          plot_bgcolor = "rgba(255,255,255,0.95)",
          paper_bgcolor = "white",
          font = list(family = "Overpass, sans-serif", size = 11),
          margin = list(r = 150)
        )
      
      p
    }
  })
  
  # Load FAQ data from stats_request.xlsx
  faq_data <- reactive({
    tryCatch({
      read_excel("stats_requests.xlsx") %>%
        mutate(
          date_added = as.Date(date_added, format = "%d/%m/%Y")
        )
    }, error = function(e) {
      # Return empty dataframe if file doesn't exist
      data.frame(
        question = character(),
        answer = character(),
        read_more_link = character(),
        location = character(),
        cause_area = character(),
        date_added = as.Date(character()),
        source = character(),
        source_url = character(),
        zotero_key = character()
      )
    })
  })
  
  # Call FAQ module server
  FAQServer("faq", faq_data = faq_data, zotero_bib = zotero_bib)
  
  # Load Asana data from Stats_Requests_.csv
  asana_data <- reactive({
    tryCatch({
      read_csv("Stats_Requests_.csv") %>%
        mutate(
          created_date = dmy(`Created At`)
        ) %>%
        filter(!is.na(created_date))
    }, error = function(e) {
      # Return empty dataframe if file doesn't exist
      data.frame(
        Name = character(),
        Notes = character(),
        Priority = character(),
        Stage = character(),
        Assignee = character(),
        created_date = as.Date(character())
      )
    })
  })
  
  # Call Asana module server
  AsanaServer("asana", asana_data = asana_data)
  
}