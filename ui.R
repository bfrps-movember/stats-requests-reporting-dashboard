#' @title User interface for Stats Requests Dashboard
#' @description Simple dashboard showing stats requests over time

# Bootstrap theme
app_theme <- function() {
  bs_theme(
    preset = "lux",
    base_font = font_google("Overpass"),
    font_scale = 0.9,
    primary = "black",
    success = "#00a65a",
    info = "#00c0ef",
    warning = "#f39c12",
    danger = "#dd4b39"
  )
}

# Application header
app_header <- function() {
  div(
    class = "d-flex align-items-center gap-4",
    style = "min-height: 100px;",
    tags$img(
      src = "images/Movember_Iconic_Mo_Black.png",
      height = "80px",
      alt = "Movember Logo"
    ),
    h2("Stats Requests", class = "fs-1 fw-light text-uppercase mb-0")
  )
}

# Sidebar with year filter
app_sidebar <- function() {
  sidebar(
    width = 280,
    
    div(class = "sidebar-header fw-bold mb-3", "Filters"),
    
    # Year filter
    div(
      checkboxGroupInput(
        "year_filter",
        "Select Year(s):",
        choices = c("2026", "2025", "2024", "2023", "2022", "2021", "2020"),
        selected = c("2026", "2025"),
        width = "100%"
      )
    ),
    
    # Show average line checkbox
    div(
      class = "mt-3",
      checkboxInput(
        "show_average",
        "Show average across all years",
        value = TRUE
      )
    )
  )
}

# Navigation tabs
app_nav_tabs <- function() {
  navset_pill(
    id = "nav_tabs",
    
    nav_panel(
      title = "Trend",
      icon = icon("chart-column"),
      
      div(
        class = "px-4 py-4",
        
        # Main chart
        plotly::plotlyOutput("requests_chart", height = "500px")
      )
    ),
    
    nav_panel(
      title = "Asana Tickets List",
      icon = icon("tasks"),
      
      div(
        class = "px-4 py-4",
        AsanaUI("asana")
      )
    ),
    
    nav_panel(
      title = "FAQ",
      icon = icon("question-circle"),
      
      div(
        class = "px-4 py-4",
        FAQUI("faq")
      )
    )
  )
}

# UI Composition
ui <- page_fluid(
  
  theme = app_theme(),
  title = "Stats Requests",
  
  # Add favicon and custom styling
  tags$head(
    tags$link(rel = "icon", type = "image/x-icon", href = "images/favicon/favicon.ico"),
    tags$link(rel = "apple-touch-icon", href = "images/favicon/apple-touch-icon.png"),
    tags$style(HTML("
      .sidebar-header {
        font-size: 0.95rem;
        color: #333;
        margin-bottom: 1.5rem;
        border-bottom: 1px solid #ddd;
        padding-bottom: 0.75rem;
      }
      
      .nav-link {
        text-transform: uppercase;
        font-weight: 500;
        font-size: 0.85rem;
      }
      
      .helpText {
        font-size: 0.85rem;
        color: #666;
        margin-top: 0.5rem;
      }
    "))
  ),
  
  app_header(),
  
  layout_sidebar(
    sidebar = app_sidebar(),
    app_nav_tabs()
  )
)