#' @title FAQ Module with Zotero Integration
#' @description FAQ module using explicit bslib::accordion() function with Zotero-based references

#' UI function for the FAQ module
#'
#' @param id Character string. The module's namespace identifier
#' @return A Shiny UI element containing the FAQ interface
#' @export
FAQUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    # Include external CSS file
    includeCSS("www/css/FAQ_style.css"),
    
    # Page header
    div(class = "text-center mb-4", style = "margin-top: 10px;", h2("FAQ")),
    
    # Search and filters container
    div(
      class = "mb-4",
      textInput(ns("search"), "Search Stats Requests:", 
                placeholder = "Enter keywords...", width = "100%"),
      
      fluidRow(
        column(4, selectInput(ns("location_filter"), "Location:", 
                              choices = c("All"), selected = "All")),
        column(4, selectInput(ns("cause_filter"), "Cause Area:", 
                              choices = c("All"), selected = "All"))
      )
    ),
    
    # Results count and FAQ accordion
    textOutput(ns("count")),
    div(class = "mb-3"),
    uiOutput(ns("faq_accordion"))
  )
}

#' Server function for the FAQ module
#'
#' @param id Character string. The module's namespace identifier
#' @param faq_data Reactive. Stats Requests dataset
#' @param zotero_bib RefManageR bibliography object (loaded from global.R)
#' @export
FAQServer <- function(id, faq_data, zotero_bib = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- NS(id)
    
    # Get unique values for filter options based on actual data
    location_choices <- reactive({
      data <- faq_data()
      unique_locations <- sort(unique(data$location[!is.na(data$location) & data$location != ""]))
      c("All", unique_locations)
    })
    
    cause_area_choices <- reactive({
      data <- faq_data()
      unique_causes <- sort(unique(data$cause_area[!is.na(data$cause_area) & data$cause_area != ""]))
      c("All", unique_causes)
    })
    
    # Update filter choices when data changes
    observe({
      updateSelectInput(session, "location_filter", choices = location_choices())
      updateSelectInput(session, "cause_filter", choices = cause_area_choices())
    })
    
    # Apply filters and search
    filtered_faqs <- reactive({
      data <- faq_data()
      
      # Location filter
      if (!is.null(input$location_filter) && input$location_filter != "All") {
        data <- data[data$location == input$location_filter, ]
      }
      
      # Cause area filter
      if (!is.null(input$cause_filter) && input$cause_filter != "All") {
        data <- data[data$cause_area == input$cause_filter, ]
      }
      
      # Search filter
      if (!is.null(input$search) && input$search != "") {
        search_terms <- tolower(input$search)
        data <- data[grepl(search_terms, tolower(data$question)) | 
                       grepl(search_terms, tolower(data$answer)), ]
      }
      
      # Sort by date (newest first)
      data[order(as.Date(data$date_added, format = "%Y-%m-%d"), decreasing = TRUE), ]
    })
    
    # Results count
    output$count <- renderText({
      paste(nrow(filtered_faqs()), "FAQ(s) found")
    })
    
    # Helper function to check if value is valid (updated to match other modules)
    is_valid <- function(value) {
      !is_missing(value)
    }
    
    # Create metadata section with consistent styling
    create_metadata <- function(row) {
      items <- list()
      
      if (is_valid(row$location)) {
        items <- append(items, list(div(class = "metadata-item",
                                        span("Location:", class = "metadata-label"),
                                        span(row$location, class = "metadata-badge"))))
      }
      
      if (is_valid(row$cause_area)) {
        items <- append(items, list(div(class = "metadata-item",
                                        span("Cause Area:", class = "metadata-label"),
                                        span(row$cause_area, class = "metadata-badge"))))
      }
      
      if (length(items) > 0) div(class = "faq-metadata", items) else NULL
    }
    
    # Create read more link section
    create_read_more_link <- function(row) {
      read_more_url <- get_value_from_row(row, "read_more_link")
      
      if (is_valid(read_more_url)) {
        return(
          div(
            class = "read-more-section mt-3",
            tags$a(
              href = read_more_url,
              target = "_blank",
              class = "btn btn-outline-primary btn-sm",
              bsicons::bs_icon("arrow-up-right-square"),
              " Read Full Analysis",
              style = "text-decoration: none;"
            )
          )
        )
      }
      
      return(NULL)
    }
    
    # Create reference section using the standardized system
    create_faq_reference <- function(row) {
      # Check if we have source information
      if (!is_valid(row$source) && !is_valid(get_value_from_row(row, "zotero_key"))) {
        return(NULL)
      }
      
      # Prepare data frame in the format expected by make_zotero_reference
      reference_data <- data.frame(
        data_source = if(is_valid(row$source)) row$source else NA,
        data_source_url = if(is_valid(row$source_url)) row$source_url else NA,
        dataset_name = if(is_valid(get_value_from_row(row, "dataset_name"))) get_value_from_row(row, "dataset_name") else NA,
        zotero_key = if(is_valid(get_value_from_row(row, "zotero_key"))) get_value_from_row(row, "zotero_key") else NA,
        accessed_date = if(is_valid(get_value_from_row(row, "accessed_date"))) get_value_from_row(row, "accessed_date") else NA,
        stringsAsFactors = FALSE
      )
      
      # Use the standardized reference creation function
      reference_html <- make_zotero_reference(reference_data, "zotero_key", zotero_bib)
      
      if (!is.null(reference_html)) {
        return(div(class = "faq-reference mt-2", reference_html))
      }
      
      return(NULL)
    }
    
    # Helper function to safely get values from single row
    get_value_from_row <- function(row, column) {
      if (column %in% names(row)) {
        value <- row[[column]]
        if (is.null(value) || length(value) == 0 || is.na(value) || 
            (is.character(value) && (value == "" || value == "NA"))) {
          return(NA_character_)
        }
        return(as.character(value)[1])
      }
      return(NA_character_)
    }
    
    # Create accordion title with date
    create_title <- function(question, date_added) {
      if (is_valid(date_added)) {
        # Try to parse the date safely (expecting YYYY-MM-DD format)
        tryCatch({
          parsed_date <- as.Date(date_added, format = "%Y-%m-%d")
          if (!is.na(parsed_date)) {
            # Format as DD/MM/YYYY for display
            formatted_date <- format(parsed_date, "%d/%m/%Y")
            HTML(paste0('<span class="faq-date">', formatted_date, '</span> - ', question))
          } else {
            question
          }
        }, error = function(e) {
          # If date parsing fails, just return the question without date
          question
        })
      } else {
        question
      }
    }
    
    # Generate accordion with integrated Zotero references
    output$faq_accordion <- renderUI({
      data <- filtered_faqs()
      
      if (nrow(data) == 0) {
        return(div(class = "alert alert-info", 
                   "No Stats Requests match your current search criteria."))
      }
      
      # Create accordion panels
      panels <- lapply(1:nrow(data), function(i) {
        row <- data[i, ]
        
        # Build content components
        content_parts <- list()
        
        # Add metadata if available
        metadata <- create_metadata(row)
        if (!is.null(metadata)) {
          content_parts <- append(content_parts, list(metadata))
        }
        
        # Add answer
        content_parts <- append(content_parts, list(
          div(class = "mt-3", p(row$answer))
        ))
        
        # Add read more link if available
        read_more_link <- create_read_more_link(row)
        if (!is.null(read_more_link)) {
          content_parts <- append(content_parts, list(read_more_link))
        }
        
        # Add standardized reference using Zotero system
        reference <- create_faq_reference(row)
        if (!is.null(reference)) {
          content_parts <- append(content_parts, list(reference))
        }
        
        # Create accordion panel
        bslib::accordion_panel(
          title = create_title(row$question, row$date_added),
          value = paste0("panel_", i),
          # Use tagList to properly combine content
          do.call(tagList, content_parts)
        )
      })
      
      # Create the accordion with correct syntax
      bslib::accordion(
        !!!panels,  # Use !!! to splice the list of panels
        id = ns("faq_accordion_widget"),
        multiple = TRUE
      )
    })
  })
}