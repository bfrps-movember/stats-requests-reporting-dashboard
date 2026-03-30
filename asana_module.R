#' @title Asana Requests Module
#' @description Module for displaying Asana stats requests in accordion format

#' UI function for the Asana module
#'
#' @param id Character string. The module's namespace identifier
#' @return A Shiny UI element containing the Asana requests interface
#' @export
AsanaUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    # Search and filters
    div(
      class = "mb-4",
      textInput(
        ns("search"),
        "Search Requests:",
        placeholder = "Enter keywords...",
        width = "100%"
      ),
      
      fluidRow(
        column(4, selectInput(ns("priority"), "Priority:", 
                              choices = c("All"), selected = "All")),
        column(4, selectInput(ns("stage"), "Stage:", 
                              choices = c("All"), selected = "All")),
        column(4, selectInput(ns("assignee"), "Assignee:", 
                              choices = c("All"), selected = "All"))
      )
    ),
    
    # Results count and accordion
    textOutput(ns("count")),
    div(class = "mb-3"),
    uiOutput(ns("accordion"))
  )
}

#' Server function for the Asana module
#'
#' @param id Character string. The module's namespace identifier
#' @param asana_data Reactive. Asana requests dataset
#' @export
AsanaServer <- function(id, asana_data) {
  moduleServer(id, function(input, output, session) {
    ns <- NS(id)
    
    # Get unique filter values
    priority_choices <- reactive({
      data <- asana_data()
      unique_priorities <- sort(unique(data$`Priority (by requester)`[!is.na(data$`Priority (by requester)`) & data$`Priority (by requester)` != ""]))
      c("All", unique_priorities)
    })
    
    stage_choices <- reactive({
      data <- asana_data()
      unique_stages <- sort(unique(data$Stage[!is.na(data$Stage) & data$Stage != ""]))
      c("All", unique_stages)
    })
    
    assignee_choices <- reactive({
      data <- asana_data()
      unique_assignees <- sort(unique(data$Assignee[!is.na(data$Assignee) & data$Assignee != ""]))
      c("All", unique_assignees)
    })
    
    # Update filter choices
    observe({
      updateSelectInput(session, "priority", choices = priority_choices())
      updateSelectInput(session, "stage", choices = stage_choices())
      updateSelectInput(session, "assignee", choices = assignee_choices())
    })
    
    # Filter data
    filtered_data <- reactive({
      data <- asana_data()
      
      # Priority filter
      if (!is.null(input$priority) && input$priority != "All") {
        data <- data[data$`Priority (by requester)` == input$priority, ]
      }
      
      # Stage filter
      if (!is.null(input$stage) && input$stage != "All") {
        data <- data[data$Stage == input$stage, ]
      }
      
      # Assignee filter
      if (!is.null(input$assignee) && input$assignee != "All") {
        data <- data[data$Assignee == input$assignee, ]
      }
      
      # Search filter
      if (!is.null(input$search) && input$search != "") {
        search_terms <- tolower(input$search)
        data <- data[grepl(search_terms, tolower(data$Name)) | 
                       grepl(search_terms, tolower(data$Notes)), ]
      }
      
      # Sort by date (newest first)
      data[order(data$created_date, decreasing = TRUE), ]
    })
    
    # Results count
    output$count <- renderText({
      paste(nrow(filtered_data()), "request(s) found")
    })
    
    # Generate accordion
    output$accordion <- renderUI({
      data <- filtered_data()
      
      if (nrow(data) == 0) {
        return(div(class = "alert alert-info", 
                   "No stats requests match your current search criteria."))
      }
      
      # Create accordion panels
      panels <- lapply(1:nrow(data), function(i) {
        row <- data[i, ]
        
        # Build content
        content_parts <- list()
        
        # Add metadata
        metadata_items <- list()
        
        if (!is.na(row$Priority) && row$Priority != "") {
          metadata_items <- append(metadata_items, list(div(class = "metadata-item",
                                                            span("Priority:", class = "metadata-label"),
                                                            span(row$Priority, class = "metadata-badge"))))
        }
        
        if (!is.na(row$Stage) && row$Stage != "") {
          metadata_items <- append(metadata_items, list(div(class = "metadata-item",
                                                            span("Stage:", class = "metadata-label"),
                                                            span(row$Stage, class = "metadata-badge"))))
        }
        
        if (!is.na(row$Assignee) && row$Assignee != "") {
          metadata_items <- append(metadata_items, list(div(class = "metadata-item",
                                                            span("Assignee:", class = "metadata-label"),
                                                            span(row$Assignee, class = "metadata-badge"))))
        }
        
        if (length(metadata_items) > 0) {
          content_parts <- append(content_parts, list(div(class = "faq-metadata", metadata_items)))
        }
        
        # Add notes
        if (!is.na(row$Notes) && row$Notes != "") {
          content_parts <- append(content_parts, list(
            div(class = "mt-3", p(row$Notes))
          ))
        }
        
        # Add Asana task link
        if (!is.na(row$`Task ID`) && row$`Task ID` != "") {
          asana_url <- paste0(
            "https://app.asana.com/1/15162718842316/project/1195285021249082/task/",
            row$`Task ID`
          )
          
          content_parts <- append(content_parts, list(
            div(
              class = "read-more-section mt-3",
              tags$a(
                href = asana_url,
                target = "_blank",
                class = "btn btn-outline-primary btn-sm",
                bsicons::bs_icon("arrow-up-right-square"),
                " View in Asana",
                style = "text-decoration: none;"
              )
            )
          ))
        }
        
        # Create accordion title with date
        title_text <- row$Name
        if (!is.na(row$created_date)) {
          formatted_date <- format(row$created_date, "%d/%m/%Y")
          title_text <- HTML(paste0('<span class="faq-date">', formatted_date, '</span> - ', title_text))
        }
        
        # Create accordion panel
        bslib::accordion_panel(
          title = title_text,
          value = paste0("panel_", i),
          do.call(tagList, content_parts)
        )
      })
      
      # Create the accordion
      bslib::accordion(
        !!!panels,
        id = ns("accordion_widget"),
        multiple = TRUE
      )
    })
  })
}