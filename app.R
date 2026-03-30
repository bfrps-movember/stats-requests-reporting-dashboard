#' @title Stats Requests Dashboard
#' @description Shiny application to visualize stats requests over time

source("global.R")
source("ui.R")
source("server.R")

shinyApp(ui = ui, server = server)
