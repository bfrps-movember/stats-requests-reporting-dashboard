#' @title Global configuration
#' @description Load libraries and setup

library(shiny)
library(bsicons)
library(bslib)
library(tidyverse)
library(plotly)
library(lubridate)
library(glue)
library(readxl)
library(RefManageR)

# Source helper functions
source("reference_factory.R")
source("faq_module.R")
source("asana_module.R")

# Load Zotero bibliography from references.bib
zotero_bib <- ReadBib("references.bib", check = FALSE)