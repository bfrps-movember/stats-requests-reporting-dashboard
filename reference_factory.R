#' @title Reference Management System with Zotero Integration
#' @description Handles creation of references, citations, and popovers for data sources

# Core Reference Functions -----------------------------------------

#' Get formatted reference text (reusable core logic)
#' @param data Data frame containing citation information
#' @param zotero_key_column Character: column name containing Zotero keys
#' @param zotero_bib RefManageR bibliography object
#' @param format Character: "short", "full", or "full_with_access"
#' @return Character string with formatted reference
get_reference_text <- function(data, zotero_key_column = "zotero_key", zotero_bib, format = "short") {
  
  # Safely check if zotero_bib is a function (reactive) and call it
  zotero_bib_obj <- if (is.function(zotero_bib)) zotero_bib() else zotero_bib
  
  # Get accessed date from data
  accessed_date <- get_value(data, "accessed_date")
  formatted_accessed_date <- if (!is_missing(accessed_date)) {
    format_date(accessed_date)
  } else {
    format(Sys.Date(), "%d/%m/%Y")
  }
  
  # Check if bibliography is provided and get Zotero key
  zotero_key <- get_value(data, zotero_key_column)
  if (is.null(zotero_bib_obj) || is_missing(zotero_key)) {
    return(get_fallback_reference_text(data, formatted_accessed_date, format))
  }
  
  # Find the reference in the bibliography
  bib_entry <- tryCatch({
    zotero_bib_obj[zotero_key]
  }, error = function(e) {
    return(NULL)
  })
  
  if (is.null(bib_entry) || length(bib_entry) == 0) {
    return(get_fallback_reference_text(data, formatted_accessed_date, format))
  }
  
  # Get short and full references
  bib_entry_single <- bib_entry[[1]]
  author <- extract_author(bib_entry_single)
  year <- extract_year(bib_entry_single)
  
  short_ref <- paste0("Source: ", author, " ", year)
  full_ref <- format_reference(bib_entry_single)
  full_ref_with_access <- paste0(full_ref, " [Accessed: ", formatted_accessed_date, "]")
  
  # Return based on format requested
  switch(format,
         "short" = as.character(short_ref)[1],
         "full" = as.character(full_ref)[1],
         "full_with_access" = as.character(full_ref_with_access)[1],
         as.character(short_ref)[1]  # default
  )
}

#' Get fallback reference text when Zotero lookup fails
#' @param data Data frame with fallback reference information
#' @param formatted_accessed_date Character: formatted access date
#' @param format Character: "short", "full", or "full_with_access"
#' @return Character string with formatted reference
get_fallback_reference_text <- function(data, formatted_accessed_date, format = "short") {
  source_name <- get_value(data, "data_source")
  source_url <- get_value(data, "data_source_url")
  dataset_name <- get_value(data, "dataset_name")
  
  if (is_missing(source_name)) {
    return("Source: Not available")
  }
  
  short_ref <- paste0("Source: ", as.character(source_name)[1])
  
  if (format == "short") {
    return(short_ref)
  }
  
  # Build full reference parts
  full_ref_parts <- c()
  
  if (!is_missing(source_name)) {
    full_ref_parts <- c(full_ref_parts, paste0("Source: ", as.character(source_name)[1]))
  }
  
  if (!is_missing(dataset_name)) {
    full_ref_parts <- c(full_ref_parts, paste0("Dataset: ", as.character(dataset_name)[1]))
  }
  
  if (!is_missing(formatted_accessed_date)) {
    full_ref_parts <- c(full_ref_parts, paste0("Accessed: ", as.character(formatted_accessed_date)[1]))
  }
  
  if (!is_missing(source_url)) {
    if (format == "full_with_access") {
      # For HTML contexts (leaflet popups) - use clickable links
      clickable_url <- paste0('<a href="', as.character(source_url)[1], '" target="_blank" rel="noopener noreferrer">', as.character(source_url)[1], '</a>')
      full_ref_parts <- c(full_ref_parts, paste0("URL: ", clickable_url))
      # Use <br/> for HTML contexts
      return(paste(full_ref_parts, collapse = "<br/>"))
    } else {
      # For plain text contexts (plotly tooltips) - break long URLs
      url_text <- as.character(source_url)[1]
      # Break long URLs at reasonable points
      if (nchar(url_text) > 50) {
        # Find good break points (after / or ?)
        break_points <- gregexpr("[/\\?]", url_text)[[1]]
        if (length(break_points) > 1 && break_points[1] != -1) {
          # Find a break point around the middle
          mid_point <- nchar(url_text) / 2
          best_break <- break_points[which.min(abs(break_points - mid_point))]
          if (best_break > 20 && best_break < nchar(url_text) - 10) {
            url_text <- paste0(substr(url_text, 1, best_break), "<br>", substr(url_text, best_break + 1, nchar(url_text)))
          }
        }
      }
      full_ref_parts <- c(full_ref_parts, paste0("URL: ", url_text))
      # Use <br> for plotly tooltips
      return(paste(full_ref_parts, collapse = "<br>"))
    }
  }
  
  # Default return for cases without URL
  separator <- if (format == "full_with_access") "<br/>" else "<br>"
  return(paste(full_ref_parts, collapse = separator))
}


# Main Reference Creation Functions ---------------------------------------

#' Create Zotero-based reference with clickable info icon popover
#' @param data Data frame containing citation information
#' @param zotero_key_column Character: column name containing Zotero keys
#' @param zotero_bib RefManageR bibliography object (loaded from global.R)
#' @return HTML div with short reference and clickable popover for full reference
make_zotero_reference <- function(data, zotero_key_column = "zotero_key", zotero_bib) {
  
  # Check if zotero_key exists and is not missing
  zotero_key <- get_value(data, zotero_key_column)
  
  if (is_missing(zotero_key)) {
    # Return error message if zotero_key is not available
    return(tags$span(
      "⚠️ Zotero key not available",
      class = "text-muted",
      style = "font-size: 0.7rem;"
    ))
  }
  
  # Check if zotero_bib is provided
  zotero_bib_obj <- if (is.function(zotero_bib)) zotero_bib() else zotero_bib
  
  if (is.null(zotero_bib_obj)) {
    return(tags$span(
      "⚠️ Bibliography not loaded",
      class = "text-muted",
      style = "font-size: 0.7rem;"
    ))
  }
  
  # Try to find the reference in the bibliography
  bib_entry <- tryCatch({
    zotero_bib_obj[zotero_key]
  }, error = function(e) {
    return(NULL)
  })
  
  if (is.null(bib_entry) || length(bib_entry) == 0) {
    # Return error message if zotero_key not found in references.bib
    return(tags$span(
      paste0("⚠️ Zotero key '", zotero_key, "' not in references.bib"),
      class = "text-muted",
      style = "font-size: 0.7rem;"
    ))
  }
  
  # Get the short reference text using the reusable function
  short_ref_text <- get_reference_text(data, zotero_key_column, zotero_bib, "short")
  
  # Get the full reference text for the popover
  full_ref_text <- get_reference_text(data, zotero_key_column, zotero_bib, "full_with_access")
  
  # Create the short reference text
  short_ref_display <- tags$span(
    short_ref_text,
    class = "text-body me-2 fw-normal",
    style = "font-size: 0.7rem;"
  )
  
  # Create the popover icon with full reference
  popover_icon <- tryCatch({
    bslib::popover(
      tags$span(
        bsicons::bs_icon("info-circle"),
        class = "fd-5"
      ),
      HTML(full_ref_text),
      title = "Full Reference",
      placement = "right",
      options = list(
        html = TRUE,
        trigger = "click" 
      )
    )
  }, error = function(e) {
    tags$span(
      bsicons::bs_icon("info-circle"),
      class = "fd-5"
    )
  })
  
  return(tags$div(
    class = "d-flex align-items-center",
    short_ref_display, 
    popover_icon
  ))
}

#' Fallback reference with popover when Zotero lookup fails
#' @param data Data frame with fallback reference information
#' @param formatted_accessed_date Character: formatted access date
#' @return HTML div with fallback reference and popover
fallback_reference_with_popover <- function(data, formatted_accessed_date) {
  # Get the short and full reference text using the new core functions
  short_ref_text <- get_fallback_reference_text(data, formatted_accessed_date, "short")
  full_ref_text <- get_fallback_reference_text(data, formatted_accessed_date, "full_with_access")
  
  # Create the short reference text with Bootstrap utilities
  short_ref_display <- tags$span(
    short_ref_text,
    class = "text-body me-2 fw-normal",
    style = "font-size: 0.7rem;"
  )
  
  # Only create popover if we have meaningful reference content
  if (short_ref_text == "Source: Not available" || full_ref_text == "Source: Not available") {
    return(short_ref_display)
  }
  
  # Create the popover with error handling
  popover_icon <- tryCatch({
    bslib::popover(
      tags$span(
        bsicons::bs_icon("info-circle"),
        class = "fd-5"
      ),
      HTML(full_ref_text),
      title = "Full Reference",
      placement = "right",
      options = list(
        html = TRUE,
        trigger = "click"
      )
    )
  }, error = function(e) {
    tags$span(
      bsicons::bs_icon("info-circle"),
      class = "fd-5"
    )
  })
  
  return(tags$div(
    class = "d-flex align-items-center",
    short_ref_display, 
    popover_icon
  ))
}

# Bibliography Entry Processing Functions ---------------------------------

#' Safely extract a field from a Zotero bibliography entry
#' @param entry A RefManageR bibliography entry
#' @param field_name The name of the field to extract (e.g., "title", "publisher", "url")
#' @return The value of the field, or NA if the field does not exist
get_zotero_field <- function(entry, field_name) {
  if (field_name %in% names(entry)) {
    result <- as.character(entry[[field_name]])[1]
    if (is.na(result)) return(NA_character_)
    return(clean_latex(result))
  } else {
    return(NA_character_)
  }
}

extract_author <- function(entry) {
  # Try author field first
  if (!is.null(entry$author)) {
    # Convert to character and clean
    author_str <- as.character(entry$author)[1]
    
    # If it's not empty after conversion
    if (!is.na(author_str) && nchar(author_str) > 0) {
      # Clean LaTeX and braces
      author_str <- clean_latex(author_str)
      author_str <- gsub("^\\{+|\\}+$", "", author_str)
      author_str <- gsub("\\{|\\}", "", author_str)  # Remove all braces
      
      # Truncate if too long
      if (nchar(author_str) > 50) {
        author_str <- paste0(substr(author_str, 1, 47), "...")
      }
      return(author_str)
    }
  }
  
  # Try organization field
  if (!is.null(entry$organization)) {
    org_str <- as.character(entry$organization)[1]
    org_str <- clean_latex(org_str)
    org_str <- gsub("\\{|\\}", "", org_str)
    if (nchar(org_str) > 50) {
      org_str <- paste0(substr(org_str, 1, 47), "...")
    }
    return(org_str)
  }
  
  # Fallback to title (first few words)
  if (!is.null(entry$title)) {
    title_str <- as.character(entry$title)[1]
    title_str <- clean_latex(title_str)
    title_str <- gsub("\\{|\\}", "", title_str)
    words <- strsplit(title_str, " ")[[1]]
    result <- paste(words[1:min(3, length(words))], collapse = " ")
    return(as.character(result)[1])
  }
  
  return("Unknown Author")
}

#' Extract year from bibliography entry
#' @param entry A RefManageR bibliography entry
#' @return Character string with year
extract_year <- function(entry) {
  if (!is.null(entry$year)) {
    return(as.character(entry$year)[1])
  }
  if (!is.null(entry$date)) {
    date_str <- as.character(entry$date)[1]
    year_match <- regexpr("\\b\\d{4}\\b", date_str)
    if (year_match > 0) {
      extracted_year <- substr(date_str, year_match, year_match + 3)
      return(as.character(extracted_year)[1])
    }
  }
  return("n.d.")
}

format_reference <- function(entry) {
  # Get the base formatted reference
  formatted <- format(entry, style = "text")
  return(as.character(formatted)[1])
}

# Date Formatting Functions -----------------------------------------------

#' Format date string
#' @param date_string Character string representing date
#' @return Formatted date string
format_date <- function(date_string) {
  if (is_missing(date_string)) {
    return(format(Sys.Date(), "%d/%m/%Y"))
  }
  
  # Ensure single character string
  date_string <- as.character(date_string)[1]
  
  tryCatch({
    if (grepl("^\\d{2}/\\d{2}/\\d{4}$", date_string)) {
      return(date_string)
    } else if (grepl("^\\d{4}-\\d{2}-\\d{2}$", date_string)) {
      date_obj <- as.Date(date_string)
      return(format(date_obj, "%d/%m/%Y"))
    } else {
      date_obj <- as.Date(date_string)
      return(format(date_obj, "%d/%m/%Y"))
    }
  }, error = function(e) {
    return(format(Sys.Date(), "%d/%m/%Y"))
  })
}

# Utility Functions  ---------------------

# Get value as character (for text fields)
get_value <- function(data, column, row = 1) {
  if (nrow(data) < row || !column %in% names(data)) return(NA_character_)
  value <- data[[column]][row]
  if (is.null(value) || length(value) == 0) return(NA_character_)
  
  # Ensure we return a single character string
  result <- as.character(value)[1]
  if (is.na(result)) return(NA_character_)
  
  return(result)
}

is_missing <- function(value) {
  is.null(value) || length(value) == 0 || is.na(value) ||
    (is.character(value) && (value == "" || value == "NA"))
}

#' Clean LaTeX formatting and special characters from text
#' @param text Character string that may contain LaTeX commands
#' @return Cleaned character string
clean_latex <- function(text) {
  if (is.null(text) || is.na(text) || length(text) == 0) {
    return(text)
  }
  
  text <- as.character(text)[1]
  
  # Remove common LaTeX commands
  text <- gsub("\\\\textbar", "|", text)
  text <- gsub("\\\\&", "&", text)
  text <- gsub("\\\\%", "%", text)
  text <- gsub("\\\\$", "$", text)
  text <- gsub("\\\\_", "_", text)
  text <- gsub("\\\\#", "#", text)
  
  # Remove LaTeX formatting commands (but keep content)
  text <- gsub("\\\\textit\\{([^}]+)\\}", "\\1", text)
  text <- gsub("\\\\textbf\\{([^}]+)\\}", "\\1", text)
  text <- gsub("\\\\emph\\{([^}]+)\\}", "\\1", text)
  
  # Remove remaining single backslashes followed by letters (unrecognized commands)
  text <- gsub("\\\\[a-zA-Z]+", "", text)
  
  # Remove all remaining braces (including double braces for emphasis)
  text <- gsub("\\{|\\}", "", text)
  
  # Clean up multiple spaces
  text <- gsub("\\s+", " ", text)
  
  # Trim whitespace
  text <- trimws(text)
  
  return(text)
}