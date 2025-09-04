#' Create Beautiful, Formatted Tables with Optional Totals
#'
#' This function creates nicely formatted tables for both HTML and LaTeX output,
#' with optional totals rows and customizable styling.
#'
#' @param data A data frame or tibble to be formatted as a table.
#' @param font_size Numeric. Font size for HTML and LaTeX output (default: 11).
#' @param font_family Character. Font family for HTML output (default: "Roboto, Arial, Helvetica, sans-serif").
#' @param condensed Logical. Whether to use condensed font (default: FALSE).
#' @param condensed_font Character. Condensed font family when condensed=TRUE (default: "Roboto Condensed, Arial Narrow, Arial, sans-serif").
#' @param add_totals Logical. Whether to add a totals row (default: FALSE).
#' @param totals_columns Character vector. Column names to include in totals 
#'   calculation. If NULL (default), all numeric columns will be totaled.
#' @param totals_label Character. Label for the totals row (default: "Total").
#' @param totals_label_column Character. Column to place the totals label in.
#'   If NULL (default), uses the first column.
#' @param format_columns Character vector. Column names to apply formatting to.
#' @param format_specs Named list. Formatting specifications for columns.
#'   Each element should be a function (e.g., scales::dollar, scales::comma).
#' @param long_table_threshold Numeric. Row count threshold above which longtable 
#'   is used instead of tabular for PDF output (default: 40). Only applies when condensed=TRUE.
#' @param table_label Character. Optional label for table numbering and cross-referencing.
#'   Only used with condensed=TRUE. Will be prefixed with "tbl:" for Quarto compatibility.
#' @param ... Additional arguments passed to \code{\link[knitr]{kable}}.
#'
#' @return For HTML output: A formatted kable object with Bootstrap styling and custom fonts.
#'   For PDF output: A markdown table that Quarto converts to PDF with proper cross-referencing support.
#'
#' @details
#' The function automatically detects the output format (HTML vs PDF) and
#' applies appropriate formatting. For HTML output, it uses Bootstrap styling
#' with striped rows and hover effects, plus custom font families and sizes.
#' For PDF output, it uses markdown format that Quarto can properly convert,
#' ensuring compatibility with Quarto's cross-referencing system and eliminating
#' "Raw LaTeX table" warnings.
#'
#' When \code{add_totals = TRUE}, the function will:
#' \itemize{
#'   \item Calculate sums for specified numeric columns
#'   \item Add a totals row at the bottom of the table
#'   \item Handle NA values by removing them from calculations
#'   \item Preserve column classes for non-numeric columns
#' }
#'
#' Font handling:
#' \itemize{
#'   \item Default HTML font: "Roboto, Arial, Helvetica, sans-serif"
#'   \item Condensed HTML font: "Roboto Condensed, Arial Narrow, Arial, sans-serif"
#'   \item PDF output: Uses markdown format with font specifications handled by Quarto
#'   \item Font size applies to table content and headers in HTML; PDF styling controlled by Quarto theme
#' }
#'
#' @examples
#' # Basic usage
#' data(mtcars)
#' nice_table(head(mtcars[, 1:4]))
#'
#' # With totals
#' nice_table(head(mtcars[, 1:4]), add_totals = TRUE)
#'
#' # Custom totals columns and label
#' nice_table(
#'   head(mtcars[, 1:4]), 
#'   add_totals = TRUE,
#'   totals_columns = c("mpg", "cyl"),
#'   totals_label = "Sum"
#' )
#'
#' # With custom styling and condensed font
#' nice_table(head(mtcars[, 1:4]), font_size = 14, condensed = TRUE, caption = "Car Data")
#'
#' # With column formatting
#' nice_table(
#'   head(mtcars[, 1:4]), 
#'   format_columns = c("mpg"),
#'   format_specs = list(mpg = scales::comma)
#' )
#'
#' @importFrom dplyr bind_rows select summarise
#' @importFrom knitr kable is_latex_output
#' @importFrom kableExtra kable_styling column_spec
#' @importFrom scales dollar comma percent
#' @export
nice_table <- function(data, 
                       font_size = 11,
                       font_family = "Roboto, Arial, Helvetica, sans-serif",
                       condensed = FALSE,
                       condensed_font = "Roboto Condensed, Arial Narrow, Arial, sans-serif",
                       add_totals = FALSE,
                       totals_columns = NULL,
                       totals_label = "Total",
                       totals_label_column = NULL,
                       format_columns = NULL,
                       format_specs = NULL,
                       long_table_threshold = 40,
                       table_label = NULL,
                       ...) {
  
  # Input validation
  if (!is.data.frame(data)) {
    stop("'data' must be a data frame or tibble", call. = FALSE)
  }
  
  if (nrow(data) == 0) {
    warning("Input data has no rows", call. = FALSE)
  }
  
  if (!is.logical(add_totals) || length(add_totals) != 1) {
    stop("'add_totals' must be a single logical value", call. = FALSE)
  }
  
  if (!is.numeric(font_size) || length(font_size) != 1 || font_size <= 0) {
    stop("'font_size' must be a positive number", call. = FALSE)
  }
  
  if (!is.character(font_family) || length(font_family) != 1) {
    stop("'font_family' must be a single character string", call. = FALSE)
  }
  
  if (!is.logical(condensed) || length(condensed) != 1) {
    stop("'condensed' must be a single logical value", call. = FALSE)
  }
  
  if (!is.character(condensed_font) || length(condensed_font) != 1) {
    stop("'condensed_font' must be a single character string", call. = FALSE)
  }
  
  # Convert any formattable columns to numeric before processing
  # This prevents issues with dplyr operations
  for (col in names(data)) {
    if (inherits(data[[col]], "formattable")) {
      data[[col]] <- as.numeric(data[[col]])
    }
  }
  
  # Auto-enable totals if totals_columns is specified
  if (!is.null(totals_columns) && !add_totals) {
    add_totals <- TRUE
  }
  
  # Calculate totals if requested
  if (add_totals) {
    
    # Determine which columns to total
    if (is.null(totals_columns)) {
      numeric_cols <- sapply(data, is.numeric)
      totals_columns <- names(data)[numeric_cols]
    }
    
    # Validate requested total columns
    totals_columns <- intersect(totals_columns, names(data))
    
    # Pick label column
    if (is.null(totals_label_column)) {
      totals_label_column <- names(data)[1]
    } else {
      # Validate that the label column exists
      if (!totals_label_column %in% names(data)) {
        warning(paste("Column", totals_label_column, "not found. Using first column instead."), call. = FALSE)
        totals_label_column <- names(data)[1]
      }
    }
    
    # Create totals row as a copy of first row
    totals <- data[1, , drop = FALSE]
    
    for (col in names(data)) {
      if (col %in% totals_columns) {
        totals[[col]] <- sum(data[[col]], na.rm = TRUE)
      } else {
        # Handle different data types properly
        if (is.factor(data[[col]])) {
          totals[[col]] <- NA
          totals[[col]] <- factor(NA, levels = levels(data[[col]]))
        } else if (is.character(data[[col]])) {
          totals[[col]] <- NA_character_
        } else if (is.logical(data[[col]])) {
          totals[[col]] <- NA
        } else {
          totals[[col]] <- NA
          class(totals[[col]]) <- class(data[[col]])
        }
      }
    }
    
    totals[[totals_label_column]] <- as.character(totals_label)
    
    # Convert label column to character for binding if needed
    if (!is.character(data[[totals_label_column]])) {
      data[[totals_label_column]] <- as.character(data[[totals_label_column]])
    }
    
    # Bind total row to data
    data <- dplyr::bind_rows(data, totals)
  }
  
  # Apply column formatting if specified
  if (!is.null(format_columns) && !is.null(format_specs)) {
    for (col in format_columns) {
      if (col %in% names(data) && col %in% names(format_specs)) {
        format_func <- format_specs[[col]]
        if (is.function(format_func)) {
          # Convert formattable objects to numeric first if needed
          if (inherits(data[[col]], "formattable")) {
            data[[col]] <- as.numeric(data[[col]])
          }
          # Apply formatting
          data[[col]] <- format_func(data[[col]])
        }
      }
    }
  }
  
  # Render based on output format
  # More comprehensive format detection
  is_latex <- knitr::is_latex_output()
  output_format <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  
  # Additional checks for HTML context
  is_html_output <- knitr::is_html_output()
  
  # Debug output (enable temporarily for troubleshooting)
  # cat("Debug - is_latex:", is_latex, "is_html:", is_html_output, "output_format:", output_format, "\n")
  
  # Use LaTeX path ONLY if we're definitely in PDF/LaTeX mode AND not in HTML mode
  if (is_latex && !is_html_output) {
    
    # PDF output - Use kableExtra to generate LaTeX, then wrap with font commands if condensed
    if (condensed) {
      # Create raw LaTeX table from scratch to avoid escaping issues
      
      # Determine if we should use longtable based on row count
      use_longtable <- nrow(data) > long_table_threshold
      
      # Get column names
      col_names <- if ("col.names" %in% names(list(...))) {
        list(...)$col.names
      } else {
        names(data)
      }
      
      # Get caption if provided
      caption_text <- if ("caption" %in% names(list(...))) {
        list(...)$caption
      } else {
        NULL
      }
      
      # Get column alignment
      align_spec <- if ("align" %in% names(list(...))) {
        list(...)$align
      } else {
        rep("l", ncol(data))  # Default to left alignment
      }
      
      # Handle case where align has fewer entries than columns
      if (length(align_spec) < ncol(data)) {
        # Repeat the last value to fill remaining columns
        last_align <- align_spec[length(align_spec)]
        align_spec <- c(align_spec, rep(last_align, ncol(data) - length(align_spec)))
      } else if (length(align_spec) > ncol(data)) {
        # Truncate if too many alignment specs
        align_spec <- align_spec[seq_len(ncol(data))]
      }
      
      # Convert to LaTeX column specification
      latex_align <- paste0(align_spec, collapse = "")
      
      # Start building the LaTeX table
      # Calculate baseline skip (typically 1.2x font size)
      baseline_skip <- round(font_size * 1.2, 1)
      
      if (use_longtable) {
        latex_lines <- c(
          paste0("\\begingroup\\robotocondensed\\fontsize{", font_size, "}{", baseline_skip, "}\\selectfont"),
          paste0("\\begin{longtable}{", latex_align, "}")
        )
        
        # Add caption and label if provided
        if (!is.null(caption_text)) {
          latex_lines <- c(latex_lines, paste0("\\caption{", caption_text, "}"))
          if (!is.null(table_label)) {
            latex_lines <- c(latex_lines, paste0("\\label{tbl:", table_label, "}"))
          }
          latex_lines <- c(latex_lines, "\\\\")  # End caption line
        }
        
        latex_lines <- c(latex_lines, "\\toprule")
      } else {
        latex_lines <- c(
          paste0("\\begingroup\\robotocondensed\\fontsize{", font_size, "}{", baseline_skip, "}\\selectfont")
        )
        
        # For tabular, use captionof instead of table environment (non-floating)
        if (!is.null(caption_text) || !is.null(table_label)) {
          latex_lines <- c(latex_lines, "\\begin{center}")
        }
        
        latex_lines <- c(latex_lines, 
                         paste0("\\begin{tabular}{", latex_align, "}"),
                         "\\toprule"
        )
      }
      
      # Add header row
      escaped_col_names <- gsub("\\$", "\\\\$", col_names)  # Escape dollar signs
      escaped_col_names <- gsub("&", "\\\\&", escaped_col_names)    # Escape ampersands
      escaped_col_names <- gsub("%", "\\\\%", escaped_col_names)    # Escape percent signs
      escaped_col_names <- gsub("#", "\\\\#", escaped_col_names)    # Escape hash signs
      escaped_col_names <- gsub("_", "\\\\_", escaped_col_names)    # Escape underscores
      
      header_row <- paste0(paste0(escaped_col_names, collapse = " & "), " \\\\")
      
      if (use_longtable) {
        # For longtable, add \endhead so header repeats on each page
        latex_lines <- c(latex_lines, header_row, "\\midrule", "\\endhead")
      } else {
        latex_lines <- c(latex_lines, header_row, "\\midrule")
      }
      
      # Add data rows
      if (nrow(data) > 0) {
        for (i in seq_len(nrow(data))) {
          # Escape special LaTeX characters in data
          row_values <- as.character(data[i, ])
          row_values <- gsub("\\$", "\\\\$", row_values)  # Escape dollar signs
          row_values <- gsub("&", "\\\\&", row_values)    # Escape ampersands
          row_values <- gsub("%", "\\\\%", row_values)    # Escape percent signs
          row_values <- gsub("#", "\\\\#", row_values)    # Escape hash signs
          row_values <- gsub("_", "\\\\_", row_values)    # Escape underscores
          
          row_data <- paste0(paste0(row_values, collapse = " & "), " \\\\")
          latex_lines <- c(latex_lines, row_data)
        }
      }
      
      # Close table
      if (use_longtable) {
        latex_lines <- c(latex_lines,
                         "\\bottomrule",
                         "\\end{longtable}",
                         "\\endgroup"
        )
      } else {
        latex_lines <- c(latex_lines,
                         "\\bottomrule",
                         "\\end{tabular}"
        )
        
        # Close center environment and add caption/label if we opened one
        if (!is.null(caption_text) || !is.null(table_label)) {
          if (!is.null(caption_text)) {
            latex_lines <- c(latex_lines, paste0("\\captionof{table}{", caption_text, "}"))
          }
          if (!is.null(table_label)) {
            latex_lines <- c(latex_lines, paste0("\\label{tbl:", table_label, "}"))
          }
          latex_lines <- c(latex_lines, "\\end{center}")
        }
        
        latex_lines <- c(latex_lines, "\\endgroup")
      }
      
      # Join all lines and output
      latex_content <- paste(latex_lines, collapse = "\n")
      
      # For loop contexts, use cat() instead of pandoc raw blocks
      cat(latex_content)
      cat("\n")  # Add newline for separation
      return(invisible())
    } else {
      # Regular font - just return the kableExtra result
      result <- data |>
        knitr::kable(
          format = "latex", 
          booktabs = TRUE,
          ...
        ) |>
        kableExtra::kable_styling(
          font_size = 10,
          latex_options = c("hold_position")
        )
      
      return(result)
    }
    
  } else {
    # HTML output - use kableExtra for all HTML cases, including condensed
    
    # Determine font family
    chosen_font <- if (condensed) condensed_font else font_family
    
    # Create CSS for font styling with proper font-family handling
    # For HTML, increase font size by 2 to match perceived size with regular text
    html_font_size <- font_size + 2
    
    # Split font list, trim whitespace, and handle generic families properly
    font_list <- trimws(strsplit(chosen_font, ",")[[1]])
    generic_families <- c("serif", "sans-serif", "monospace", "cursive", "fantasy")
    
    # Quote font names except generic families
    quoted_fonts <- sapply(font_list, function(font) {
      if (font %in% generic_families) {
        font  # Don't quote generic families
      } else {
        paste0("'", font, "'")  # Quote specific font names
      }
    })
    
    font_family_css <- paste(quoted_fonts, collapse = ", ")
    font_css <- paste0("font-size: ", html_font_size, "px; font-family: ", font_family_css, ";")
    
    # Create the base table
    result <- data |>
      knitr::kable(format = "html", ...) |>
      kableExtra::kable_styling(
        full_width = FALSE,
        bootstrap_options = c("striped", "hover"),
        htmltable_class = "table table-condensed"
      )
    
    # Apply font styling to all columns (content and headers) only if data has columns and rows
    if (ncol(data) > 0 && nrow(data) > 0) {
      num_cols <- ncol(data)
      result <- result |>
        kableExtra::column_spec(1:num_cols, extra_css = font_css)
      
      # Also apply font styling to headers by injecting custom CSS
      header_css <- paste0(
        "<style>",
        ".table thead th { ", font_css, " }",
        "</style>"
      )
      
      # Convert to character and inject CSS
      html_content <- as.character(result)
      modified_html <- paste0(header_css, html_content)
      
      # Return as the modified HTML
      result <- structure(modified_html, class = class(result))
    }
    
    # In loop contexts, we may need to print explicitly
    # Check if we're in a knitr context that might suppress return values
    if (isTRUE(getOption('knitr.in.progress'))) {
      print(result)
      return(invisible())
    } else {
      return(result)
    }
  }
}
