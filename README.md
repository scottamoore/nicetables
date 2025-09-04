# nicetables <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/yourusername/nicetables/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/yourusername/nicetables/actions/workflows/R-CMD-check.yaml)
[![CRAN status](https://www.r-pkg.org/badges/version/nicetables)](https://CRAN.R-project.org/package=nicetables)
<!-- badges: end -->

The goal of nicetables is to provide a simple and flexible way to create beautifully formatted tables for both HTML and LaTeX output, with optional totals rows and customizable styling.

## Installation

You can install the development version of nicetables from [GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("yourusername/nicetables")
```

## Usage

``` r
library(nicetables)

# Basic usage with built-in data
data(mtcars)
nice_table(head(mtcars[, 1:4]))

# Add totals row
nice_table(head(mtcars[, 1:4]), add_totals = TRUE)

# Custom totals with specific columns and label
nice_table(
  head(mtcars[, 1:4]), 
  add_totals = TRUE,
  totals_columns = c("mpg", "cyl"),
  totals_label = "Average",
  totals_label_column = "car_name"
)

# Custom styling
nice_table(
  head(mtcars[, 1:4]), 
  font_size = 14, 
  caption = "Motor Trend Car Road Tests"
)
```

## Features

- **Automatic format detection**: Works seamlessly with both HTML and LaTeX output
- **Optional totals**: Easy addition of totals rows with customizable calculations
- **Bootstrap styling**: Beautiful HTML tables with striped rows and hover effects
- **Flexible customization**: Control fonts, labels, and which columns to total
- **Input validation**: Comprehensive error checking and helpful error messages
- **Pipe-friendly**: Works great with the tidyverse workflow

## Function Arguments

- `data`: A data frame or tibble to be formatted
- `font_size`: Font size for HTML output (default: 11)
- `add_totals`: Whether to add a totals row (default: FALSE)
- `totals_columns`: Which columns to include in totals (default: all numeric)
- `totals_label`: Label for the totals row (default: "Total")
- `totals_label_column`: Column to place the totals label (default: first column)
- `...`: Additional arguments passed to `knitr::kable()`

## Examples with Different Data Types

``` r
# Numeric data with totals
sales_data <- data.frame(
  Month = c("Jan", "Feb", "Mar"),
  Revenue = c(1000, 1500, 1200),
  Expenses = c(800, 900, 750)
)

nice_table(sales_data, add_totals = TRUE)

# Mixed data types
employee_data <- data.frame(
  Name = c("Alice", "Bob", "Charlie"),
  Department = c("Sales", "IT", "HR"),
  Salary = c(50000, 60000, 55000),
  Years = c(2, 5, 3)
)

nice_table(employee_data, add_totals = TRUE, totals_columns = c("Salary", "Years"))
```

## Contributing

Please feel free to submit issues and enhancement requests!

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.
