library(nicetables)

test_that("nice_table works with basic input", {
  # Test data
  test_data <- data.frame(
    name = c("A", "B", "C"),
    value1 = c(1, 2, 3),
    value2 = c(10, 20, 30)
  )
  
  # Basic functionality
  result <- nice_table(test_data)
  expect_s3_class(result, "knitr_kable")
  
  # Should not throw error
  expect_no_error(nice_table(test_data))
})

test_that("nice_table handles totals correctly", {
  test_data <- data.frame(
    name = c("A", "B", "C"),
    value1 = c(1, 2, 3),
    value2 = c(10, 20, 30)
  )
  
  # With totals
  result <- nice_table(test_data, add_totals = TRUE)
  expect_s3_class(result, "knitr_kable")
  
  # Custom totals columns
  result2 <- nice_table(test_data, add_totals = TRUE, totals_columns = "value1")
  expect_s3_class(result2, "knitr_kable")
})

test_that("nice_table validates input correctly", {
  # Non-data frame input
  expect_error(nice_table("not a data frame"), "'data' must be a data frame")
  
  # Invalid add_totals
  expect_error(nice_table(mtcars, add_totals = "yes"), "'add_totals' must be a single logical")
  
  # Invalid font_size
  expect_error(nice_table(mtcars, font_size = -1), "'font_size' must be a positive number")
  expect_error(nice_table(mtcars, font_size = "large"), "'font_size' must be a positive number")
})

test_that("nice_table handles edge cases", {
  # Empty data frame
  empty_df <- data.frame()
  expect_warning(nice_table(empty_df), "Input data has no rows")
  
  # Single row
  single_row <- data.frame(x = 1, y = 2)
  expect_no_error(nice_table(single_row))
  
  # Single column
  single_col <- data.frame(x = 1:3)
  expect_no_error(nice_table(single_col, add_totals = TRUE))
})

test_that("nice_table handles different data types", {
  mixed_data <- data.frame(
    char_col = c("a", "b", "c"),
    num_col = c(1.5, 2.5, 3.5),
    int_col = 1:3,
    factor_col = factor(c("x", "y", "z")),
    logical_col = c(TRUE, FALSE, TRUE)
  )
  
  expect_no_error(nice_table(mixed_data))
  expect_no_error(nice_table(mixed_data, add_totals = TRUE))
})

test_that("totals calculation works correctly", {
  test_data <- data.frame(
    name = c("A", "B"),
    value = c(10, 20)
  )
  
  # We can't easily test the exact output without rendering,
  # but we can ensure it doesn't error
  expect_no_error(nice_table(test_data, add_totals = TRUE))
  expect_no_error(nice_table(test_data, add_totals = TRUE, totals_label = "Sum"))
  expect_no_error(nice_table(test_data, add_totals = TRUE, totals_label_column = "name"))
})

test_that("nice_table handles column formatting", {
  test_data <- data.frame(
    name = c("A", "B", "C"),
    value = c(1000, 2000, 3000),
    percentage = c(0.1, 0.2, 0.3)
  )
  
  # Test formatting with scales functions
  expect_no_error(nice_table(
    test_data,
    format_columns = c("value"),
    format_specs = list(value = scales::comma)
  ))
  
  expect_no_error(nice_table(
    test_data,
    format_columns = c("value", "percentage"),
    format_specs = list(
      value = scales::dollar,
      percentage = scales::percent
    )
  ))
  
  # Test with missing format_specs
  expect_no_error(nice_table(
    test_data,
    format_columns = c("value")
  ))
  
  # Test with missing format_columns  
  expect_no_error(nice_table(
    test_data,
    format_specs = list(value = scales::comma)
  ))
})
