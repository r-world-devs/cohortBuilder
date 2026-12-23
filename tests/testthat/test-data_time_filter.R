test_that("calculate_datetime_step selects appropriate step", {
  # Define min and max dates for different ranges

  # 1. Test for a small range in minutes (expecting "mins" step)
  min_date <- as.POSIXct("2023-01-01 12:00:00")
  max_date <- as.POSIXct("2023-01-01 15:00:00")  # 3 hours later
  expect_identical(calculate_datetime_step(min_date, max_date) |> unname(), 60L)

  # 2. Test for a range in hours (expecting "hours" step)
  min_date <- as.POSIXct("2023-01-01 12:00:00")
  max_date <- as.POSIXct("2023-01-02 12:00:00")  # 1 day later
  expect_identical(calculate_datetime_step(min_date, max_date) |> unname(), 3600L)

  # 3. Test for a range in days (expecting "days" step)
  min_date <- as.POSIXct("2023-01-01 12:00:00")
  max_date <- as.POSIXct("2023-03-01 12:00:00")  # 7 month later
  expect_identical(calculate_datetime_step(min_date, max_date) |> unname(), 86400L)

  # 4. Test for a range in weeks (expecting "weeks" step)
  min_date <- as.POSIXct("2023-01-01 12:00:00")
  max_date <- as.POSIXct("2023-08-01 12:00:00")  # 10 months later
  expect_identical(calculate_datetime_step(min_date, max_date) |> unname(), 604800L)

  # 5. Test for a range in months (expecting "months" step)
  min_date <- as.POSIXct("2023-01-01 12:00:00")
  max_date <- as.POSIXct("2033-01-01 12:00:00")  # 10 year later
  expect_identical(calculate_datetime_step(min_date, max_date) |> unname(), 2592000L)

  # 6. Test for a range in years (expecting "years" step)
  min_date <- as.POSIXct("1900-01-01 12:00:00")
  max_date <- as.POSIXct("2000-01-01 12:00:00")  # 100 years later
  expect_identical(calculate_datetime_step(min_date, max_date) |> unname(), 31104000L)
})

test_that("CbFilterDatetimeRange applies date time range filter correctly via S7", {
  # Test data
  data <- data.frame(
    date_var = as.POSIXct(c("2023-01-01 12:00:00", "2023-01-02 12:00:00", "2023-01-03 00:00:00", NA)),
    value = 1L:4L
  )
  data_object <- list(dataset_name = data)
  source <- set_source(tblist(dataset_name = data))

  # Helper function to create a filter and apply it to data
  apply_filter <- function(range, keep_na = TRUE) {
    filter_obj <- filter(
      "datetime_range", variable = "date_var", range = range,
      dataset = "dataset_name", keep_na = keep_na
    )
    cb_filter_data(filter_obj, source, data_object)
  }

  # 1. Test filtering within a specific range including NAs
  result <- apply_filter(range = c(as.POSIXct("2023-01-02"), as.POSIXct("2023-01-03")), keep_na = TRUE)
  expect_identical(nrow(result$dataset_name), 3L)  # Keeps rows in range + NA

  # 2. Test filtering within a specific range excluding NAs
  result <- apply_filter(range = c(as.POSIXct("2023-01-02"), as.POSIXct("2023-01-03")), keep_na = FALSE)
  expect_identical(nrow(result$dataset_name), 2L)  # Only rows in range, no NA

  # 3. Test filtering with NA range to keep all data including NAs
  result <- apply_filter(range = NA, keep_na = TRUE)
  expect_identical(nrow(result$dataset_name), 4L)  # All rows including NA

  # 4. Test filtering with NA range to keep only non-NA data
  result <- apply_filter(range = NA, keep_na = FALSE)
  expect_identical(nrow(result$dataset_name), 3L)  # All rows excluding NA

  # 5. Test filtering with c(Inf, -Inf) range to keep only NA values
  result <- apply_filter(range = c(Inf, -Inf), keep_na = TRUE)
  expect_identical(nrow(result$dataset_name), 1L)  # All rows including NA

  # 6. Test end boundary only (Inf) to include all data with NA
  result <- apply_filter(range = c(as.POSIXct("2023-01-01"), Inf), keep_na = TRUE)
  expect_identical(nrow(result$dataset_name), 4L)  # All data should remain

  # 7. Test `get_stats` function for data counts and missing values
  filter_obj <- filter(
    "datetime_range", variable = "date_var",
    range = c(as.POSIXct("2023-01-01"), Inf),
    dataset = "dataset_name"
  )
  stats <- cb_get_filter_stats(filter_obj, source, data_object)
  expect_identical(stats$n_data, 3L)       # Count of non-NA entries
  expect_identical(stats$n_missing, 1L)    # Count of NA entries

  # 8. Test `get_defaults` function for range limits
  filter_obj2 <- filter(
    "datetime_range", variable = "date_var",
    dataset = "dataset_name"
  )
  cache_object <- list(frequencies = data.frame(l_bound = min(data$date_var, na.rm = TRUE),
                                                u_bound = max(data$date_var, na.rm = TRUE)))
  defaults <- cb_get_filter_defaults(filter_obj2, source, data_object, cache_object)
  expect_identical(defaults$range, c(min(data$date_var, na.rm = TRUE), max(data$date_var, na.rm = TRUE)))

  # 9. Test if filtered attribute is correctly set on data after filtering
  result <- apply_filter(range = c(as.POSIXct("2023-01-02"), as.POSIXct("2023-01-03")), keep_na = TRUE)
  expect_true(attr(result$dataset_name, "filtered"))

})

test_that("datetime_range high level test", {
  # Create test data with date and value columns
  data <- data.frame(
    date_var = as.POSIXct(c("2023-01-01 12:00:00", "2023-01-02 12:00:00", "2023-01-03 00:00:00", NA)),
    value = 1L:4L
  )

  # Set up source and apply a datetime_range filter from 2023-01-01 12:00:00 to 2023-01-02 12:00:00
  source <- set_source(
    tblist(data = data)
  ) |>
    add_step(
      filter(
        "datetime_range", id = "date_var", dataset = "data",
        variable = "date_var", range = c("2023-01-01 12:00:00", "2023-01-02 12:00:00"),
        active = TRUE
      )
    )

  # Initialize cohort and apply filter steps
  coh <- cohortBuilder::cohort(source)
  coh$run_flow()

  # Get filtered data
  filtered_data <- coh$get_data("1")$data

  # Define expected data (rows in range or NA)
  expected_data <- data |>
    dplyr::filter(date_var >= "2023-01-01 12:00:00" & date_var <= "2023-01-02 12:00:00" | is.na(date_var))

  # Check if filtered data matches expected data, ignoring attributes
  expect_equal(filtered_data, expected_data, ignore_attr = TRUE)
})

test_that("calculate_datetime_step handles wide and non-finite ranges without warning", {
  min_wide <- as.POSIXct("0001-01-01 00:00:00", tz = "UTC")
  max_wide <- as.POSIXct("5000-01-01 00:00:00", tz = "UTC")
  expect_no_warning(
    step_wide <- calculate_datetime_step(min_wide, max_wide)
  )
  expect_identical(unname(step_wide), 31104000L)

  expect_no_warning(
    step_inf <- calculate_datetime_step(Inf, -Inf)
  )
  expect_identical(unname(step_inf), 31104000L)

  expect_no_warning(
    step_empty <- calculate_datetime_step(numeric(0L), numeric(0L))
  )
  expect_identical(step_empty, c(years = 31104000L))
})

test_that("datetime_range plot and stats handle all-NA, Inf, and wide-range data without warning", {
  source <- set_source(
    tblist(
      d = data.frame(
        ts = as.POSIXct(c("2026-02-24 10:00:00", "2026-02-24 11:00:00"), tz = "UTC")
      )
    )
  )
  flt <- filter("datetime_range", variable = "ts", range = NA, dataset = "d")

  all_na_data <- list(d = data.frame(ts = as.POSIXct(c(NA, NA))))
  stats <- expect_no_warning(
    cb_get_filter_stats(flt, source, all_na_data)
  )
  expect_identical(stats$n_data, 0L)
  expect_identical(stats$n_missing, 2L)
  expect_identical(stats$min, Inf)
  expect_identical(stats$max, -Inf)
  expect_identical(nrow(stats$frequencies), 0L)

  inf_data <- list(d = data.frame(ts = as.POSIXct(c(Inf, NA))))
  inf_stats <- expect_no_warning(
    cb_get_filter_stats(flt, source, inf_data)
  )
  expect_identical(inf_stats$n_data, 1L)
  expect_identical(inf_stats$n_missing, 1L)
  expect_identical(inf_stats$min, Inf)
  expect_identical(inf_stats$max, Inf)
  expect_identical(inf_stats$frequencies$l_bound, Inf)
  expect_identical(inf_stats$frequencies$u_bound, Inf)

  withr::local_pdf(NULL)
  plot_na <- expect_no_warning(
    expect_no_error(
      cb_plot_filter_data(flt, source, all_na_data)
    )
  )
  expect_false(inherits(plot_na, "histogram"))

  wide_data <- list(
    d = data.frame(
      ts = as.POSIXct(c("0001-01-01 00:00:00", "5000-01-01 00:00:00"), tz = "UTC")
    )
  )
  plot_wide <- expect_no_warning(
    expect_no_error(
      cb_plot_filter_data(flt, source, wide_data)
    )
  )
  expect_s3_class(plot_wide, "histogram")
})
