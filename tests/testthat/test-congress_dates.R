# The congress date is the zero point of every interval in the study.
#
# config.yml dates the 2022 congress 2022-11-06. The meeting ran 1 to 4 December
# 2022 in Aurora, Colorado. The 2023 congress ran 5 to 8 November 2023 in
# Nashville, and its configured date falls inside that span. The other ten
# congresses have not been checked against a source, so they are not asserted
# here; adding one means adding a row below.

library(testthat)

verified_congresses <- tibble::tribble(
  ~congress_year, ~first_day,   ~last_day,
  2022L,          "2022-12-01", "2022-12-04",
  2023L,          "2023-11-05", "2023-11-08") |>
  dplyr::mutate(first_day = as.Date(.data$first_day),
                last_day = as.Date(.data$last_day))

configured_congresses <- yaml::yaml.load_file(here::here("config.yml")) |>
  purrr::pluck("default", "congresses") |>
  purrr::map(\(congress) tibble::tibble(
    congress_year = as.integer(congress$year),
    configured_date = as.Date(congress$date))) |>
  purrr::list_rbind()

compared_congresses <- dplyr::inner_join(
  verified_congresses, configured_congresses, by = "congress_year")

test_that("every congress is configured once, in its own year", {
  expect_equal(configured_congresses$congress_year, 2012:2023)
  expect_equal(as.integer(format(configured_congresses$configured_date, "%Y")),
               configured_congresses$congress_year)
})

test_that("the configured date falls inside the meeting where that is known", {
  outside_meeting <- compared_congresses |>
    dplyr::filter(.data$configured_date < .data$first_day |
                    .data$configured_date > .data$last_day)
  expect_equal(
    nrow(outside_meeting), 0L,
    label = paste("congress years dated outside their own meeting:",
                  paste(outside_meeting$congress_year, collapse = ", ")))
})

test_that("correcting the known dates would not change any outcome", {
  # The exclusion rule asks whether a paper precedes its congress. If moving the
  # date to the true first day flipped any abstract across that line, the wrong
  # date would be moving the numerator and not only the intervals.
  shifted <- readr::read_csv(
    here::here("output", "final_analytical_dataset.csv"),
    show_col_types = FALSE, progress = FALSE) |>
    dplyr::inner_join(compared_congresses, by = "congress_year") |>
    dplyr::filter(!is.na(.data$months_to_pub)) |>
    dplyr::mutate(
      months_corrected = .data$months_to_pub -
        as.numeric(.data$first_day - .data$configured_date) / 30.44,
      was_before = .data$months_to_pub < 0,
      # A paper dated the opening day itself is same-day, not earlier.
      is_before = round(.data$months_corrected, 6) < 0)
  expect_gt(nrow(shifted), 0)
  expect_equal(shifted$is_before, shifted$was_before)
})
