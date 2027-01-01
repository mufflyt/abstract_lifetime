# A rerun must give the saved results, on any computer and in any year.

library(testthat)
library(dplyr)

source(here::here("R", "utils_saved_inputs.R"))
saved_inputs <- function(file_name) {
  readr::read_csv(here::here("data", "saved_inputs", file_name),
                  show_col_types = FALSE)
}

test_that("a missing year in the first row does not stop the dates", {
  # The bug: as.Date() guesses the format from the first value, and "NA-01-01"
  # is no date. The analysis ran or stopped depending on the order of the rows.
  first_row_bug <- readr::read_csv(
    test_path("fixtures", "first_paper_without_year_hall_of_shame.csv"),
    col_types = "ccc")
  dates <- publication_date(first_row_bug$pub_year, first_row_bug$pub_month)
  expect_identical(format(dates), first_row_bug$expected_date)
})

test_that("gaps are filled and existing text is never replaced", {
  cleaned <- tibble::tibble(abstract_id = c("A1", "A2", "A3"),
                            abstract_text = c(NA, "A text that is here.", "*"),
                            affiliation_raw = c(NA, NA, NA))
  saved <- tibble::tibble(abstract_id = c("A3", "A2", "A1"),
                          abstract_text = c("Third text.", "Other.", "First."),
                          affiliation_raw = c("C", NA, "A"))
  restored <- restore_fetched_fields(cleaned, saved, verbose = FALSE)
  expect_identical(restored$abstract_text,
                   c("First.", "A text that is here.", "Third text."))
  expect_identical(restored$affiliation_raw, c("A", NA, "C"))
  expect_identical(restored$abstract_id, cleaned$abstract_id)
  expect_error(restore_fetched_fields(cleaned, saved[1:2, ], verbose = FALSE),
               "A1")
})

test_that("a linked paper without a date stops the run", {
  papers <- tibble::tibble(pmid = c("1", "2"), pub_year = c("2016", NA))
  expect_error(check_linked_papers("2", papers, verbose = FALSE),
               class = "linked_paper_missing")
  expect_error(check_linked_papers("3", papers, verbose = FALSE),
               class = "linked_paper_missing")
  expect_silent(check_linked_papers(c("1", NA), papers, verbose = FALSE))
  # PubMed gives no year for two candidates that nobody credited.
  expect_silent(check_linked_papers("2", papers, need_date = FALSE,
                                    verbose = FALSE))
  expect_error(check_linked_papers("3", papers, need_date = FALSE,
                                   verbose = FALSE),
               class = "linked_paper_missing")
})

test_that("every paper the study uses has saved details", {
  papers <- saved_inputs("linked_papers.csv")
  expect_false(anyDuplicated(papers$pmid) > 0)
  matches <- readr::read_csv(here::here("output", "abstracts_with_matches.csv"),
                             show_col_types = FALSE)
  cohort <- readr::read_csv(here::here("output", "final_analytical_dataset.csv"),
                            show_col_types = FALSE)
  expect_silent(check_linked_papers(matches$best_pmid, papers,
                                    need_date = FALSE, verbose = FALSE))
  expect_silent(check_linked_papers(
    cohort$final_pmid[cohort$final_published %in% TRUE], papers,
    verbose = FALSE))
})

test_that("the two papers that made 172 out of 170 have their dates", {
  papers <- saved_inputs("linked_papers.csv")
  cohort <- readr::read_csv(here::here("output", "final_analytical_dataset.csv"),
                            show_col_types = FALSE)
  pair <- filter(cohort, abstract_id %in% c("AAGL2018_002", "AAGL2018_019"))
  expect_true(all(pair$final_pmid %in% papers$pmid))
  expect_true(all(pair$months_to_pub < 0))
  expect_false(any(pair$final_published))
})

test_that("the saved texts cover the cohort and agree with the cleaned table", {
  saved <- saved_inputs("fetched_abstract_fields.csv")
  cleaned <- readr::read_csv(
    here::here("data", "processed", "abstracts_cleaned.csv"),
    show_col_types = FALSE)
  # The texts were saved before the videos were left out, so they are more.
  expect_length(setdiff(cleaned$abstract_id, saved$abstract_id), 0)
  in_order <- saved[match(cleaned$abstract_id, saved$abstract_id), ]
  expect_identical(in_order$abstract_text, cleaned$abstract_text)
  expect_identical(in_order$affiliation_raw, cleaned$affiliation_raw)
})
