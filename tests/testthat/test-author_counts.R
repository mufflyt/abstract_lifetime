# test-author_counts.R - does the author count cover the whole author list?
#
# ScienceDirect's listing cuts long author lists to five names. Until 2027-01-01
# the models used that count, so 532 of 1,106 abstracts sat exactly at five and
# the "effect of each extra author" was estimated on a cut variable. With the
# full lists the odds ratio falls from 1.26 to 1.06 and is no longer clear.

suppressPackageStartupMessages({
  library(testthat); library(here)
})

source(here("R", "utils_author_counts.R"))
cut_lists <- readr::read_csv(
  here("tests", "testthat", "fixtures", "cut_author_lists_hall_of_shame.csv"),
  show_col_types = FALSE)

# OpenAlex, answering from memory: works keyed by DOI.
openalex_with <- function(authors_by_doi) {
  function(..., doi) {
    known <- intersect(doi, names(authors_by_doi))
    lapply(known, function(one_doi) {
      list(doi = paste0("https://doi.org/", one_doi),
           authorships = rep(list(list()), authors_by_doi[[one_doi]]))
    })
  }
}

test_that("only cut lists take the full count, and never a smaller one", {
  listing <- data.frame(
    abstract_id = cut_lists$abstract_id, n_authors = cut_lists$n_authors_listed,
    authors_truncated = cut_lists$authors_truncated)
  full_counts <- data.frame(abstract_id = cut_lists$abstract_id,
                            n_authors_openalex = cut_lists$n_authors_openalex)
  corrected <- use_full_author_counts(listing, full_counts, verbose = FALSE)
  expect_equal(corrected$n_authors, cut_lists$n_authors_expected)
  expect_equal(corrected$abstract_id, cut_lists$abstract_id)
  expect_named(corrected, names(listing))
})

test_that("a cut list without a full count stops the run", {
  listing <- data.frame(abstract_id = c("A1", "A2"), n_authors = c(5, 3),
                        authors_truncated = c(TRUE, FALSE))
  expect_error(
    use_full_author_counts(
      listing, data.frame(abstract_id = "A2", n_authors_openalex = 3),
      verbose = FALSE), "no full author count.*A1")
  expect_error(
    use_full_author_counts(
      listing, data.frame(abstract_id = c("A1", "A1"),
                          n_authors_openalex = 7:8), verbose = FALSE),
    "more than one row")
})

test_that("counts are matched by DOI, whatever the order, case or batch", {
  asked_for <- data.frame(
    abstract_id = c("A1", "A2", "A3"),
    doi = c("https://doi.org/10.1/AA", "10.1/bb", "10.1/cc"))
  author_counts <- fetch_author_counts(
    asked_for, batch_size = 2,
    fetch_works = openalex_with(list("10.1/bb" = 3, "10.1/aa" = 11,
                                     "10.1/cc" = 0)), verbose = FALSE)
  expect_equal(author_counts$abstract_id, asked_for$abstract_id)
  expect_equal(author_counts$n_authors_openalex, c(11L, 3L, 0L))
})

test_that("a DOI OpenAlex does not know is NA and named, not zero", {
  expect_warning(
    author_counts <- fetch_author_counts(
      data.frame(abstract_id = c("A1", "A2"), doi = c("10.1/a", "10.1/b")),
      fetch_works = openalex_with(list("10.1/a" = 4)), verbose = FALSE),
    "A2")
  expect_equal(author_counts$n_authors_openalex, c(4L, NA))
})

test_that("a refused request stops, and is not read as no authors", {
  expect_error(
    fetch_author_counts(
      data.frame(abstract_id = "A1", doi = "10.1/a"),
      fetch_works = function(...) stop("HTTP 429"), verbose = FALSE),
    class = "openalex_search_failed")
})

test_that("the committed counts cover the cohort and agree with the listing", {
  author_counts <- readr::read_csv(
    here("data", "processed", "openalex_author_counts.csv"),
    show_col_types = FALSE)
  cohort <- readr::read_csv(
    here("output", "final_analytical_dataset.csv"), show_col_types = FALSE)
  # The counts were looked up before the videos were left out, so they are more.
  expect_length(setdiff(cohort$abstract_id, author_counts$abstract_id), 0)
  expect_false(anyNA(author_counts$n_authors_openalex))

  # Where the listing is complete, two sources have to give the same number.
  # AAGL2014_043 lists a guideline group, which OpenAlex leaves out.
  compared <- merge(cohort[c("abstract_id", "n_authors_aagl",
                             "authors_truncated")], author_counts)
  complete <- compared[!compared$authors_truncated &
                         !is.na(compared$n_authors_aagl), ]
  differs <- complete$abstract_id[
    complete$n_authors_aagl != complete$n_authors_openalex]
  expect_equal(differs, "AAGL2014_043")
})

test_that("the analysis uses the full counts", {
  cohort <- readr::read_csv(
    here("output", "final_analytical_dataset.csv"), show_col_types = FALSE)
  expect_gt(max(cohort$n_authors, na.rm = TRUE), 5)
  expect_true(all(cohort$n_authors >= cohort$n_authors_aagl, na.rm = TRUE))
  expect_equal(
    cohort$n_authors[!cohort$authors_truncated],
    cohort$n_authors_aagl[!cohort$authors_truncated])
})
