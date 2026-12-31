# Tests for R/utils_openalex_author.R.
#
# search_openalex() puts the author's surname into a text search, and OpenAlex
# does not search author names there. Run on the 202 abstracts whose paper is
# known, that query found 45. Asking the author field instead found 187,
# including five papers no other search had offered to their abstract.
#
# openalexR gives up on a failing service with a WARNING and an empty list, so a
# failure would look like "nothing published" (docs/FAILURE_MODES.md F5). Most
# of these tests hold that line. No test here uses the network or openalexR.

library(testthat)

source(here::here("R", "utils_crossref.R"))
source(here::here("R", "utils_openalex_author.R"))

one_work <- function(pmid, title = "A paper", work_id = pmid) {
  list(id = paste0("https://openalex.org/W", work_id),
       doi = "https://doi.org/10.1000/xyz",
       ids = list(pmid = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid)),
       display_name = title, publication_date = "2021-09-01",
       authorships = list(list(author = list(display_name = "Ann Smith")),
                          list(author = list(display_name = "Bo Jones"))),
       primary_location = list(source = list(display_name = "JMIG")))
}

ask <- function(fetch_works, first_author = "smith A", last_author = "jones B",
                title = "Laparoscopic myomectomy and blood loss outcomes") {
  search_openalex_by_author(
    title = title, first_author = first_author, last_author = last_author,
    max_first_author = 50, max_last_author = 25,
    date_start = "2012-11-01", date_end = "2026-04-01",
    fetch_works = fetch_works, verbose = FALSE)
}

test_that("the surname goes to the author field, the title words to the title", {
  requests <- list()
  record_request <- function(...) {
    requests[[length(requests) + 1]] <<- list(...)
    list(one_work("111"))
  }
  found <- ask(record_request)
  expect_length(requests, 2)
  expect_equal(requests[[1]]$raw_author_name.search, "smith")
  expect_equal(requests[[2]]$raw_author_name.search, "jones")
  # "|" is OpenAlex's OR: a retitled paper needs only one word in common.
  expect_match(requests[[1]]$title.search, "laparoscopic|myomectomy", fixed = TRUE)
  expect_null(requests[[1]]$search)
  expect_equal(requests[[1]]$options$per_page, 50)
  expect_equal(requests[[2]]$options$per_page, 25)
  expect_equal(found$pmid, "111")
  expect_equal(found$oa_strategy, "first_author_field")
  expect_equal(found$oa_all_authors, "Ann Smith; Bo Jones")
})

test_that("one author is searched once, and a missing author not at all", {
  n_requests <- 0
  count_request <- function(...) { n_requests <<- n_requests + 1; list() }
  ask(count_request, last_author = NA)
  expect_equal(n_requests, 1)
  ask(count_request, last_author = "smith A")
  expect_equal(n_requests, 2)
  ask(count_request, first_author = NA, last_author = "")
  expect_equal(n_requests, 2)
  ask(count_request, title = "short")
  ask(count_request, title = NA_character_)
  expect_equal(n_requests, 2)
})

test_that("nothing found is an empty table, not an error", {
  expect_equal(nrow(ask(function(...) list())), 0)
  expect_equal(nrow(ask(function(...) NULL)), 0)
})

test_that("a work without a PMID, authors or journal is kept with NA", {
  bare_work <- list(id = "https://openalex.org/W5", display_name = "Bare")
  found <- ask(function(...) list(bare_work))
  expect_equal(nrow(found), 1)
  expect_true(is.na(found$pmid))
  expect_true(is.na(found$oa_journal))
})

test_that("an HTTP failure stops, whether raised as a warning or an error", {
  gives_up <- function(...) {
    rlang::warn("HTTP status 429 Too Many Requests",
                class = c("openalexR_429", "openalexR_http_warning"))
    list()
  }
  expect_error(ask(gives_up), class = "openalex_search_failed")
  expect_error(ask(function(...) stop("timeout")),
               class = "openalex_search_failed")
  # Any other warning, such as a deprecation, is not a failure.
  chatty <- function(...) { warning("deprecated argument"); list(one_work("7")) }
  expect_equal(suppressWarnings(ask(chatty))$pmid, "7")
})

test_that("per-request chatter is silenced and retry notices are not", {
  noisy <- function(...) { message("Using basic paging..."); list() }
  expect_message(ask(noisy), NA)
  retrying <- function(...) {
    rlang::inform("retrying in 2s", class = "openalexR_retry")
    list()
  }
  expect_message(ask(retrying), "retrying")
})

cohort_sample <- tibble::tibble(
  abstract_id = c("AAGL2020_001", "AAGL2020_002", "AAGL2020_003"),
  title = "Laparoscopic myomectomy and blood loss outcomes",
  first_author_normalized = c("smith A", "failing B", "brown C"),
  last_author_normalized = NA_character_)

fake_search <- function(title, first_author, ...) {
  if (first_author == "failing B") {
    rlang::abort("no answer", class = "openalex_search_failed")
  }
  tibble::tibble(oa_id = first_author, pmid = "111", source = "openalex_author")
}

run_sample <- function(checkpoint_path, search_one = fake_search) {
  run_openalex_author_search(
    cohort_sample, checkpoint_path, date_start = "2012-11-01",
    date_end = "2026-04-01", search_one = search_one,
    pause_seconds = 0, verbose = FALSE)
}

test_that("a failed abstract is reported and searched again next time", {
  checkpoint_path <- withr::local_tempfile(fileext = ".rds")
  expect_warning(first_run <- run_sample(checkpoint_path),
                 "1 of 3 abstracts.*AAGL2020_002")
  expect_equal(first_run$abstract_id, c("AAGL2020_001", "AAGL2020_003"))

  searched_again <- character()
  recovered <- function(title, first_author, ...) {
    searched_again <<- c(searched_again, first_author)
    tibble::tibble(oa_id = first_author, pmid = "222")
  }
  second_run <- run_sample(checkpoint_path, recovered)
  expect_equal(searched_again, "failing B")
  expect_setequal(second_run$abstract_id, cohort_sample$abstract_id)
})

test_that("an abstract with no results is finished, not retried", {
  checkpoint_path <- withr::local_tempfile(fileext = ".rds")
  run_sample(checkpoint_path, function(...) tibble::tibble())
  must_not_run <- function(...) stop("searched a finished abstract")
  expect_equal(nrow(run_sample(checkpoint_path, must_not_run)), 0)
})

test_that("an unexpected error is not swallowed", {
  checkpoint_path <- withr::local_tempfile(fileext = ".rds")
  expect_error(run_sample(checkpoint_path, function(...) stop("a bug")), "a bug")
})

test_that("bad input stops with a message", {
  expect_error(ask("not a function"))
  expect_error(run_openalex_author_search(
    tibble::tibble(abstract_id = "x"), tempfile(), "2012-11-01", "2026-04-01",
    search_one = fake_search, verbose = FALSE), "title")
})

test_that("03b runs the author search and merges it", {
  search_script <- paste(readLines(
    here::here("R", "03b_search_crossref.R"), warn = FALSE), collapse = "\n")
  expect_true(grepl("run_openalex_author_search(", search_script, fixed = TRUE))
  expect_true(grepl('source_label = "openalex_author"', search_script,
                    fixed = TRUE))
})
