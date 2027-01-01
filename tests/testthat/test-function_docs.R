# test-function_docs.R - is every function documented, and is it true?
#
# The comments were never parsed by anything, so nothing noticed when they were
# missing or wrong. On 2026-12-31, 68 of 215 functions had no comment and
# several examples showed output the code does not return. These tests hold
# every function to the standard set out in scripts/function_docs_tools.R, and
# run each offline example to check the output it shows.

suppressPackageStartupMessages({
  library(testthat); library(here)
  library(dplyr); library(stringr); library(xml2)
})

source(here("scripts", "function_docs_tools.R"))
function_docs <- read_function_docs(verbose = FALSE)

as_report <- function(problems) {
  paste(c("", do.call(paste, c(as.list(problems), sep = " | "))),
        collapse = "\n")
}

test_that("every function meets the documentation standard", {
  problems <- find_doc_problems(function_docs)
  expect_equal(nrow(problems), 0L, info = as_report(problems))
})

test_that("every offline example returns the output it shows", {
  wrong_outputs <- find_wrong_outputs(function_docs)
  expect_equal(nrow(wrong_outputs), 0L, info = as_report(wrong_outputs))
})

test_that("only functions that call a public service skip their examples", {
  not_run <- function_docs$function_name[
    purrr::map_lgl(function_docs$examples, examples_need_network)]
  expect_setequal(not_run, c(
    "search_crossref", "search_openalex", "search_europmc",
    "search_semantic_scholar", "rate_limited_search", "search_abstract"))
})

test_that("the hall of shame is caught, defect by defect", {
  fixture_root <- withr::local_tempdir()
  dir.create(file.path(fixture_root, "R"))
  file.copy(here("tests", "testthat", "fixtures",
                 "function_docs_hall_of_shame.R"),
            file.path(fixture_root, "R", "utils_hall_of_shame.R"))
  shame <- read_function_docs(fixture_root, verbose = FALSE)
  expect_equal(nrow(shame), 5L)

  problems <- find_doc_problems(shame)
  reported <- function(name) problems$problem[problems$function_name == name]
  expect_true("has no title" %in% reported("no_comment_at_all"))
  expect_true(any(str_detect(reported("no_comment_at_all"),
                             "fewer than three")))
  expect_true("documents an argument that is gone: old_name" %in%
                reported("stale_argument"))
  expect_true("has undocumented arguments: new_name, verbose" %in%
                reported("stale_argument"))
  expect_true("has no @return" %in% reported("stale_argument"))
  expect_true("lacks @importFrom for: stringr::str_squish" %in%
                reported("stale_argument"))
  expect_true("example 1 leaves out: verbose" %in% reported("stale_argument"))
  expect_true("has example lines over 80 characters: 1" %in%
                reported("long_example"))
  expect_true("example 2 shows no output" %in% reported("long_example"))
  # Until 2027-01-01 a helper passed with a title alone.
  expect_setequal(reported("half_described_helper"),
                  c("has undocumented arguments: path, verbose",
                    "has no @return"))
  # The block that only lies about its output passes every other check.
  expect_length(reported("wrong_output"), 0L)

  wrong_outputs <- find_wrong_outputs(shame, fixture_root)
  expect_true("wrong_output" %in% wrong_outputs$function_name)
  caught <- wrong_outputs[wrong_outputs$function_name == "wrong_output", ]
  expect_equal(caught$shown, "#> [1] 0.44")
  expect_equal(caught$actual, "#> [1] 0.5")
})

test_that("docs/FUNCTION_REFERENCE.md matches the comments in the code", {
  source(here("scripts", "build_function_reference.R"), local = TRUE)
  committed <- readLines(here("docs", "FUNCTION_REFERENCE.md"), warn = FALSE,
                         encoding = "UTF-8")
  expect_identical(committed, format_function_reference(function_docs),
                   info = "run: Rscript scripts/build_function_reference.R")
})
