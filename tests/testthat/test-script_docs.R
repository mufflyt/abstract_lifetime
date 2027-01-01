# test-script_docs.R - does each script's header say what the code does?
#
# A script is run from top to bottom and has no help page but its header. On
# 2027-01-01 a dozen headers were one line, and several named inputs the code no
# longer read. These tests compare each header with the files the code names,
# and docs/pipeline_manifest.yml with both.

suppressPackageStartupMessages({
  library(testthat); library(here); library(stringr)
})

source(here("scripts", "script_docs_tools.R"))
script_docs <- read_script_docs(verbose = FALSE)

as_report <- function(problems) {
  paste(c("", do.call(paste, c(as.list(problems), sep = " | "))),
        collapse = "\n")
}

test_that("every script's header matches its code", {
  problems <- find_script_problems(script_docs)
  expect_equal(nrow(problems), 0L, info = as_report(problems))
})

test_that("the hall of shame is caught, defect by defect", {
  fixture_root <- withr::local_tempdir()
  dir.create(file.path(fixture_root, "scripts"))
  file.copy(here("tests", "testthat", "fixtures",
                 "script_docs_hall_of_shame.R"),
            file.path(fixture_root, "scripts"))
  reported <- find_script_problems(
    read_script_docs(fixture_root, verbose = FALSE))$problem
  expect_setequal(reported, c(
    "has no 'Writes:' line",
    "uses files its header leaves out: also_unmentioned.csv, unmentioned.csv",
    "names files the code does not use: file_the_code_dropped.csv",
    "has a 'Run:' line that does not name the script"))
})

test_that("a header field runs over several lines and ends at the next", {
  header <- c("Reads:  output/first.csv,", "        output/second.{png,pdf}",
              "Writes: nothing", "Run:    Rscript a.R")
  expect_equal(files_named_in(header_field(header, "Reads")),
               c("first.csv", "second.png", "second.pdf"))
  expect_equal(header_field(header, "Writes"), "nothing")
  expect_true(is.na(header_field(header, "Needs")))
})

test_that("docs/SCRIPT_REFERENCE.md matches the headers in the code", {
  source(here("scripts", "build_script_reference.R"), local = TRUE)
  committed <- readLines(here("docs", "SCRIPT_REFERENCE.md"), warn = FALSE,
                         encoding = "UTF-8")
  expect_identical(committed, format_script_reference(script_docs),
                   info = "run: Rscript scripts/build_script_reference.R")
})

test_that("the pipeline manifest agrees with the code", {
  manifest <- yaml::yaml.load_file(here("docs", "pipeline_manifest.yml"))
  source(here("scripts", "function_docs_tools.R"), local = TRUE)
  known_functions <- read_function_docs(verbose = FALSE)$function_name
  # Checkpoints are kept out: the manifest names what a stage is for.
  files_only <- function(entries) {
    entries <- stringr::str_remove(c(unlist(entries), ""), "#.*$")
    entries <- stringr::str_subset(entries,
                                   "checkpoint|candidate_pool_rebuild|[<*]",
                                   negate = TRUE)
    unique(files_named_in(paste(entries, collapse = ", ")))
  }
  header_files <- function(header_text) {
    stringr::str_subset(unique(files_named_in(header_text)),
                        "checkpoint|candidate_pool_rebuild|[<*]",
                        negate = TRUE)
  }

  for (stage in manifest$stages) {
    documented <- script_docs[script_docs$path == stage$script, ]
    label <- paste("stage", stage$id)
    expect_equal(nrow(documented), 1L, label = paste(label, "script count"))

    # "conditional" stages are called by 00_run_all.R, but not in every run.
    expect_equal(!isFALSE(stage$in_run_all), documented$in_run_all,
                 label = paste(label, "in_run_all"))
    # as.character(): an empty list unlists to NULL, which stringr 1.6 returns
    # as NULL and stringr 1.5 as character(0).
    own_functions <- str_subset(as.character(unlist(stage$functions)), "::",
                                negate = TRUE)
    expect_equal(setdiff(own_functions, known_functions), character(),
                 label = paste(label, "functions that do not exist"))
    test_files <- as.character(unlist(stage$tests))
    expect_equal(test_files[!file.exists(here(test_files))], test_files[0],
                 label = paste(label, "tests that do not exist"))
    expect_equal(sort(files_only(stage$inputs)),
                 sort(header_files(documented$reads)),
                 label = paste(label, "inputs"))
    expect_equal(sort(files_only(stage$outputs)),
                 sort(header_files(documented$writes)),
                 label = paste(label, "outputs"))
  }

  # Every script that 00_run_all.R runs is a stage.
  expect_equal(
    setdiff(script_docs$path[script_docs$in_run_all],
            purrr::map_chr(manifest$stages, "script")), character())
})

test_that("docs/VALIDATION.md lists every test file", {
  listed <- paste(readLines(here("docs", "VALIDATION.md"), warn = FALSE,
                            encoding = "UTF-8"), collapse = "\n")
  test_files <- list.files(here("tests", "testthat"), "^test-.*\\.R$")
  missing_files <- test_files[!stringr::str_detect(listed,
                                                   stringr::fixed(test_files))]
  expect_equal(missing_files, character())
})

test_that("links between the documents lead somewhere", {
  documents <- c(list.files(here(), "\\.md$"),
                 file.path("docs", list.files(here("docs"), "\\.md$")))
  for (document in documents) {
    text <- paste(readLines(here(document), warn = FALSE, encoding = "UTF-8"),
                  collapse = "\n")
    targets <- str_match_all(text, "\\]\\(([^)\\s]+)\\)")[[1]][, 2]
    targets <- str_subset(targets, "^(https?:|mailto:|#)", negate = TRUE)
    targets <- str_remove(targets, "#.*$")
    found <- file.exists(file.path(here(), dirname(document), targets))
    expect_equal(targets[!found], character(),
                 label = paste("broken links in", document))
  }
})
