# Tests for R/utils_candidate_merge.R and is_supplement_article().
#
# The supplementary searches found 27 papers that the reviewers later linked by
# hand, and the merge step threw all 27 away before anything scored them. Two
# rules did it:
#
#   jmig_volume_rule     every regular JMIG paper of 2012-2023 was treated as
#                        the congress supplement (17 papers)
#   pmid_seen_elsewhere  a PMID was skipped when it was already a candidate for
#                        a DIFFERENT abstract (10 papers)
#
# fixtures/dropped_publications_hall_of_shame.csv holds those 27 pairs with the
# journal, volume, issue and date PubMed gives them, plus three records of the
# 2015 supplement itself, which must still be dropped. No test here uses the
# network.

library(testthat)

source(here::here("R", "utils_candidate_merge.R"))

# utils_pubmed.R attaches rentrez, which CI does not install, so take the one
# function under test out of the file rather than sourcing all of it.
is_supplement_article <- local({
  parsed_file <- parse(here::here("R", "utils_pubmed.R"), keep.source = FALSE)
  is_target <- vapply(parsed_file, function(expression_line) {
    is.call(expression_line) && length(expression_line) == 3 &&
      identical(as.character(expression_line[[2]]), "is_supplement_article")
  }, logical(1))
  stopifnot(sum(is_target) == 1)
  function_home <- new.env(parent = globalenv())
  function_home$str_detect <- stringr::str_detect
  eval(parsed_file[is_target][[1]], function_home)
  function_home$is_supplement_article
})

search_settings <- list(pubmed = list(
  exclude_supplement_vol = 19:30, exclude_supplement_year = 2012:2023))

hall_of_shame <- readr::read_csv(
  here::here("tests", "testthat", "fixtures",
             "dropped_publications_hall_of_shame.csv"),
  col_types = readr::cols(.default = readr::col_character(),
                          must_be_kept = readr::col_logical()))

# Stands in for fetch_pubmed_details(): returns the fixture's metadata.
fetch_from_fixture <- function(pmids, cfg = NULL) {
  hall_of_shame |>
    dplyr::filter(.data$pmid %in% pmids) |>
    dplyr::select("pmid", dplyr::starts_with("pub_"))
}

empty_pool <- tibble::tibble(abstract_id = character(), pmid = character())

merge_quietly <- function(found, pool, fetch_details = fetch_from_fixture) {
  merge_candidate_source(
    source_candidates = found, candidate_pool = pool, cfg = search_settings,
    source_label = "europmc", fetch_details = fetch_details,
    is_supplement = is_supplement_article, verbose = FALSE)
}

test_that("the fixture still holds the 27 lost papers and 3 supplement records", {
  expect_equal(sum(hall_of_shame$must_be_kept), 27)
  expect_equal(sum(!hall_of_shame$must_be_kept), 3)
  expect_equal(sum(hall_of_shame$lost_to == "jmig_volume_rule"), 17)
  expect_equal(sum(hall_of_shame$lost_to == "pmid_seen_elsewhere"), 10)
})

test_that("hall of shame: a regular JMIG issue is not the supplement", {
  flagged <- vapply(seq_len(nrow(hall_of_shame)), function(row_number) {
    is_supplement_article(hall_of_shame[row_number, ], search_settings)
  }, logical(1))
  expect_equal(flagged, !hall_of_shame$must_be_kept)
})

test_that("every way PubMed writes a supplement issue is recognised", {
  jmig_record <- function(issue, month = "Nov", year = "2015", volume = "22") {
    tibble::tibble(pub_journal_abbrev = "J Minim Invasive Gynecol",
                   pub_volume = volume, pub_issue = issue,
                   pub_year = year, pub_month = month)
  }
  for (issue in c("6S", "11S", "6 Suppl", "7 Suppl 1", "Suppl", "6s", "S1")) {
    expect_true(is_supplement_article(jmig_record(issue), search_settings),
                label = paste("issue", issue, "is the supplement"))
  }
  # November is also an ordinary issue month. Only a record with no issue at
  # all falls back to the month.
  for (issue in c("6", "7", "11", "1", "10")) {
    expect_false(is_supplement_article(jmig_record(issue), search_settings),
                 label = paste("issue", issue, "is a regular issue"))
  }
  expect_true(is_supplement_article(jmig_record(NA_character_), search_settings))
  expect_false(is_supplement_article(
    jmig_record(NA_character_, month = "Mar"), search_settings))
})

test_that("a supplement issue of another journal is kept", {
  other_journal <- tibble::tibble(
    pub_journal_abbrev = "Obstet Gynecol", pub_volume = "22",
    pub_issue = "6S", pub_year = "2015", pub_month = "Nov")
  expect_false(is_supplement_article(other_journal, search_settings))
})

test_that("hall of shame: all 27 papers reach the pool, the supplement does not", {
  # Every PMID is already in the pool under some other abstract, the condition
  # that used to hide ten of them.
  pool_elsewhere <- tibble::tibble(
    abstract_id = "AAGL2012_999", pmid = hall_of_shame$pmid)
  merged <- merge_quietly(
    dplyr::select(hall_of_shame, "abstract_id", "pmid"), pool_elsewhere)

  expected_pairs <- dplyr::filter(hall_of_shame, .data$must_be_kept)
  added_pairs <- dplyr::filter(merged, .data$abstract_id != "AAGL2012_999")
  expect_setequal(paste(added_pairs$abstract_id, added_pairs$pmid),
                  paste(expected_pairs$abstract_id, expected_pairs$pmid))
  expect_true(all(added_pairs$strategies == "europmc"))
  expect_equal(nrow(merged), nrow(pool_elsewhere) + 27)
})

test_that("a pair already in the pool is neither fetched nor duplicated", {
  known_pair <- dplyr::select(hall_of_shame[1, ], "abstract_id", "pmid")
  fetch_must_not_run <- function(pmids, cfg = NULL) stop("fetched a known pair")
  merged <- merge_quietly(known_pair, known_pair, fetch_must_not_run)
  expect_equal(nrow(merged), 1)
})

test_that("each PMID is fetched once however many abstracts want it", {
  requested <- character()
  counting_fetch <- function(pmids, cfg = NULL) {
    requested <<- c(requested, pmids)
    fetch_from_fixture(pmids)
  }
  shared_pmid <- hall_of_shame$pmid[1]
  wanted_twice <- tibble::tibble(
    abstract_id = c("AAGL2018_001", "AAGL2018_002", "AAGL2018_002"),
    pmid = shared_pmid)
  merged <- merge_quietly(wanted_twice, empty_pool, counting_fetch)
  expect_equal(requested, shared_pmid)
  expect_equal(nrow(merged), 2)
  expect_false(any(duplicated(merged[c("abstract_id", "pmid")])))
})

test_that("missing and blank PMIDs, empty sources and an empty pool are safe", {
  unusable <- tibble::tibble(abstract_id = "AAGL2018_001",
                             pmid = c(NA_character_, "", "  "))
  expect_equal(nrow(merge_quietly(unusable, empty_pool)), 0)
  expect_equal(nrow(merge_quietly(tibble::tibble(), empty_pool)), 0)
  first_find <- dplyr::select(hall_of_shame[1, ], "abstract_id", "pmid")
  # 03b starts from tibble() when no PubMed pool file exists.
  expect_equal(nrow(merge_quietly(first_find, tibble::tibble())), 1)
})

test_that("numeric PMIDs match the pool's character PMIDs", {
  numeric_find <- tibble::tibble(
    abstract_id = hall_of_shame$abstract_id[1],
    pmid = as.numeric(hall_of_shame$pmid[1]))
  known_pair <- dplyr::select(hall_of_shame[1, ], "abstract_id", "pmid")
  expect_equal(nrow(merge_quietly(numeric_find, known_pair)), 1)
})

test_that("a paper PubMed does not return is reported, not silently lost", {
  unreturned <- tibble::tibble(abstract_id = "AAGL2018_001", pmid = "99999999")
  expect_warning(merged <- merge_quietly(unreturned, empty_pool),
                 "1 of 1 papers from europmc")
  expect_equal(nrow(merged), 0)
})

test_that("bad input stops with a message", {
  expect_error(merge_quietly("not a table", empty_pool))
  expect_error(merge_quietly(tibble::tibble(pmid = "1"), empty_pool),
               "abstract_id")
})

test_that("03b routes every source through the merge and keeps no old filter", {
  search_script <- paste(readLines(
    here::here("R", "03b_search_crossref.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("%in%\\s*(as\\.character\\()?pubmed_candidates\\$pmid",
                     search_script),
               label = "03b compares PMIDs without the abstract they belong to")
  expect_false(grepl("exclude_supplement_vol", search_script, fixed = TRUE),
               label = "03b carries its own copy of the supplement rule")
  merge_calls <- gregexpr("<- merge_candidate_source\\(", search_script)[[1]]
  expect_equal(sum(merge_calls > 0), 4)
})

test_that("no search function filters on the journal before the merge", {
  # OpenAlex, Europe PMC and Semantic Scholar each dropped JMIG by year inside
  # the search itself, which would have hidden the papers from the merge.
  crossref_source <- readLines(
    here::here("R", "utils_crossref.R"), warn = FALSE)
  code_lines <- crossref_source[!grepl("^\\s*#", crossref_source)]
  expect_false(any(grepl("minim.*invasive", code_lines)))
})

test_that("Europe PMC results keep regular JMIG papers", {
  search_functions <- new.env(parent = globalenv())
  sys.source(here::here("R", "utils_crossref.R"), envir = search_functions)
  search_functions$.epmc_query <- function(query, max_results = 5) {
    tibble::tibble(pmid = "37245673", doi = "10.1016/j.jmig.2023.05.012",
                   epmc_title = "A paper", epmc_first_author = "Author A.",
                   epmc_journal = "J Minim Invasive Gynecol",
                   epmc_year = "2023", epmc_abstract = "", source = "europmc")
  }
  found <- search_functions$search_europmc(
    "Laparoscopic myomectomy and blood loss", first_author = "jones A",
    year_start = 2012, year_end = 2026)
  expect_equal(found$pmid, "37245673")
})
