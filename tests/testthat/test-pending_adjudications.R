# Rulings the PI has made that the decision log does not hold yet.
#
# On 2026-12-25 the PI ruled on 29 abstracts. Seventeen are matches, and until
# they are entered in the decision log the committed 170 / 1,051 is a number
# about the old record. docs/pending_adjudications.csv keeps the rulings next to
# the analysis that does not see them, and these tests stop the two from
# drifting: the day a ruling reaches output/manual_review_decisions.csv, the
# status test goes red until the file and the prose are updated.

library(testthat)

source(here::here("R", "utils_pending_adjudications.R"))

read_quiet <- function(...) {
  readr::read_csv(here::here(...), show_col_types = FALSE, progress = FALSE)
}

rulings <- read_quiet("docs", "pending_adjudications.csv")
cohort <- read_quiet("output", "final_analytical_dataset.csv")
decision_log <- read_quiet("output", "manual_review_decisions.csv")

mock_rulings <- function() {
  tibble::tibble(
    abstract_id = c("A1", "A2", "A3"),
    ruling = c("match", "match", "no_match"),
    ruled_pmid = c(111, 222, NA),
    record_status = c("pending", "recorded", "recorded"))
}

mock_cohort <- function() {
  tibble::tibble(
    abstract_id = paste0("A", 1:10),
    final_published = c(FALSE, TRUE, rep(FALSE, 7), NA),
    final_pmid = c(999, 222, rep(NA, 8)))
}

# ---- the committed file ----------------------------------------------------

test_that("every ruling names one cohort abstract and uses known vocabulary", {
  expect_equal(nrow(rulings), 29L)
  expect_false(any(duplicated(rulings$abstract_id)))
  expect_true(all(rulings$abstract_id %in% cohort$abstract_id))
  expect_true(all(rulings$ruling %in% c("match", "no_match")))
  expect_true(all(rulings$record_status %in% c("pending", "recorded")))
  expect_true(all(rulings$reason_code %in% c(
    "same_study", "before_congress", "after_cutoff", "no_pmid",
    "no_pmid_recheck", "partial_fit")))
})

test_that("every ruled match carries its own PMID, credited to nobody else", {
  ruled_matches <- dplyr::filter(rulings, .data$ruling == "match")
  expect_equal(nrow(ruled_matches), 17L)
  expect_false(anyNA(ruled_matches$ruled_pmid))
  expect_false(any(duplicated(ruled_matches$ruled_pmid)))

  credited_elsewhere <- cohort |>
    dplyr::filter(.data$final_published %in% TRUE,
                  !.data$abstract_id %in% ruled_matches$abstract_id) |>
    dplyr::pull("final_pmid")
  expect_length(intersect(ruled_matches$ruled_pmid, credited_elsewhere), 0)
})

test_that("record_status says what the decision log says", {
  checked <- compare_rulings_to_log(rulings, decision_log, verbose = FALSE)
  stale <- dplyr::filter(checked, .data$record_status != .data$observed_status)
  expect_equal(
    nrow(stale), 0L,
    label = paste0(
      "docs/pending_adjudications.csv is out of step with the decision log for ",
      paste(stale$abstract_id, collapse = ", "),
      ". Update record_status, re-run the analysis, and update appendix A27"))
})

test_that("the projection in the README and appendix is the computed one", {
  projection <- project_pending_adjudications(rulings, cohort, verbose = FALSE)
  # README states it as prose; the appendix computes it when it renders.
  readme <- paste(readLines(here::here("README.md"), warn = FALSE),
                  collapse = " ")
  # grepl rather than expect_match, which would print the whole README on
  # failure.
  expected_text <- c(
    sprintf("%d of %s", projection$n_published_projected,
            format(projection$n_evaluated, big.mark = ",")),
    sprintf("%.1f%%", projection$rate_projected))
  purrr::walk(expected_text, \(text) expect_true(
    grepl(text, readme, fixed = TRUE),
    label = paste("README.md states the projection as", text)))
})

# ---- the functions ---------------------------------------------------------

test_that("the projection adds pending matches and nothing else", {
  projection <- project_pending_adjudications(
    mock_rulings(), mock_cohort(), verbose = FALSE)
  expect_equal(projection$n_evaluated, 9L)
  expect_equal(projection$n_published_committed, 1L)
  expect_equal(projection$n_pending_matches, 1L)
  expect_equal(projection$n_published_projected, 2L)
  expect_equal(projection$rate_projected, 100 * 2 / 9)
  expect_lt(projection$ci_lower_projected, projection$rate_projected)
  expect_gt(projection$ci_upper_projected, projection$rate_projected)
})

test_that("the interval is the one the headline uses", {
  headline <- 100 * as.numeric(
    stats::prop.test(170, 1051, correct = FALSE)$conf.int)
  expect_equal(wilson_percent(170, 1051), headline, tolerance = 1e-8)
})

test_that("a pending match on an unresolved abstract enters the denominator", {
  unresolved_ruling <- tibble::tibble(
    abstract_id = "A10", ruling = "match", ruled_pmid = 333,
    record_status = "pending")
  projection <- project_pending_adjudications(
    unresolved_ruling, mock_cohort(), verbose = FALSE)
  expect_equal(projection$n_evaluated, 10L)
  expect_equal(projection$n_published_projected, 2L)
})

test_that("a match already counted as published is not counted twice", {
  already_counted <- tibble::tibble(
    abstract_id = "A2", ruling = "match", ruled_pmid = 222,
    record_status = "pending")
  projection <- project_pending_adjudications(
    already_counted, mock_cohort(), verbose = FALSE)
  expect_equal(projection$n_pending_matches, 0L)
  expect_equal(projection$n_published_projected, 1L)
})

test_that("bad rulings are refused rather than projected", {
  duplicated_rulings <- dplyr::bind_rows(mock_rulings(), mock_rulings())
  expect_error(project_pending_adjudications(
    duplicated_rulings, mock_cohort(), verbose = FALSE), "more than once")

  no_pmid <- dplyr::mutate(mock_rulings(), ruled_pmid = NA_real_)
  expect_error(project_pending_adjudications(
    no_pmid, mock_cohort(), verbose = FALSE), "without a PMID")

  stranger <- dplyr::mutate(mock_rulings(), abstract_id = paste0("Z", 1:3))
  expect_error(project_pending_adjudications(
    stranger, mock_cohort(), verbose = FALSE), "not in the cohort")

  expect_error(project_pending_adjudications(
    "not a table", mock_cohort(), verbose = FALSE))
})

test_that("a human match with the ruled PMID is what counts as recorded", {
  mock_log <- tibble::tibble(
    abstract_id = c("A1", "A2", "A3"),
    reviewer = c("AUTO", "R01", "R01"),
    manual_decision = c("match", "match", "no_match"),
    manual_pmid = c(111, 222, NA),
    review_timestamp = "2026-12-26T00:00:00Z")
  checked <- compare_rulings_to_log(mock_rulings(), mock_log, verbose = FALSE)
  expect_equal(checked$observed_status, c("pending", "recorded", "recorded"))

  wrong_paper <- dplyr::mutate(mock_log, manual_pmid = 555)
  rechecked <- compare_rulings_to_log(
    mock_rulings(), wrong_paper, verbose = FALSE)
  expect_equal(rechecked$observed_status[2], "pending")
})

test_that("logging goes to the console only when asked for", {
  expect_message(project_pending_adjudications(
    mock_rulings(), mock_cohort(), verbose = TRUE), "Projected")
  expect_silent(project_pending_adjudications(
    mock_rulings(), mock_cohort(), verbose = FALSE))
})

test_that("a ruling counts for the outcome and not for the agreement", {
  # 2027-01-01. Seventeen rulings against both reviewers would have read as
  # seventeen disagreements between reviewers.
  ruled <- tibble::tibble(
    abstract_id = "A1", reviewer = c("R01", "R02", "R03"),
    manual_decision = c("no_match", "no_match", "match"),
    reviewer_notes = c(NA, "not listed", "PI ruling, 2026-12-25"))
  expect_equal(keep_independent_reviews(ruled, verbose = FALSE)$reviewer,
               c("R01", "R02"))
  expect_equal(keep_independent_reviews(ruled[1:2, ], verbose = FALSE), ruled[1:2, ])

  logged_rulings <- dplyr::filter(
    decision_log, startsWith(dplyr::coalesce(.data$reviewer_notes, ""), "PI ruling"))
  expect_setequal(logged_rulings$abstract_id,
                  rulings$abstract_id[rulings$ruling == "match"])
  agreement <- read_quiet("output", "interrater_agreement.csv")
  reviewed_twice <- keep_independent_reviews(decision_log, verbose = FALSE) |>
    dplyr::filter(.data$reviewer != "AUTO",
                  .data$abstract_id %in% cohort$abstract_id) |>
    dplyr::summarise(reviewers = dplyr::n_distinct(.data$reviewer),
                     .by = "abstract_id") |>
    dplyr::filter(.data$reviewers > 1)
  expect_equal(agreement$value[agreement$metric == "n_multi_reviewed"],
               nrow(reviewed_twice))
})
