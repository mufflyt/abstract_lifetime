# utils_pending_adjudications.R - rulings the decision log does not hold yet.
#
# The analysis reads output/manual_review_decisions.csv and nothing else. A
# ruling made anywhere else is invisible to it, so a number can be both
# correct for the record and out of date against what the PI has decided. These
# two functions measure that gap: which rulings the log lacks, and what the
# publication rate becomes once they are entered. Neither writes to the decision
# log, and neither changes a committed result.

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_pending <- function(verbose, template, ...) {
  if (verbose) message("[pending] ", sprintf(template, ...))
  invisible(NULL)
}

#' Stop unless the rulings can be projected
#' @param rulings Table of rulings, one row per abstract.
#' @param cohort Analytical table with `abstract_id` and `final_published`.
#' @return TRUE, invisibly. Otherwise an error that says what is wrong.
#' @noRd
check_rulings <- function(rulings, cohort) {
  assertthat::assert_that(is.data.frame(rulings), is.data.frame(cohort))
  assertthat::assert_that(
    assertthat::has_name(rulings, "abstract_id"),
    assertthat::has_name(rulings, "ruling"),
    assertthat::has_name(rulings, "ruled_pmid"),
    assertthat::has_name(rulings, "record_status"),
    assertthat::has_name(cohort, "abstract_id"),
    assertthat::has_name(cohort, "final_published"))
  assertthat::assert_that(
    !any(duplicated(rulings$abstract_id)),
    msg = "an abstract is ruled on more than once")
  assertthat::assert_that(
    all(rulings$abstract_id %in% cohort$abstract_id),
    msg = "a ruling names an abstract that is not in the cohort")
  assertthat::assert_that(
    !anyNA(rulings$ruled_pmid[rulings$ruling == "match"]),
    msg = "a match was ruled without a PMID")
  invisible(TRUE)
}

#' Wilson interval in percent, as the headline rate uses
#' @param n_published Number published.
#' @param n_evaluated Number with a known outcome.
#' @return Two numbers: the lower and upper 95% limits, in percent.
#' @noRd
wilson_percent <- function(n_published, n_evaluated) {
  # The closed form of prop.test(correct = FALSE), without its small-count
  # warning.
  z_value <- stats::qnorm(0.975)
  share <- n_published / n_evaluated
  centre <- share + z_value^2 / (2 * n_evaluated)
  half_width <- z_value * sqrt(
    share * (1 - share) / n_evaluated + z_value^2 / (4 * n_evaluated^2))
  100 * (centre + c(-1, 1) * half_width) / (1 + z_value^2 / n_evaluated)
}

#' Compare PI rulings with the decision log
#'
#' Says, for each ruling, whether the decision log already carries it. A match
#' is recorded only when a human decision reads `match` with the ruled PMID; an
#' algorithm prefill does not count. A `no_match` ruling is recorded unless a
#' human decision reads `match`, because the outcome is the same either way.
#'
#' @param rulings Data frame with `abstract_id`, `ruling` (`match` or
#'   `no_match`), `ruled_pmid` and `record_status`.
#' @param decision_log Data frame in the shape of
#'   `output/manual_review_decisions.csv`: `abstract_id`, `reviewer`,
#'   `manual_decision`, `manual_pmid`, `review_timestamp`.
#' @param verbose Logical. Log inputs, steps and return value to the console.
#'
#' @return `rulings` with one added column, `observed_status`: `recorded` or
#'   `pending`.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr arrange case_when desc filter left_join mutate select
#' @importFrom dplyr slice_head
#' @importFrom purrr walk
#'
#' @examples
#' log_rows <- tibble::tibble(
#'   abstract_id = c("A1", "A2"), reviewer = c("R01", "AUTO"),
#'   manual_decision = "match", manual_pmid = c(111, 222),
#'   review_timestamp = "2026-12-26T00:00:00Z")
#' ruled <- tibble::tibble(
#'   abstract_id = c("A1", "A2"), ruling = "match",
#'   ruled_pmid = c(111, 222), record_status = "pending")
#'
#' # 1. A human match is recorded; an AUTO prefill is not.
#' compare_rulings_to_log(
#'   rulings = ruled, decision_log = log_rows, verbose = FALSE
#' )$observed_status
#' #> [1] "recorded" "pending"
#'
#' # 2. The same comparison with console logging.
#' compare_rulings_to_log(
#'   rulings = ruled[1, ], decision_log = log_rows, verbose = TRUE) |>
#'   as.data.frame()
#' #> [pending] Comparing 1 rulings with 2 decision-log rows
#' #> [pending] Recorded: 1. Pending: 0
#' #>   abstract_id ruling ruled_pmid record_status observed_status
#' #> 1          A1  match        111       pending        recorded
#'
#' # 3. A different PMID in the log leaves the ruling pending.
#' other_paper <- dplyr::mutate(log_rows, manual_pmid = 999)
#' compare_rulings_to_log(
#'   rulings = ruled[1, ], decision_log = other_paper, verbose = FALSE
#' )$observed_status
#' #> [1] "pending"
#'
#' @export
compare_rulings_to_log <- function(rulings, decision_log, verbose = TRUE) {
  assertthat::assert_that(is.data.frame(rulings), is.data.frame(decision_log),
                          assertthat::is.flag(verbose))
  purrr::walk(
    c("abstract_id", "reviewer", "manual_decision", "manual_pmid",
      "review_timestamp"),
    \(column) assertthat::assert_that(
      assertthat::has_name(decision_log, column)))
  say_pending(verbose, "Comparing %d rulings with %d decision-log rows",
              nrow(rulings), nrow(decision_log))

  latest_human_decision <- decision_log |>
    dplyr::filter(!is.na(.data$reviewer), .data$reviewer != "AUTO") |>
    dplyr::arrange(dplyr::desc(.data$review_timestamp)) |>
    dplyr::slice_head(n = 1, by = "abstract_id") |>
    dplyr::select("abstract_id", logged_decision = "manual_decision",
                  logged_pmid = "manual_pmid")

  compared <- rulings |>
    dplyr::left_join(latest_human_decision, by = "abstract_id",
                     relationship = "one-to-one") |>
    dplyr::mutate(
      logged_match = .data$logged_decision %in% "match",
      same_pmid = !is.na(.data$logged_pmid) & !is.na(.data$ruled_pmid) &
        as.character(.data$logged_pmid) == as.character(.data$ruled_pmid),
      observed_status = dplyr::case_when(
        .data$ruling == "match" & .data$logged_match & .data$same_pmid ~
          "recorded",
        .data$ruling == "match" ~ "pending",
        .data$logged_match ~ "pending",
        TRUE ~ "recorded")) |>
    dplyr::select(!c("logged_decision", "logged_pmid", "logged_match",
                     "same_pmid"))

  say_pending(verbose, "Recorded: %d. Pending: %d",
              sum(compared$observed_status == "recorded"),
              sum(compared$observed_status == "pending"))
  compared
}

#' Project the publication rate once pending rulings are entered
#'
#' Adds every pending `match` to the committed numerator and recomputes the rate
#' with the same Wilson interval as the headline. A match already counted as
#' published adds nothing. A match on an abstract that is still unresolved also
#' adds one to the denominator.
#'
#' @param rulings Data frame with `abstract_id`, `ruling`, `ruled_pmid` and
#'   `record_status` (`pending` or `recorded`), one row per abstract.
#' @param cohort Data frame with `abstract_id` and logical `final_published`,
#'   `NA` where adjudication is unresolved.
#' @param verbose Logical. Log inputs, steps and return value to the console.
#'
#' @return A one-row tibble: `n_evaluated`, `n_published_committed`,
#'   `rate_committed`, `n_pending_matches`, `n_published_projected`,
#'   `rate_projected`, `ci_lower_projected`, `ci_upper_projected`. Rates and
#'   limits are percentages.
#'
#' @importFrom assertthat assert_that is.flag
#' @importFrom dplyr filter pull
#' @importFrom tibble tibble
#'
#' @examples
#' cohort_rows <- tibble::tibble(
#'   abstract_id = paste0("A", 1:10),
#'   final_published = c(TRUE, rep(FALSE, 8), NA))
#' ruled <- tibble::tibble(
#'   abstract_id = "A2", ruling = "match", ruled_pmid = 111,
#'   record_status = "pending")
#'
#' # 1. One pending match moves 1 of 9 to 2 of 9.
#' project_pending_adjudications(
#'   rulings = ruled, cohort = cohort_rows, verbose = FALSE
#' )$rate_projected
#' #> [1] 22.22222
#'
#' # 2. A recorded ruling is already in the committed count, so nothing moves.
#' project_pending_adjudications(
#'   rulings = dplyr::mutate(ruled, record_status = "recorded"),
#'   cohort = cohort_rows, verbose = FALSE
#' )$n_published_projected
#' #> [1] 1
#'
#' # 3. An unresolved abstract joins the denominator as well, with logging on.
#' project_pending_adjudications(
#'   rulings = dplyr::mutate(ruled, abstract_id = "A10"),
#'   cohort = cohort_rows, verbose = TRUE
#' )$n_evaluated
#' #> [pending] Projecting 1 rulings onto 10 abstracts
#' #> [pending] Committed: 1 of 9 (11.1%)
#' #> [pending] Projected: 2 of 10 (20.0%, 95% CI 5.7-51.0)
#' #> [1] 10
#'
#' @export
project_pending_adjudications <- function(rulings, cohort, verbose = TRUE) {
  assertthat::assert_that(assertthat::is.flag(verbose))
  check_rulings(rulings, cohort)
  say_pending(verbose, "Projecting %d rulings onto %d abstracts",
              nrow(rulings), nrow(cohort))

  pending_match_ids <- rulings |>
    dplyr::filter(.data$ruling == "match",
                  .data$record_status == "pending") |>
    dplyr::pull("abstract_id")

  newly_published <- cohort |>
    dplyr::filter(.data$abstract_id %in% pending_match_ids,
                  !.data$final_published %in% TRUE)

  n_committed <- sum(cohort$final_published, na.rm = TRUE)
  n_evaluated_committed <- sum(!is.na(cohort$final_published))
  n_evaluated <- n_evaluated_committed +
    sum(is.na(newly_published$final_published))
  n_projected <- n_committed + nrow(newly_published)
  projected_interval <- wilson_percent(n_projected, n_evaluated)

  projection <- tibble::tibble(
    n_evaluated = as.integer(n_evaluated),
    n_published_committed = as.integer(n_committed),
    rate_committed = 100 * n_committed / n_evaluated_committed,
    n_pending_matches = nrow(newly_published),
    n_published_projected = as.integer(n_projected),
    rate_projected = 100 * n_projected / n_evaluated,
    ci_lower_projected = projected_interval[1],
    ci_upper_projected = projected_interval[2])

  say_pending(verbose, "Committed: %d of %d (%.1f%%)",
              projection$n_published_committed, n_evaluated_committed,
              projection$rate_committed)
  say_pending(verbose, "Projected: %d of %d (%.1f%%, 95%% CI %.1f-%.1f)",
              projection$n_published_projected, projection$n_evaluated,
              projection$rate_projected, projection$ci_lower_projected,
              projection$ci_upper_projected)
  projection
}

#' Keep the decisions that reviewers made on their own
#'
#' A ruling of the principal investigator settles an abstract after its
#' reviewers have decided, and with their decisions in view. It counts for the
#' outcome. It says nothing about how often two reviewers agree, so the
#' agreement is measured without it. A ruling is known by its note, which
#' starts with "PI ruling".
#'
#' @param decision_log Data frame. The decision log, one row per decision, with
#'   the column `reviewer_notes`.
#' @param verbose Logical flag. `TRUE` tells on the console how many rows go in
#'   and how many are left.
#' @return `decision_log` without the rulings. Columns and order stay the same.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr coalesce filter
#'
#' @examples
#' decision_log <- data.frame(
#'   abstract_id = c("A1", "A1", "A1"), reviewer = c("R01", "R02", "R03"),
#'   manual_decision = c("no_match", "no_match", "match"),
#'   reviewer_notes = c(NA, "not listed", "PI ruling, 2026-12-25"))
#'
#' # 1. The ruling goes, the two reviews stay.
#' keep_independent_reviews(decision_log = decision_log,
#'                          verbose = FALSE)$reviewer
#' #> [1] "R01" "R02"
#'
#' # 2. A review by the same person without the note is a review.
#' own_review <- transform(decision_log, reviewer_notes = NA_character_)
#' nrow(keep_independent_reviews(decision_log = own_review, verbose = FALSE))
#' #> [1] 3
#'
#' # 3. A log without rulings comes back as it was.
#' two_reviews <- decision_log[1:2, ]
#' identical(keep_independent_reviews(decision_log = two_reviews,
#'                                    verbose = FALSE), two_reviews)
#' #> [1] TRUE
#' @export
keep_independent_reviews <- function(decision_log, verbose = TRUE) {
  assertthat::assert_that(is.data.frame(decision_log),
                          assertthat::has_name(decision_log, "reviewer_notes"),
                          assertthat::is.flag(verbose))
  say_pending(verbose, "Input: %d decisions", nrow(decision_log))
  independent_reviews <- decision_log |>
    dplyr::filter(!startsWith(
      dplyr::coalesce(as.character(.data$reviewer_notes), ""), "PI ruling"))
  say_pending(verbose, "Output: %d decisions, %d rulings left out",
              nrow(independent_reviews),
              nrow(decision_log) - nrow(independent_reviews))
  independent_reviews
}
