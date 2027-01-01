# utils_flow_counts.R — the numbers in Figure 1, derived once.
#
# Extracted from R/strobe_flowchart.R so CI can exercise the real derivation
# rather than a copy of it. The assertions previously lived only inside that
# script, which runs only from 00_run_all.R, which CI does not run: a wrong
# count in the figure could reach the manuscript with the whole suite green.
# tests/testthat/test-cycle05_flow_fidelity_tables.R tested a re-implementation
# of these conditions against synthetic tuples, which proves the copy is
# self-consistent and nothing about the figure.

#' Derive every box in the STROBE participant-flow diagram.
#'
#' @param analytic_tbl Data frame, one row per abstract in the study, with
#'   `final_published` and `months_to_pub`. The pipeline passes
#'   `output/final_analytical_dataset.csv`.
#' @param n_parsed Integer scalar. Rows in
#'   `data/processed/abstracts_parsed.csv`, before videos are removed.
#' @param n_cohort Integer scalar. Rows in
#'   `data/processed/abstracts_cleaned.csv`.
#' @param n_marked_video Integer scalar. How many of the removed videos the
#'   journal had listed as orals and reviewers marked as videos: the rows in
#'   `data/saved_inputs/video_presentations.csv`. Defaults to 0.
#' @param assert Logical scalar. Stop when the boxes do not add up. Defaults to
#'   `TRUE`.
#' @return A named list of integers, one per box: `parsed`, `video`,
#'   `listed_video`, `marked_video`, `cohort`, `pending`, `evaluated`, `published`, `not_published`, `pre_congress` and
#'   `no_pub_found`.
#'
#' @examples
#' # 1. Eight parsed abstracts. Three are videos, and one of these was marked by
#' #    a reviewer. One paper came out before its congress, so its abstract is
#' #    "not published" but stays in the study.
#' analytic_rows <- data.frame(
#'   final_published = c(TRUE, TRUE, FALSE, FALSE, NA),
#'   months_to_pub = c(8, 14, -2, NA, NA))
#' flow_counts <- derive_flow_counts(analytic_tbl = analytic_rows, n_parsed = 8,
#'                                   n_cohort = 5, n_marked_video = 1,
#'                                   assert = TRUE)
#' unlist(flow_counts[c("parsed", "video", "listed_video", "marked_video")])
#' #>       parsed        video listed_video marked_video
#' #>            8            3            2            1
#' unlist(flow_counts[c("cohort", "pending", "evaluated", "published")])
#' #>    cohort   pending evaluated published
#' #>         5         1         4         2
#' unlist(flow_counts[c("not_published", "pre_congress", "no_pub_found")])
#' #> not_published  pre_congress  no_pub_found
#' #>             2             1             1
#'
#' # 2. A cohort size that does not match the table stops the run.
#' tryCatch(
#'   derive_flow_counts(analytic_tbl = analytic_rows, n_parsed = 8,
#'                      n_cohort = 4, n_marked_video = 1, assert = TRUE),
#'   error = function(condition) conditionMessage(condition))
#' #> [1] "nrow(analytic_tbl) == n_cohort is not TRUE"
#'
#' # 3. Without the checks the same mismatch goes through. Use this only to look
#' #    at a count that will not close.
#' derive_flow_counts(analytic_tbl = analytic_rows, n_parsed = 8,
#'                    n_cohort = 4, n_marked_video = 1,
#'                    assert = FALSE)$evaluated
#' #> [1] 3
derive_flow_counts <- function(analytic_tbl, n_parsed, n_cohort,
                               n_marked_video = 0L, assert = TRUE) {
  n_pending   <- sum(is.na(analytic_tbl$final_published))
  n_evaluated <- n_cohort - n_pending
  n_published <- sum(analytic_tbl$final_published, na.rm = TRUE)
  n_not_pub   <- n_evaluated - n_published

  # Abstracts whose credited publication predates their congress. PI decision,
  # 2026-05-09: such a paper cannot be a conference-to-publication conversion,
  # so they are counted UNPUBLISHED. They stay in the denominator, which is why
  # they are a breakdown of "Not published" and not an exclusion arrow off the
  # spine -- an exclusion arrow would say they left the study, and they did not.
  # See docs/OUTCOME_DEFINITION.md.
  n_pre_congress <- sum(!is.na(analytic_tbl$months_to_pub) &
                          analytic_tbl$months_to_pub < 0, na.rm = TRUE)
  n_no_pub_found <- n_not_pub - n_pre_congress

  out <- list(
    parsed = n_parsed, video = n_parsed - n_cohort,
    listed_video = n_parsed - n_cohort - n_marked_video,
    marked_video = n_marked_video, cohort = n_cohort,
    pending = n_pending, evaluated = n_evaluated, published = n_published,
    not_published = n_not_pub, pre_congress = n_pre_congress,
    no_pub_found = n_no_pub_found)
  out <- lapply(out, as.integer)

  if (assert) {
    stopifnot(
      nrow(analytic_tbl) == n_cohort,
      n_published + n_not_pub == n_evaluated,
      n_evaluated + n_pending == n_cohort,
      # No abstract may be counted published on a paper that predates its
      # congress. This is the outcome rule, not arithmetic: if it ever fails
      # the cascade in R/utils_decisions.R has regressed.
      sum(analytic_tbl$final_published %in% TRUE &
            analytic_tbl$months_to_pub < 0, na.rm = TRUE) == 0,
      n_no_pub_found + n_pre_congress == n_not_pub,
      # Every box is a count, so none may be negative -- a negative box means a
      # subtraction ran on mismatched inputs and still "closed".
      all(vapply(out, function(x) x >= 0L, logical(1)))
    )
  }
  out
}
