# utils_decisions.R — adjudication precedence and publication-status assignment.
#
# Extracted from 06_analyze_results.R so the rules can be exercised directly by
# tests. Both functions are pure: they take data frames and return data frames,
# read nothing from disk, and depend on no global state.
#
# Every rule encoded here was the site of a defect. See
# tests/testthat/test-decision_precedence_bva.R for the boundary cases and
# tests/testthat/test-decision_mutation.R for the planted defects that must be
# caught if any of this is edited.

suppressPackageStartupMessages({
  library(dplyr)
})

#' Reduce the decision log to one row per abstract
#'
#' Two reviewer populations share this table: human reviewers, and the
#' algorithmic pass recorded as reviewer "AUTO". Precedence between them must
#' not depend on timestamps.
#'
#' A human decision always outranks AUTO for the same abstract, regardless of
#' which was written first. AUTO is retained where no human ever ruled, because
#' discarding it would strand probable/possible abstracts at NA and silently
#' remove them from the publication-rate denominator.
#'
#' Among rows from the same population, the most recent timestamp wins.
#'
#' @param decisions Data frame. The decision log, one row per ruling, with
#'   `abstract_id`, `reviewer`, `manual_decision` and `review_timestamp`. Other
#'   columns, such as `manual_pmid`, are kept. Rows without a reviewer are
#'   dropped.
#' @return A tibble with the columns of `decisions` and one row per
#'   `abstract_id`. Stops when a needed column is missing.
#'
#' @importFrom dplyr arrange desc filter group_by pull slice ungroup
#'
#' @examples
#' # 1. A person outranks the algorithm, even when the algorithm wrote last.
#' decision_log <- data.frame(
#'   abstract_id = c("A1", "A1", "A2"),
#'   reviewer = c("R01", "AUTO", "AUTO"),
#'   manual_decision = c("no_match", "match", "match"),
#'   review_timestamp = c("2026-01-01", "2026-02-01", "2026-02-01"))
#' as.data.frame(dedup_decisions_for_analysis(decisions = decision_log))
#' #>   abstract_id reviewer manual_decision review_timestamp
#' #> 1          A1      R01        no_match       2026-01-01
#' #> 2          A2     AUTO           match       2026-02-01
#'
#' # 2. Between two people, the later decision counts.
#' two_people <- data.frame(
#'   abstract_id = "A1", reviewer = c("R01", "R02"),
#'   manual_decision = c("match", "no_match"),
#'   review_timestamp = c("2026-01-01", "2026-03-01"))
#' dedup_decisions_for_analysis(decisions = two_people)$manual_decision
#' #> [1] "no_match"
#'
#' # 3. A log without the needed columns stops the run.
#' refusal <- tryCatch(
#'   dedup_decisions_for_analysis(decisions = data.frame(abstract_id = "A1")),
#'   error = function(condition) conditionMessage(condition))
#' strwrap(refusal, width = 60)
#' #> [1] "dedup_decisions_for_analysis: missing columns: reviewer,"
#' #> [2] "manual_decision, review_timestamp"
dedup_decisions_for_analysis <- function(decisions) {
  stopifnot(is.data.frame(decisions))
  required <- c("abstract_id", "reviewer", "manual_decision", "review_timestamp")
  missing_cols <- setdiff(required, names(decisions))
  if (length(missing_cols) > 0) {
    stop("dedup_decisions_for_analysis: missing columns: ",
         paste(missing_cols, collapse = ", "))
  }

  human_reviewed_ids <- decisions |>
    filter(!is.na(reviewer), reviewer != "AUTO") |>
    pull(abstract_id) |>
    unique()

  decisions |>
    filter(!is.na(reviewer)) |>
    filter(!(abstract_id %in% human_reviewed_ids & reviewer == "AUTO")) |>
    group_by(abstract_id) |>
    arrange(desc(review_timestamp), .by_group = TRUE) |>
    slice(1) |>
    ungroup()
}

#' Assign final publication status
#'
#' The first rule that applies decides:
#'
#' 1. The paper came out before the congress: not published.
#' 2. A person ruled `no_match`: not published.
#' 3. The algorithm is sure (`definite`): published.
#' 4. Any ruling of `match`: published. Any ruling of `no_match`: not.
#' 5. The algorithm found nothing (`no_match`, `no_candidates`, `excluded`):
#'    not published.
#' 6. Anything else is `NA`: a probable or possible match that nobody has
#'    settled. These abstracts leave the denominator.
#'
#' The order is a methodological decision, not a detail of the code. The tests
#' assert it, so that any change is visible. See docs/OUTCOME_DEFINITION.md.
#'
#' @param results Data frame, one row per abstract, with `abstract_id`,
#'   `classification`, `best_pmid` and `months_to_pub`.
#' @param decisions_deduped Data frame. Output of
#'   `dedup_decisions_for_analysis()`, one row per abstract at most, with
#'   `abstract_id`, `reviewer`, `manual_decision` and `manual_pmid`.
#' @return `results` with `manual_decision`, `manual_pmid`, `final_published`
#'   (logical) and `final_pmid`, the reviewer's PMID where there is one and the
#'   algorithm's otherwise. Every abstract keeps a `final_pmid`, also when it
#'   does not count as published. Stops when `months_to_pub` is missing or an
#'   abstract has two decisions.
#'
#' @importFrom dplyr all_of case_when coalesce left_join mutate select
#'
#' @examples
#' # 1. The algorithm is sure of A1, a person matched A2, and nobody has
#' #    settled A3, which stays NA.
#' scored <- data.frame(
#'   abstract_id = c("A1", "A2", "A3"),
#'   classification = c("definite", "probable", "possible"),
#'   best_pmid = c("111", "222", "333"), months_to_pub = c(9, 12, 6))
#' decided <- data.frame(abstract_id = "A2", reviewer = "R01",
#'                       manual_decision = "match", manual_pmid = "999")
#' assign_final_published(results = scored, decisions_deduped = decided)[
#'   c("abstract_id", "final_published", "final_pmid")]
#' #>   abstract_id final_published final_pmid
#' #> 1          A1            TRUE        111
#' #> 2          A2            TRUE        999
#' #> 3          A3              NA        333
#'
#' # 2. A person's "no match" outranks a definite score.
#' rejected <- data.frame(abstract_id = "A1", reviewer = "R02",
#'                        manual_decision = "no_match", manual_pmid = NA)
#' assign_final_published(results = scored[1, ],
#'                        decisions_deduped = rejected)$final_published
#' #> [1] FALSE
#'
#' # 3. A paper printed before the congress never counts, whoever matched it.
#' early_paper <- transform(scored[2, ], months_to_pub = -3)
#' assign_final_published(results = early_paper,
#'                        decisions_deduped = decided)$final_published
#' #> [1] FALSE
#'
#' # 4. Two decisions for one abstract would double its row, so it stops.
#' refusal <- tryCatch(
#'   assign_final_published(results = scored,
#'                          decisions_deduped = rbind(decided, decided)),
#'   error = function(condition) conditionMessage(condition))
#' strwrap(refusal, width = 60)
#' #> [1] "assign_final_published: decisions table has 1 duplicate"
#' #> [2] "abstract_id row(s). Pass it through"
#' #> [3] "dedup_decisions_for_analysis() first."
assign_final_published <- function(results, decisions_deduped) {
  stopifnot(is.data.frame(results), "classification" %in% names(results))

  # The join below is one-to-one by contract. A decisions table carrying more
  # than one row per abstract silently multiplies cohort rows and inflates every
  # downstream count, which is the failure dedup_decisions_for_analysis() exists
  # to prevent. Fail loudly rather than returning a larger cohort than was
  # passed in. Caught by tests/testthat/test-cycle02_survival_estimand.R.
  if ("abstract_id" %in% names(decisions_deduped)) {
    n_dup <- sum(duplicated(decisions_deduped$abstract_id))
    if (n_dup > 0) {
      stop("assign_final_published: decisions table has ", n_dup,
           " duplicate abstract_id row(s). Pass it through ",
           "dedup_decisions_for_analysis() first.")
    }
  }

  join_cols <- intersect(c("abstract_id", "manual_decision", "manual_pmid",
                           "reviewer"),
                         names(decisions_deduped))

  # The pre-congress guard needs the interval. Every production caller passes a
  # table that carries it (R/05_adjudicate.R computes it); a caller that does
  # not would silently lose the rule, so fail rather than skip it.
  if (!"months_to_pub" %in% names(results)) {
    stop("assign_final_published: `results` has no months_to_pub column, so the ",
         "pre-congress exclusion cannot be applied. See docs/OUTCOME_DEFINITION.md.")
  }

  # `reviewer` is joined only so the human-versus-AUTO distinction can be made
  # below. It is dropped again unless the caller already had it, so this change
  # does not widen the analytical dataset's schema.
  reviewer_was_present <- "reviewer" %in% names(results)

  out <- results |>
    left_join(select(decisions_deduped, all_of(join_cols)), by = "abstract_id") |>
    mutate(
      # PI decision, 2026-09-05: a publication that appeared before the
      # congress cannot be a conference-to-publication conversion, and a
      # reviewer's `match` does not override that. The test is therefore the
      # FIRST branch, ahead of both `definite` and the reviewer verdict.
      #
      # It is applied to `months_to_pub`, which is the interval to the paper
      # actually credited to the abstract, measured to the print issue date
      # (PI decision, same day; see docs/OUTCOME_DEFINITION.md). Testing
      # `classification == "excluded"` instead would miss three abstracts:
      # two where a reviewer supplied a PMID other than the scored best
      # candidate, so the pre-conference penalty was computed against a paper
      # that is not the one counted, and one scored `definite` despite its
      # credited paper predating the congress by two weeks.
      #
      # A missing interval is NOT treated as pre-congress: an abstract with no
      # resolvable date is undated, not early, and the branches below decide it
      # on the evidence that does exist.
      final_published = case_when(
        !is.na(.data$months_to_pub) & .data$months_to_pub < 0 ~ FALSE,
        # PI decision, 2026-09-05: a HUMAN no_match supersedes the algorithm.
        # A person who looked at the candidate and rejected it outranks a
        # `definite` score, which is the repository's existing principle
        # (human outranks AUTO in dedup_decisions_for_analysis) applied one
        # level further.
        #
        # Deliberately restricted to human decisions. An AUTO row is a prefill
        # of the algorithm's own verdict, so an AUTO no_match sitting against a
        # `definite` classification is the algorithm contradicting itself, and
        # in every such case here the AUTO note records a superseded
        # vocabulary (`classification=reject`) from an earlier scoring run. The
        # current classification is authoritative over its own fossil; a human
        # is authoritative over both.
        .data$manual_decision == "no_match" &
          !is.na(.data$reviewer) & .data$reviewer != "AUTO" ~ FALSE,
        classification == "definite" ~ TRUE,
        manual_decision == "match" ~ TRUE,
        manual_decision == "no_match" ~ FALSE,
        classification %in% c("no_match", "no_candidates", "excluded") ~ FALSE,
        TRUE ~ NA
      ),
      final_pmid = if ("manual_pmid" %in% names(results) ||
                       "manual_pmid" %in% join_cols) {
        coalesce(.data$manual_pmid, .data$best_pmid)
      } else {
        .data$best_pmid
      }
    )

  if (!reviewer_was_present && "reviewer" %in% names(out)) {
    out <- select(out, -"reviewer")
  }
  out
}

#' Summarise the publication rate and its denominator
#'
#' The denominator is the cohort minus unresolved abstracts, not the cohort.
#' Reporting only the cohort alongside the rate makes the figure impossible to
#' reconstruct, which is what `aim1_publication_rate.csv` did.
#'
#' @param results_with_fp Data frame, one row per abstract, with logical
#'   `final_published`. `NA` marks an unresolved abstract.
#' @return One-row tibble: n_cohort, n_pending, n_evaluated, n_published,
#'   n_not_published, publication_rate.
#'
#' @importFrom tibble tibble
#'
#' @examples
#' # 1. Two published, one not, and one unresolved, which leaves the denominator.
#' settled <- data.frame(final_published = c(TRUE, TRUE, FALSE, NA))
#' rate_table <- publication_rate_summary(results_with_fp = settled)
#' as.data.frame(rate_table[c("n_cohort", "n_evaluated", "n_published")])
#' #>   n_cohort n_evaluated n_published
#' #> 1        4           3           2
#' round(rate_table$publication_rate, 3)
#' #> [1] 0.667
#'
#' # 2. The committed headline: 170 of 1,051, with 55 unresolved.
#' headline <- data.frame(final_published = rep(c(TRUE, FALSE, NA),
#'                                              times = c(170, 881, 55)))
#' round(100 * publication_rate_summary(
#'   results_with_fp = headline)$publication_rate, 1)
#' #> [1] 16.2
#'
#' # 3. Nothing evaluated yet: the rate is NA, not zero.
#' unsettled <- data.frame(final_published = NA)
#' publication_rate_summary(results_with_fp = unsettled)$publication_rate
#' #> [1] NA
publication_rate_summary <- function(results_with_fp) {
  stopifnot("final_published" %in% names(results_with_fp))

  n_cohort    <- nrow(results_with_fp)
  n_pending   <- sum(is.na(results_with_fp$final_published))
  n_evaluated <- n_cohort - n_pending
  n_published <- sum(results_with_fp$final_published, na.rm = TRUE)

  tibble::tibble(
    n_cohort         = n_cohort,
    n_pending        = n_pending,
    n_evaluated      = n_evaluated,
    n_published      = n_published,
    n_not_published  = n_evaluated - n_published,
    publication_rate = if (n_evaluated == 0) NA_real_ else n_published / n_evaluated
  )
}

#' Apply the pre-congress exclusion to an already-assigned outcome
#'
#' PI decision, 2026-09-05: a publication that appeared before the congress
#' cannot be a conference-to-publication conversion, and neither a `definite`
#' classification nor a reviewer's `match` overrides that.
#'
#' `assign_final_published()` applies the same rule, but it can only see the
#' interval its input carries. R/05_adjudicate.R joins publication metadata on
#' `best_pmid` and runs before the reviewer decisions are read, so where a
#' reviewer supplied a different PMID the interval at that point describes the
#' algorithm's candidate rather than the paper being credited, and is sometimes
#' missing altogether. R/06_analyze_results.R re-joins on `final_pmid`, and only
#' after that is the interval the one the rule is about. This function is how
#' the rule gets applied to it.
#'
#' Two abstracts depend on this. AAGL2018_002 and AAGL2018_019 carry a reviewer
#' PMID whose `best_pmid` had no date, so the interval reaching
#' `assign_final_published()` is NA and the rule cannot fire; after the refresh
#' both resolve to 10.3 months before their congress.
#'
#' @param results Data frame with logical `final_published`, and with
#'   `months_to_pub` measured to the paper that is credited.
#' @return The same table with `final_published` set FALSE wherever the credited
#'   publication predates the congress. A missing interval is left alone: an
#'   abstract with no resolvable date is undated, not early.
#'
#' @examples
#' # 1. A paper printed 10.3 months before its congress stops counting.
#' credited <- data.frame(abstract_id = c("A1", "A2"),
#'                        final_published = c(TRUE, TRUE),
#'                        months_to_pub = c(-10.3, 8))
#' apply_pre_congress_exclusion(results = credited)
#' #>   abstract_id final_published months_to_pub
#' #> 1          A1           FALSE         -10.3
#' #> 2          A2            TRUE           8.0
#'
#' # 2. A paper with no date is undated, not early, so it still counts.
#' undated <- transform(credited, months_to_pub = NA_real_)
#' apply_pre_congress_exclusion(results = undated)$final_published
#' #> [1] TRUE TRUE
#'
#' # 3. The interval has to be there.
#' tryCatch(
#'   apply_pre_congress_exclusion(results = credited["final_published"]),
#'   error = function(condition) conditionMessage(condition))
#' #> [1] "apply_pre_congress_exclusion: needs final_published and months_to_pub"
apply_pre_congress_exclusion <- function(results) {
  stopifnot(is.data.frame(results))
  if (!all(c("final_published", "months_to_pub") %in% names(results))) {
    stop("apply_pre_congress_exclusion: needs final_published and months_to_pub")
  }
  pre <- !is.na(results$months_to_pub) & results$months_to_pub < 0
  results$final_published[pre] <- FALSE
  results
}

#' Adopt the outcome R/06_analyze_results.R settled on
#'
#' R/07_make_tables.R and R/08_make_figures.R recompute the outcome from
#' `abstracts_with_matches.csv` through the same cascade, which was intended to
#' stop them drifting from the analysis. It does not quite: 06 refreshes
#' `months_to_pub` against the credited PMID before applying the pre-congress
#' exclusion, and 07 and 08 do not, so an abstract can be unpublished in the
#' analysis and published in the tables.
#'
#' They run after 06 in `00_run_all.R`, so the settled outcome is available on
#' disk. Adopting it is what "cannot drift" actually requires.
#'
#' @param results Data frame, one row per abstract, with `abstract_id`. Its
#'   `final_published`, `final_pmid` and `months_to_pub` columns are replaced
#'   where the file has a value.
#' @param fad_path Character scalar. Path of the analytical dataset. Defaults to
#'   `output/final_analytical_dataset.csv`.
#' @return `results` with `final_published` and `final_pmid` taken from the
#'   analytical dataset where it exists, unchanged otherwise.
#'
#' @importFrom dplyr coalesce distinct left_join
#' @importFrom readr read_csv
#'
#' @examples
#' # 1. The analysis settled A1 as unpublished. The table takes that over.
#' settled_path <- tempfile(fileext = ".csv")
#' write.csv(data.frame(abstract_id = "A1", final_published = FALSE),
#'           settled_path, row.names = FALSE)
#' recomputed <- data.frame(abstract_id = c("A1", "A2"),
#'                          final_published = c(TRUE, TRUE))
#' adopt_analysis_outcome(results = recomputed, fad_path = settled_path)
#' #>   abstract_id final_published
#' #> 1          A1           FALSE
#' #> 2          A2            TRUE
#'
#' # 2. The number of rows never changes, even if the file repeats an abstract.
#' write.csv(data.frame(abstract_id = c("A1", "A1"), final_published = FALSE),
#'           settled_path, row.names = FALSE)
#' nrow(adopt_analysis_outcome(results = recomputed, fad_path = settled_path))
#' #> [1] 2
#'
#' # 3. Before the analysis has run there is no file, and nothing changes.
#' identical(adopt_analysis_outcome(results = recomputed,
#'                                  fad_path = "not_written_yet.csv"),
#'           recomputed)
#' #> [1] TRUE
adopt_analysis_outcome <- function(results,
                                   fad_path = here::here("output", "final_analytical_dataset.csv")) {
  if (!file.exists(fad_path)) return(results)
  auth <- readr::read_csv(fad_path, show_col_types = FALSE)
  if (!all(c("abstract_id", "final_published") %in% names(auth))) return(results)

  keep <- intersect(c("abstract_id", "final_published", "final_pmid", "months_to_pub"),
                    names(auth))
  auth <- dplyr::distinct(auth[, keep, drop = FALSE], .data$abstract_id, .keep_all = TRUE)
  names(auth)[names(auth) != "abstract_id"] <-
    paste0(".auth_", names(auth)[names(auth) != "abstract_id"])

  n_before <- nrow(results)
  out <- dplyr::left_join(results, auth, by = "abstract_id")
  if (nrow(out) != n_before) {
    stop("adopt_analysis_outcome: join changed the row count")
  }
  for (col in setdiff(names(auth), "abstract_id")) {
    target <- sub("^\\.auth_", "", col)
    if (target %in% names(out)) {
      out[[target]] <- dplyr::coalesce(out[[col]], out[[target]])
    }
    out[[col]] <- NULL
  }
  out
}
