# 05_adjudicate.R - attach the chosen paper and list what to review
#
# Adds the paper's title, journal and date, and the months from congress to
# publication. These stay empty when the candidate is not credible. Columns
# that later steps added to an earlier version of the output are carried over
# (docs/FAILURE_MODES.md F10).
#
# The review list holds every probable and possible match, and every tie.
#
# Reads:  config.yml, data/processed/abstracts_cleaned.csv,
#         data/processed/match_scores.csv,
#         data/processed/pubmed_candidates.csv,
#         output/abstracts_with_matches.csv (from an earlier run, when there
#         is one)
# Writes: output/abstracts_with_matches.csv, output/manual_review_queue.csv
# Needs:  pubmed_candidates.csv, which is too large for git
# Run:    Rscript R/05_adjudicate.R

library(here)
library(readr)
library(dplyr)
library(cli)
library(config)
source(here("R", "utils_congresses.R"))

cfg <- config::get(file = here("config.yml"))

cli_h2("Adjudicating Matches")

# Load data
abstracts <- read_csv(here("data", "processed", "abstracts_cleaned.csv"), show_col_types = FALSE)
scores <- read_csv(here("data", "processed", "match_scores.csv"), show_col_types = FALSE)
candidates <- read_csv(here("data", "processed", "pubmed_candidates.csv"), show_col_types = FALSE)

# Join abstracts with their best matches
results <- abstracts |>
  left_join(scores |> mutate(best_pmid = as.character(best_pmid)), by = "abstract_id") |>
  left_join(
    candidates |>
      mutate(pmid = as.character(pmid)) |>
      select(pmid, pub_title, pub_journal, pub_year, pub_month, pub_doi,
             pub_first_author, pub_last_author) |>
      distinct(pmid, .keep_all = TRUE),
    by = c("best_pmid" = "pmid")
  )

# Compute time to publication for accepted matches
results <- results |>
  mutate(
    pub_month_num = case_when(
      !is.na(suppressWarnings(as.integer(pub_month))) ~ as.integer(pub_month),
      pub_month %in% month.abb ~ match(pub_month, month.abb),
      TRUE ~ 1L
    ),
    pub_date = if_else(
      !is.na(pub_year),
      as.Date(sprintf("%s-%02d-01", pub_year, pub_month_num)),
      as.Date(NA)
    ),
    conference_date = conference_date_for(congress_year, cfg),
    months_to_pub = as.numeric(difftime(pub_date, conference_date, units = "days")) / 30.44
  )

# --- Output files ---

# 1. Full results with matches (including score breakdown)
score_component_cols <- c("title_sim", "title_pts", "abstract_pts",
                          "first_au_pts", "last_au_pts", "coauthor_pts",
                          "team_bonus", "journal_pts", "keyword_pts",
                          "date_pts", "no_text_penalty")
# Only include score columns that exist
available_score_cols <- intersect(score_component_cols, names(results))

# Pre-conference publications: the CANDIDATE is invalid, the ABSTRACT is not.
#
# A classification of "excluded" means the best-scoring candidate was published
# BEFORE the conference, so it cannot be that abstract's conference-to-
# publication conversion. That is a fact about the candidate. It says nothing
# about the abstract's eligibility for the study.
#
# This previously dropped the abstract from the cohort entirely:
#
#   results <- results |> filter(classification != "excluded")
#
# Those abstracts are non-events — no valid post-conference publication was
# found for them — so removing them took non-events out of the denominator and
# inflated the reported publication rate (17.2% against 16.6% retained). The
# Cochrane MR000005 denominator is abstracts PRESENTED, not abstracts for which
# a valid candidate was located, so they are now retained and counted as
# unpublished. Every downstream consumer already maps "excluded" to
# published = FALSE (06_analyze_results.R, 07_make_tables.R, 08_make_figures.R,
# and the Shiny app), so retention is what those scripts were written to expect.
#
# Publication fields are left populated for these rows. They describe the
# pre-conference paper that triggered the exclusion, which is the evidence for
# the decision, and months_to_pub is negative by construction. Nothing consumes
# months_to_pub without first gating on the published flag.
n_excluded <- sum(results$classification == "excluded", na.rm = TRUE)
if (n_excluded > 0) {
  cli_alert_info(
    "Retaining {n_excluded} abstracts whose best candidate predates the \\
     conference; counted as unpublished"
  )
}

results_out <- results |>
  select(
    abstract_id, any_of("congress_year"), title,
    first_author_normalized, last_author_normalized,
    author_count, is_rct, sample_size, is_academic, is_us_based,
    any_of(c("session_type", "study_design", "is_multicenter",
             "has_funding", "stat_sig_reported",
             "has_numeric_results", "is_database_study", "has_industry",
             "has_trial_registration", "has_irb_statement",
             "abstract_word_count",
             # authors_truncated is computed at 02_clean_abstracts.R:74 and used
             # there to suppress last-author credit, then was dropped here. With
             # it gone nothing downstream can tell a censored author list from a
             # genuinely short one, so author_count and n_authors read as real
             # distributions rather than values capped by the ScienceDirect
             # listing. Same omission-from-this-select failure as
             # result_positivity below.
             "authors_truncated",
             # result_positivity was dropped from this select at some point, so
             # the Aim 5 publication-bias block in 06_analyze_results.R has been
             # gated off since 2026-04-17 and output/aim5_publication_bias.csv
             # went stale rather than being regenerated. See
             # docs/FAILURE_MODES.md F15.
             "result_positivity",
             "research_category", "primary_procedure")),
    best_pmid, best_score, classification, has_tie, n_candidates,
    all_of(available_score_cols),
    pub_title, pub_journal, pub_year, pub_doi, pub_first_author,
    months_to_pub
  )

# Blank publication-level fields for no_match/possible/no_candidates —
# these come from a wrong candidate, not the abstract's actual publication.
pub_cols <- c("pub_title", "pub_journal", "pub_year", "pub_doi",
              "pub_first_author", "months_to_pub")
wrong <- results_out$classification %in% c("no_match", "no_candidates", "possible")
for (col in intersect(pub_cols, names(results_out))) {
  results_out[[col]][wrong] <- NA
}
cli_alert_info("Blanked pub fields for {sum(wrong)} no_match/possible abstracts")

# Carry forward enrichment columns.
#
# This script REBUILDS output/abstracts_with_matches.csv from scratch with the
# 45 columns above. Six later stages (09b, 09_enrich_authors, 09c, 09d, 09e,
# 10e) add ~40 more to the same file in place. Re-running step 5 alone - the
# obvious thing to do after changing a threshold - therefore used to delete
# every publication-type, author, citation, ORCID and demographic column, and
# 06_analyze_results.R would then silently drop those terms from the Cox and
# logistic models because it selects predictors with intersect(). See
# docs/FAILURE_MODES.md F10.
#
# Columns the enrichment stages own are re-joined here on abstract_id. They are
# refreshed by those stages on a full run; this only stops a partial run from
# destroying them.
matches_path <- here("output", "abstracts_with_matches.csv")
if (file.exists(matches_path)) {
  previous <- read_csv(matches_path, show_col_types = FALSE)
  carry <- setdiff(names(previous), names(results_out))
  if ("abstract_id" %in% names(previous) && length(carry) > 0) {
    results_out <- results_out |>
      left_join(previous |> select(abstract_id, all_of(carry)), by = "abstract_id")
    cli_alert_info(
      "Carried forward {length(carry)} enrichment column{?s} from the previous \
       run: {.field {utils::head(carry, 6)}}{if (length(carry) > 6) ', ...' else ''}"
    )
  }
}

write_csv(results_out, matches_path)
cli_alert_success("Full results: output/abstracts_with_matches.csv")

# 2. Manual review queue (probable + possible + ties need human adjudication)
review_queue <- results |>
  filter(classification %in% c("probable", "possible") | has_tie) |>
  select(
    abstract_id, title, first_author_normalized,
    abstract_objective, abstract_conclusion,
    best_pmid, best_score, has_tie, n_candidates,
    all_of(available_score_cols),
    pub_title, pub_journal, pub_doi
  )

write_csv(review_queue, here("output", "manual_review_queue.csv"))
cli_alert_success("Manual review queue ({nrow(review_queue)} abstracts): output/manual_review_queue.csv")

# 3. Summary
cli_h3("Adjudication Summary")
cli_alert_info("Total abstracts: {nrow(results)}")
cli_alert_info("Definite matches: {sum(results$classification == 'definite', na.rm = TRUE)}")
cli_alert_info("Probable (review needed): {sum(results$classification == 'probable', na.rm = TRUE)}")
cli_alert_info("Possible (weak evidence): {sum(results$classification == 'possible', na.rm = TRUE)}")
cli_alert_info("No match: {sum(results$classification %in% c('no_match', 'no_candidates'), na.rm = TRUE)}")
cli_alert_info("Excluded (pre-conference): {sum(results$classification == 'excluded', na.rm = TRUE)}")

accepted <- results |> filter(classification == "definite")
if (nrow(accepted) > 0) {
  cli_alert_info("Median months to publication (definite): {round(median(accepted$months_to_pub, na.rm = TRUE), 1)}")
}
