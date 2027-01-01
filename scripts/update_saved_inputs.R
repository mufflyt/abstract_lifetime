#!/usr/bin/env Rscript
# update_saved_inputs.R - save what a new ruling or a new search needs
#
# A rerun takes everything from outside from data/saved_inputs/. This adds what
# is missing there and never changes a row that is there:
#   - the details of each paper that is a best candidate or was entered by a
#     reviewer, from PubMed
#   - which of the saved PubMed searches return that paper
#   - the text and affiliation of each abstract that is new.
# Run it after new rulings, and after a new search. It only asks PubMed when a
# paper is missing.
#
# Reads:  config.yml, data/saved_inputs/linked_papers.csv,
#         data/saved_inputs/fetched_abstract_fields.csv,
#         data/processed/abstracts_cleaned.csv, data/processed/match_scores.csv,
#         data/saved_inputs/pubmed_search_hits.csv,
#         data/processed/pubmed_strategy_results.csv,
#         output/manual_review_decisions.csv
# Writes: data/saved_inputs/linked_papers.csv,
#         data/saved_inputs/pubmed_search_hits.csv,
#         data/saved_inputs/fetched_abstract_fields.csv
# Needs:  network access to PubMed when a paper is missing. ENTREZ_KEY makes it
#         faster
# Run:    Rscript scripts/update_saved_inputs.R

suppressPackageStartupMessages({
  library(here); library(dplyr); library(readr); library(cli)
})

source(here("R", "utils_pubmed.R"))
source(here("R", "utils_saved_inputs.R"))
study_config <- config::get(file = here("config.yml"))

as_text <- cols(.default = col_character())

cli_h2("Saved details of the linked papers")
papers_path <- here("data", "saved_inputs", "linked_papers.csv")
saved_papers <- read_csv(papers_path, col_types = as_text)
best_candidates <- read_csv(here("data", "processed", "match_scores.csv"),
                            col_types = as_text)$best_pmid
reviewer_papers <- read_csv(here("output", "manual_review_decisions.csv"),
                            col_types = as_text)$manual_pmid
wanted_pmids <- setdiff(
  grep("^[0-9]+$", c(best_candidates, reviewer_papers), value = TRUE),
  saved_papers$pmid)
cli_alert_info("{nrow(saved_papers)} papers saved, {length(wanted_pmids)} missing")

if (length(wanted_pmids) > 0) {
  new_papers <- purrr::map(
    split(wanted_pmids, ceiling(seq_along(wanted_pmids) / 100)),
    function(pmid_batch) {
      parse_pubmed_xml(rentrez::entrez_fetch(db = "pubmed", id = pmid_batch,
                                             rettype = "xml"))
    }) |>
    bind_rows() |>
    mutate(across(everything(), as.character),
           fetched = as.character(Sys.Date())) |>
    select(any_of(names(saved_papers)))
  not_found <- setdiff(wanted_pmids, new_papers$pmid)
  if (length(not_found) > 0) {
    cli_alert_warning("PubMed has no record for {.val {not_found}}")
  }
  bind_rows(saved_papers, new_papers) |>
    distinct(pmid, .keep_all = TRUE) |>
    arrange(as.numeric(pmid)) |>
    write_csv(papers_path)
  cli_alert_success("Added {nrow(new_papers)} paper{?s} to {papers_path}")
}

cli_h2("PubMed searches that return each paper a reviewer confirmed")
hits_path <- here("data", "saved_inputs", "pubmed_search_hits.csv")
saved_hits <- read_csv(hits_path, col_types = as_text)
confirmed_papers <- read_csv(here("output", "manual_review_decisions.csv"),
                             col_types = as_text) |>
  filter(manual_decision == "match") |>
  left_join(read_csv(here("data", "processed", "match_scores.csv"),
                     col_types = as_text) |>
              select(abstract_id, best_candidate = best_pmid),
            by = "abstract_id") |>
  transmute(abstract_id, pmid = coalesce(manual_pmid, best_candidate)) |>
  filter(grepl("^[0-9]+$", pmid)) |>
  distinct() |>
  anti_join(saved_hits, by = c("abstract_id", "pmid"))
cli_alert_info("{nrow(confirmed_papers)} paper{?s} not asked about yet")
if (nrow(confirmed_papers) > 0) {
  new_hits <- repeat_saved_searches(
    confirmed_papers,
    read_csv(here("data", "processed", "pubmed_strategy_results.csv"),
             col_types = as_text),
    ask_pubmed = function(query) {
      answer <- rate_limited_search(
        query, retmax = study_config$pubmed$max_results_per_query,
        cfg = study_config)
      if (is.null(answer)) stop("PubMed did not answer. Run this again.")
      as.character(answer$ids)
    })
  bind_rows(saved_hits, mutate(new_hits, found = as.character(found),
                               checked = as.character(Sys.Date()))) |>
    arrange(abstract_id, pmid) |>
    write_csv(hits_path)
  cli_alert_success("Added {nrow(new_hits)} search{?es} to {hits_path}")
}

cli_h2("Saved texts and affiliations of the abstracts")
fields_path <- here("data", "saved_inputs", "fetched_abstract_fields.csv")
saved_fields <- read_csv(fields_path, col_types = as_text)
new_abstracts <- read_csv(here("data", "processed", "abstracts_cleaned.csv"),
                          col_types = as_text) |>
  select(all_of(names(saved_fields))) |>
  anti_join(saved_fields, by = "abstract_id")
cli_alert_info("{nrow(saved_fields)} abstracts saved, {nrow(new_abstracts)} missing")
if (nrow(new_abstracts) > 0) {
  write_csv(bind_rows(saved_fields, new_abstracts), fields_path)
  cli_alert_success("Added {nrow(new_abstracts)} abstract{?s} to {fields_path}")
}
