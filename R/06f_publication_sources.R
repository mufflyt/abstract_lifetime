# 06f_publication_sources.R - where the published papers were found
#
# For each abstract counted as published, asks which searches returned its paper
# and draws the answer as an UpSet chart. A paper that no search had offered for
# scoring was found by a reviewer, by hand.
#
# The searches were not all used alike, so the chart says on which abstracts each
# was used. OpenAlex answered nothing for 2016 and 2020 in April 2026 and little
# for 2019. Those abstracts were searched again on 2026-12-31 with another
# OpenAlex search, which is left out: it ran after these papers were confirmed.
#
# Reads:  output/final_analytical_dataset.csv,
#         data/saved_inputs/linked_papers.csv,
#         data/saved_inputs/pubmed_search_hits.csv,
#         data/processed/europmc_candidates.csv,
#         data/processed/semantic_scholar_candidates.csv,
#         data/processed/openalex_candidates.csv,
#         data/processed/crossref_candidates.csv,
#         data/processed/match_scores_detailed.rds
# Writes: output/publication_sources.csv,
#         output/publication_source_combinations.csv,
#         output/figures/publication_sources.{png,pdf,tiff}
# Needs:  a row in pubmed_search_hits.csv for every paper counted as published.
#         scripts/update_saved_inputs.R adds the missing ones
# Run:    Rscript R/06f_publication_sources.R

library(here)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(cli)

source(here("R", "utils_source_chart.R"))
source(here("R", "utils_chance_report.R"))

cli_h2("Where the published papers were found")

as_text <- cols(.default = col_character())
study_abstracts <- read_csv(here("output", "final_analytical_dataset.csv"),
                            show_col_types = FALSE)
paper_dois <- read_csv(here("data", "saved_inputs", "linked_papers.csv"),
                       col_types = as_text) |>
  select(pmid, doi = pub_doi)
published_papers <- study_abstracts |>
  filter(final_published) |>
  transmute(abstract_id, pmid = as.character(final_pmid)) |>
  left_join(paper_dois, by = "pmid")
cli_alert_info("Input: {nrow(published_papers)} abstracts counted as published")

pubmed_hits <- read_csv(here("data", "saved_inputs", "pubmed_search_hits.csv"),
                        col_types = as_text)
never_asked <- anti_join(published_papers, pubmed_hits,
                         by = c("abstract_id", "pmid"))
if (nrow(never_asked) > 0) {
  stop("PubMed was not asked about ", nrow(never_asked), " published paper(s): ",
       paste(head(never_asked$abstract_id, 5), collapse = ", "),
       ". Run Rscript scripts/update_saved_inputs.R", call. = FALSE)
}

#' Read the abstract and paper numbers that one search returned
#' @param file_name Name of the file in data/processed/.
#' @return A tibble with `abstract_id` and `pmid`, `doi` or both.
#' @noRd
read_returned_papers <- function(file_name) {
  read_csv(here("data", "processed", file_name), col_types = as_text) |>
    select(abstract_id, any_of(c("pmid", "doi")))
}

scored_papers <- readRDS(
  here("data", "processed", "match_scores_detailed.rds")) |>
  filter(!map_lgl(score_details, is.null)) |>
  transmute(abstract_id,
            pmid = map(score_details, \(scores) as.character(scores$pmid))) |>
  unnest(pmid)

returned_by_source <- list(
  "PubMed" = filter(pubmed_hits, found == "TRUE"),
  "Europe PMC" = read_returned_papers("europmc_candidates.csv"),
  "Semantic Scholar" = read_returned_papers("semantic_scholar_candidates.csv"),
  "OpenAlex" = read_returned_papers("openalex_candidates.csv"),
  "CrossRef" = read_returned_papers("crossref_candidates.csv"),
  "Reviewer, by hand" = anti_join(published_papers, scored_papers,
                                  by = c("abstract_id", "pmid")))
paper_sources <- find_paper_sources(published_papers, returned_by_source)

n_abstracts <- format(nrow(study_abstracts), big.mark = ",")
source_notes <- setNames(
  c(sprintf("all %s abstracts", n_abstracts),
    sprintf("all %s abstracts", n_abstracts),
    sprintf("all %s abstracts", n_abstracts),
    "no answers for 2016 and 2020, few for 2019",
    "only abstracts with few PubMed results",
    "only where the searches offered no match"),
  names(returned_by_source))

source_combinations <- count_source_combinations(paper_sources,
                                                 names(returned_by_source))
write_csv(paper_sources, here("output", "publication_sources.csv"))
write_csv(source_combinations,
          here("output", "publication_source_combinations.csv"))
cli_alert_success("Saved {nrow(paper_sources)} papers to output/publication_sources.csv")
print(as.data.frame(source_combinations))

source_chart <- draw_source_chart(
  paper_sources, source_notes, main_source = "PubMed",
  chart_title = "Where the papers of the %d published AAGL abstracts were found",
  note_below = paste(strwrap(paste0(
    "AAGL congress abstracts, 2012 to 2023. Counts only the ",
    nrow(paper_sources), " abstracts confirmed as published so far; likely ",
    "matches that wait for a reviewer are not included. OpenAlex, CrossRef and ",
    "the reviewers covered fewer abstracts, so their totals cannot be compared ",
    "with the others."), 150), collapse = "\n"))
save_journal_figure(source_chart, here("output", "figures"),
                    "publication_sources", height = 6.5, width = 10.5)
chart_files <- here("output", "figures", c(
  "publication_sources.png", "publication_sources.pdf",
  "publication_sources.tiff"))
stopifnot(all(file.exists(chart_files)))
cli_alert_success("Saved the chart to {chart_files[1]}")
