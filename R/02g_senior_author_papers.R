# 02g_senior_author_papers.R - count the senior author's earlier papers
#
# For each abstract, how many papers in PubMed its last author had before the
# year of the congress. 06g_senior_author.R uses it. OpenAlex tells who the last
# author is and which papers that person wrote. It can split one person into two,
# so a 0 may be a person whose papers stand under another id.
#
# When the file covers the study, nothing is requested. Delete it to ask again.
# Later answers can differ, because OpenAlex keeps sorting its authors.
#
# Reads:  data/processed/abstracts_cleaned.csv,
#         data/saved_inputs/senior_author_papers.csv (when there is one)
# Writes: data/saved_inputs/senior_author_papers.csv
# Needs:  network access to OpenAlex, and the openalexR package
# Run:    Rscript R/02g_senior_author_papers.R

source(here::here("R", "utils_senior_author.R"))

papers_path <- here::here("data", "saved_inputs", "senior_author_papers.csv")
study_abstracts <- readr::read_csv(
  here::here("data", "processed", "abstracts_cleaned.csv"),
  show_col_types = FALSE) |>
  dplyr::select("abstract_id", "doi", "congress_year")

counted_ids <- if (file.exists(papers_path)) {
  readr::read_csv(papers_path, show_col_types = FALSE)$abstract_id
} else {
  character()
}

if (setequal(counted_ids, study_abstracts$abstract_id)) {
  say_senior_author(TRUE, "%s already covers all %d abstracts", papers_path,
                    length(counted_ids))
} else {
  senior_papers <- fetch_senior_author_papers(study_abstracts)
  readr::write_csv(senior_papers, papers_path)
  say_senior_author(TRUE, "wrote %d rows to %s", nrow(senior_papers),
                    papers_path)
}
