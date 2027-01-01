# 02e_full_author_counts.R - count all authors of each abstract
#
# ScienceDirect's listing cuts long author lists to five names, so 336 of the
# 1,106 abstracts had a count that was too low. This step looks up the whole
# list in OpenAlex by the abstract's DOI. 06_analyze_results.R and
# 07_make_tables.R then use it through use_full_author_counts().
#
# The count is that of the abstract, never of the paper it became. Names are not
# taken over, because the search and the scores rest on the names already there.
#
# When the file covers the cohort, nothing is requested. Delete it to ask again.
#
# Reads:  data/processed/abstracts_cleaned.csv,
#         data/processed/openalex_author_counts.csv (when there is one)
# Writes: data/processed/openalex_author_counts.csv
# Needs:  network access to OpenAlex, and the openalexR package
# Run:    Rscript R/02e_full_author_counts.R

source(here::here("R", "utils_author_counts.R"))

counts_path <- here::here("data", "processed", "openalex_author_counts.csv")
cohort_dois <- readr::read_csv(
  here::here("data", "processed", "abstracts_cleaned.csv"),
  show_col_types = FALSE) |>
  dplyr::select("abstract_id", "doi")

counted_ids <- if (file.exists(counts_path)) {
  readr::read_csv(counts_path, show_col_types = FALSE)$abstract_id
} else {
  character()
}

if (setequal(counted_ids, cohort_dois$abstract_id)) {
  say_author_counts(TRUE, "%s already covers all %d abstracts", counts_path,
                    length(counted_ids))
} else {
  author_counts <- fetch_author_counts(cohort_dois)
  readr::write_csv(author_counts, counts_path)
  say_author_counts(TRUE, "wrote %d rows to %s", nrow(author_counts),
                    counts_path)
}
