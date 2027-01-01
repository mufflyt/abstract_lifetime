# 02f_restore_fetched_fields.R - put the saved abstract texts and affiliations back
#
# 02b, 02c and the affiliation step fetched them from PubMed and ScienceDirect.
# ScienceDirect blocks the scraper today, so a rerun takes the saved copy. Run it
# after 02_clean_abstracts.R and before 02d_rederive_predictors.R.
#
# Reads:  data/processed/abstracts_cleaned.csv,
#         data/saved_inputs/fetched_abstract_fields.csv
# Writes: data/processed/abstracts_cleaned.csv (`abstract_text` and
#         `affiliation_raw` only)
# Needs:  nothing else
# Run:    Rscript R/02f_restore_fetched_fields.R

library(here)
library(readr)
library(cli)

source(here("R", "utils_saved_inputs.R"))

cli_h2("Saved abstract texts and affiliations")

cleaned_path <- here("data", "processed", "abstracts_cleaned.csv")
restored_abstracts <- restore_fetched_fields(
  read_csv(cleaned_path, show_col_types = FALSE),
  read_csv(here("data", "saved_inputs", "fetched_abstract_fields.csv"),
           show_col_types = FALSE))
write_csv(restored_abstracts, cleaned_path)
cli_alert_success("Updated {cleaned_path}")
