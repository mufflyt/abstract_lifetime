# script_docs_hall_of_shame.R - a header that no longer matches its code
#
# Never run. test-script_docs.R reads it as if it were a script and requires
# each defect to be reported.
#
# Reads:  data/processed/file_the_code_dropped.csv
# Needs:  nothing else
# Run:    Rscript scripts/its_old_name.R

shame <- readr::read_csv(here::here("data", "processed", "unmentioned.csv"))
readr::write_csv(shame, here::here("output", "also_unmentioned.csv"))
