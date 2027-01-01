#!/usr/bin/env Rscript
# check_data_contract.R - check the tables against the data contract
#
# Exit:   0 clean, 1 violations found.
#
# The report is written even when it is empty, so that "no violations" is a
# recorded fact and not a missing file.
#
# Reads:  config/data_contract.yml, and the tables it names
# Writes: output/data_contract_violations.csv, output/data_contract_reports/
# Needs:  the pointblank package
# Run:    Rscript scripts/check_data_contract.R

suppressPackageStartupMessages({library(here); library(readr); library(cli); library(yaml)})
source(here("R", "utils_data_contract.R"))

v <- validate_data_contract(here("config", "data_contract.yml"),
                            report_dir = here("output", "data_contract_reports"))
out <- here("output", "data_contract_violations.csv")
write_csv(v, out)

if (nrow(v) == 0) {
  cli_alert_success("Row-level data contract holds; report written to {.path {out}}")
  quit(save = "no", status = 0)
}

cli_alert_danger("{nrow(v)} row-level contract violation(s)")
print(utils::head(as.data.frame(v), 20))
cli_alert_info("Full report: {.path {out}}")
quit(save = "no", status = 1)
