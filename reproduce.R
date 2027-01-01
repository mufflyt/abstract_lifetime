#!/usr/bin/env Rscript
# reproduce.R - rebuild every result and compare it with the saved one
#
# Start here to check the study. It copies the project to reproduction/, leaves
# out everything that git does not hold, runs every step that calculates
# something, and compares each table with the saved one. Your own files are not
# touched. It ends with an error when a table differs.
#
# It does not search again. Searches, downloads and the decisions of the
# reviewers cannot be repeated exactly, so a rerun takes them from saved files.
# docs/REPRODUCIBILITY.md lists them.
#
# Add --accept to copy the rebuilt tables and figures over the saved ones. Do
# that after new rulings, when the results are meant to change.
#
# Reads:  docs/pipeline_manifest.yml for the list of results, and a copy of the
#         whole project, from which the steps read. Two tables are rebuilt from
#         an earlier version of themselves: data/processed/abstracts_cleaned.csv
#         and output/abstracts_with_matches.csv. One is compared less strictly:
#         output/congress_year_model.csv
# Writes: reproduction/ (not in git) and, with --accept, data/processed/,
#         data/validation/ and output/
# Needs:  the packages in renv.lock. No network access
# Run:    Rscript reproduce.R

library(here)
library(purrr)
library(cli)

source(here("R", "utils_reproduction.R"))

accept_results <- "--accept" %in% commandArgs(trailingOnly = TRUE)
rebuilt_folder <- here("reproduction")

steps <- c(
  "R/02_clean_abstracts.R",
  "R/02f_restore_fetched_fields.R",
  "R/02d_rederive_predictors.R",
  "R/05_adjudicate.R",
  "R/09e_fidelity_checks.R",
  "R/06_analyze_results.R",
  "R/06d_model_stability.R",
  "R/06e_publication_models.R",
  "R/06f_publication_sources.R",
  "R/06b_missingness.R",
  "R/validation_gold_standard.R",
  "R/10_interrater.R",
  "R/07_make_tables.R",
  "R/08_make_figures.R",
  "R/strobe_flowchart.R")

cli_h1("Rebuilding the results")

cli_h2("A copy with only what git holds")
project_files <- system2(
  "git", c("-C", shQuote(here()), "ls-files", "--cached", "--others",
           "--exclude-standard"), stdout = TRUE)
project_files <- project_files[file.exists(here(project_files))]
if (length(project_files) == 0) {
  stop("git lists no files here. Run this in a clone of the repository.")
}
unlink(rebuilt_folder, recursive = TRUE)
walk(unique(dirname(file.path(rebuilt_folder, project_files))), dir.create,
     recursive = TRUE, showWarnings = FALSE)
stopifnot(all(file.copy(here(project_files),
                        file.path(rebuilt_folder, project_files))))
cli_alert_success("Copied {length(project_files)} files to {rebuilt_folder}")

result_files <- keep(
  yaml::yaml.load_file(here("docs", "pipeline_manifest.yml"))$stages,
  \(stage) stage$script %in% steps) |>
  map("outputs") |>
  unlist() |>
  unique()
result_files <- sort(grep("\\.(csv|txt)$", result_files, value = TRUE))
# A table that only some data produce is absent from both folders.
result_files <- result_files[file.exists(here(result_files))]
# So that a step which writes nothing cannot pass with the copied table.
made_from_scratch <- setdiff(result_files, c(
  "data/processed/abstracts_cleaned.csv", "output/abstracts_with_matches.csv"))
unlink(file.path(rebuilt_folder, made_from_scratch))

started_from <- setwd(rebuilt_folder)
failed_steps <- character(0)
for (step in steps) {
  cli_h2(step)
  started_at <- Sys.time()
  exit_status <- system2(file.path(R.home("bin"), "Rscript"), step)
  seconds <- round(as.numeric(difftime(Sys.time(), started_at, units = "secs")))
  if (exit_status == 0) {
    cli_alert_success("{step} done in {seconds} seconds")
  } else {
    cli_alert_danger("{step} stopped with an error")
    failed_steps <- c(failed_steps, step)
  }
}
setwd(started_from)

cli_h1("Comparing {length(result_files)} tables with the saved ones")
# The model with a level per congress is found by trial and error, and versions of
# lme4 stop at slightly different points: 2.7727 in one, 2.7730 in the next.
largest_difference <- ifelse(result_files == "output/congress_year_model.csv",
                             1e-3, 1e-6)
comparison <- compare_result_folders(result_files, here(), rebuilt_folder,
                                     tolerance = largest_difference)
n_same <- sum(comparison$verdict == "same")
cli_alert_info("{n_same} of {nrow(comparison)} tables are the same")
if (length(failed_steps) > 0) {
  stop("These steps failed: ", paste(failed_steps, collapse = ", "),
       call. = FALSE)
}

if (accept_results) {
  figure_files <- list.files(file.path(rebuilt_folder, "output", "figures"),
                             recursive = TRUE)
  model_files <- list.files(file.path(rebuilt_folder, "data", "processed"),
                            pattern = "(model.*|km_fit)\\.rds$")
  accepted_files <- c(result_files, file.path("output", "figures", figure_files),
                      file.path("data", "processed", model_files))
  stopifnot(all(file.copy(file.path(rebuilt_folder, accepted_files),
                          here(accepted_files), overwrite = TRUE)))
  cli_alert_success("Copied {length(accepted_files)} results over the saved ones")
} else if (n_same < nrow(comparison)) {
  stop(nrow(comparison) - n_same, " table(s) differ from the saved ones. ",
       "The lines above say where.", call. = FALSE)
} else {
  cli_alert_success("The rerun gave the saved results")
}
