#!/usr/bin/env Rscript
# build_script_reference.R - write docs/SCRIPT_REFERENCE.md from the code
#
# The guide lists every script with what it does, reads, writes and needs. It is
# generated from the headers, and tests/testthat/test-script_docs.R compares the
# headers with the code and the guide with the headers.
#
# Reads:  the header of every script
# Writes: docs/SCRIPT_REFERENCE.md
# Needs:  nothing else
# Run:    Rscript scripts/build_script_reference.R

source(here::here("scripts", "script_docs_tools.R"))

#' Put the file names of a header field in backticks
#' @param text Text of one field.
#' @return The text as Markdown.
#' @noRd
mark_files <- function(text) {
  text |>
    stringr::str_replace_all(
      "(?<![A-Za-z0-9_/`])([A-Za-z0-9_<>*.-]+/)*[A-Za-z0-9_<>*-]+\\.(\\{[a-z,]+\\}|csv|rds|yml|yaml|json|md|txt|lock|png|pdf|html|xml|R|Rmd)(?![A-Za-z0-9_`])|(?<![A-Za-z0-9_/`])(data|output|docs|shiny)/[a-z_/]*/",
      "`\\0`")
}

#' Lines that describe one script
#' @param one_script One row of `read_script_docs()`.
#' @return Character vector of Markdown lines.
#' @noRd
format_script <- function(one_script) {
  title <- stringr::str_remove(one_script$title, "\\.$")
  c(sprintf("**`%s`**: %s", one_script$path, title), "",
    paste("- **Reads:**", mark_files(one_script$reads)),
    paste("- **Writes:**", mark_files(one_script$writes)),
    if (one_script$needs != "nothing else")
      paste("- **Needs:**", mark_files(one_script$needs)),
    sprintf("- **Run:** `%s`", one_script$run), "")
}

#' The steps of 00_run_all.R, with the scripts each one runs
#' @param root Path of the repository.
#' @return A tibble with `step`, the printed heading, and `path`.
#' @noRd
pipeline_steps <- function(root = here::here()) {
  run_all <- as.list(parse(file.path(root, "00_run_all.R"),
                           encoding = "UTF-8"))
  current_step <- NA_character_
  steps <- list()
  for (expression in run_all) {
    if (identical(expression[[1]], as.name("cli_h2"))) {
      current_step <- expression[[2]]
    }
    single_file <- withr::local_tempfile()
    writeLines(deparse(expression), single_file)
    paths <- sourced_scripts(single_file)
    if (length(paths) > 0) {
      steps <- c(steps, list(tibble::tibble(step = current_step,
                                            path = paths)))
    }
  }
  purrr::list_rbind(steps)
}

#' The whole guide, one element per line
#' @param script_docs Result of `read_script_docs()`.
#' @return Character vector of Markdown lines.
#' @noRd
format_script_reference <- function(script_docs) {
  describe <- function(paths) {
    purrr::map(paths, \(one_path) {
      format_script(script_docs[script_docs$path == one_path, ])
    }) |>
      purrr::list_c()
  }
  steps <- pipeline_steps()
  step_sections <- purrr::map(unique(steps$step), \(one_step) {
    c(paste("###", one_step), "", describe(steps$path[steps$step == one_step]))
  }) |>
    purrr::list_c()

  other_scripts <- dplyr::filter(
    script_docs, !is_function_file(.data$path),
    !.data$path %in% c("00_run_all.R", steps$path))
  uses_sheet <- stringr::str_detect(other_scripts$needs, "Google Sheets") |
    stringr::str_detect(other_scripts$path, "shiny")
  function_files <- dplyr::filter(script_docs, is_function_file(.data$path))

  c("<!-- GENERATED FILE. Do not edit by hand.",
    "     Source: the header comment of every script",
    "     Regenerate: Rscript scripts/build_script_reference.R -->", "",
    "# Script reference", "",
    sprintf(paste("%d scripts: %d that `00_run_all.R` runs, in the order below,",
                  "and %d for other work."),
            sum(!is_function_file(script_docs$path)),
            length(unique(steps$path)), nrow(other_scripts) + 1),
    sprintf("Another %d files only define functions.", nrow(function_files)),
    "",
    "The file names come from the scripts' headers, and",
    "`tests/testthat/test-script_docs.R` checks each header against the code. Run",
    "everything from the top folder of the repository. Scripts that need the",
    "network save their progress, so they can be stopped and started again.", "",
    "For what the steps do to the data, see [PIPELINE.md](PIPELINE.md). For the",
    "functions, see [FUNCTION_REFERENCE.md](FUNCTION_REFERENCE.md).", "",
    "## The pipeline", "", describe("00_run_all.R"), step_sections,
    "## The review app and its Google Sheet", "",
    "Some of these change the sheet in which reviewers record their decisions.",
    "", describe(other_scripts$path[uses_sheet]),
    "## Checks, reports and repairs", "",
    describe(other_scripts$path[!uses_sheet]),
    "## Files that only define functions", "",
    "| File | What is in it |", "|---|---|",
    sprintf("| `%s` | %s |", function_files$path,
            stringr::str_remove(function_files$title, "\\.$")))
}

if (sys.nframe() == 0L) {
  script_docs <- read_script_docs()
  reference_path <- here::here("docs", "SCRIPT_REFERENCE.md")
  reference_lines <- format_script_reference(script_docs)
  writeLines(reference_lines, reference_path, useBytes = TRUE)
  message(sprintf("[script docs] wrote %d lines to %s",
                  length(reference_lines), reference_path))
}
