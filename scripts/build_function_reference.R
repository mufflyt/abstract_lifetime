#!/usr/bin/env Rscript
# build_function_reference.R - write docs/FUNCTION_REFERENCE.md from the code.
#
# The guide lists every function with what it does, its arguments and what it
# returns. It is generated, so it cannot say something the comments do not.
# tests/testthat/test-function_docs.R fails when the two differ.
#
# Reads:  the roxygen comments in R/, scripts/ and shiny/
# Writes: docs/FUNCTION_REFERENCE.md
# Needs:  nothing else
# Run:    Rscript scripts/build_function_reference.R

source(here::here("scripts", "function_docs_tools.R"))

#' What each file of shared functions is for
#' @return Topics named by file, in the order the guide lists them.
#' @noRd
shared_file_topics <- function() {
  c("utils_text" = "Titles, author names and keywords",
    "utils_pubmed" = "Searching PubMed",
    "utils_crossref" = "Searching the four other indexes",
    "utils_openalex_author" = "Searching OpenAlex by author",
    "utils_candidate_merge" = "Adding search results to the candidate pool",
    "utils_scoring" = "Scoring a candidate paper",
    "utils_decisions" = "Deciding whether an abstract was published",
    "utils_pending_adjudications" = "Rulings not yet in the decision log",
    "utils_videos" = "Taking videos out of the study",
    "utils_flow_counts" = "Counts for the flow diagram",
    "utils_flow_chart" = "The flow chart of who was left out",
    "utils_author_counts" = "Counting all authors of an abstract",
    "utils_ph" = "Checks and repairs of the Cox model",
    "utils_publication_models" = "Chances, the congress year and a curve",
    "utils_chance_report" = "Sentences and figures for the Results section",
    "utils_source_chart" = "Which searches found the papers, as an UpSet chart",
    "utils_senior_author" = "The senior author's experience",
    "utils_saved_inputs" = "What came from outside, saved for a rerun",
    "utils_reproduction" = "Comparing a rerun with the saved results",
    "utils_congresses" = "Congress dates",
    "utils_classify" = "Study design, topic and procedure",
    "utils_positivity" = "Direction of the result",
    "utils_pub_types" = "Publication types",
    "utils_affiliation" = "Practice type, subspecialty and career stage",
    "utils_states" = "States and countries",
    "utils_acog" = "ACOG districts",
    "utils_pdf" = "Reading abstracts from a PDF",
    "utils_toc" = "Reading a supplement's table of contents",
    "utils_acquisition" = "Checking downloaded supplements",
    "utils_data_contract" = "Checking tables against the data contract",
    "utils_reviewer_ids" = "Reviewer pseudonyms",
    "utils_external_paths" = "Data kept outside the repository")
}

#' Turn Rd markup into plain Markdown, on one line
#' @param rd_text Text from a roxygen comment.
#' @return The text on one line, with code in backticks and `|` escaped for a
#'   table.
#' @noRd
rd_to_markdown <- function(rd_text) {
  rd_text |>
    stringr::str_replace_all("\\\\code\\{\\\\link(\\[[^]]*\\])?\\{([^}]*)\\}(\\(\\))?\\}",
                             "`\\2\\3`") |>
    stringr::str_replace_all("\\\\(code|pkg)\\{([^{}]*)\\}", "`\\2`") |>
    stringr::str_replace_all("\\\\(emph|strong)\\{([^{}]*)\\}", "\\2") |>
    stringr::str_replace_all("\\[([a-z_.]+\\(\\))\\]", "`\\1`") |>
    # A described list is shortened to the names of its parts.
    stringr::str_replace_all("\\\\item\\{([^{}]*)\\}\\{[^{}]*\\}", "`\\1`,") |>
    stringr::str_replace_all("\\\\describe\\{\\s*([^{}]*),\\s*\\}", "\\1.") |>
    stringr::str_remove_all("[{}]") |>
    stringr::str_replace_all("\\\\%", "%") |>
    stringr::str_replace_all("\\|", "\\\\|") |>
    stringr::str_squish()
}

#' The first sentence of a text
#' @param text One or more strings.
#' @return The text up to the first full stop that ends a sentence, or all of
#'   it.
#' @noRd
first_sentence <- function(text) {
  protected <- stringr::str_replace_all(text, "(e\\.g|i\\.e|vs|etc)\\.",
                                        "\\1\u0001")
  stringr::str_extract(protected, "^.*?[.](?=\\s|$)") |>
    dplyr::coalesce(protected) |>
    stringr::str_replace_all("\u0001", ".")
}

#' The first sentence, and the second too when the first only names a type
#' @param text One string.
#' @param short_length Number of characters up to which a first sentence is too
#'   short to stand alone.
#' @return One or two sentences, as one string.
#' @noRd
opening_sentences <- function(text, short_length = 30) {
  opening <- first_sentence(text)
  remainder <- stringr::str_trim(stringr::str_sub(text, nchar(opening) + 1))
  if (nchar(opening) > short_length || !nzchar(remainder)) return(opening)
  paste(opening, first_sentence(remainder))
}

#' Name the files that use a function
#' @param users Paths of those files, possibly none.
#' @return One string. Tests are named only when nothing else uses it.
#' @noRd
describe_users <- function(users) {
  outside_tests <- users[!stringr::str_starts(users, "tests/")]
  if (length(outside_tests) > 0) {
    return(paste(sprintf("`%s`", outside_tests), collapse = ", "))
  }
  if (length(users) > 0) return("tests only")
  "nothing"
}

#' Table of the helpers in one file
#' @param in_file Rows of `read_function_docs()` for that file, with the column
#'   `used_by`.
#' @return Character vector of Markdown lines.
#' @noRd
format_helpers <- function(in_file) {
  without_stop <- function(text) {
    stringr::str_remove(first_sentence(rd_to_markdown(text)), "\\.$")
  }
  call_text <- purrr::map2_chr(
    in_file$function_name, in_file$arguments,
    \(name, arguments) sprintf("%s(%s)", name,
                               paste(arguments, collapse = ", ")))
  what_it_does <- purrr::map2_chr(in_file$title, in_file$used_by,
                                  \(title, users) {
    described <- without_stop(stringr::str_remove(title, " Unused$"))
    if (length(users) > 0) return(described)
    paste0(described, if (!stringr::str_ends(described, "[?]")) ".",
           " **Nothing uses it**")
  })
  c(sprintf("### `%s`", in_file$path[1]), "",
    "| Function | What it does | Returns |", "|---|---|---|",
    sprintf("| `%s` | %s | %s |", call_text, what_it_does,
            purrr::map_chr(in_file$returns, without_stop)), "")
}

#' Lines that describe one main function
#' @param one_function One row of `read_function_docs()`, with the column
#'   `used_by` from `find_users()`.
#' @return Character vector of Markdown lines.
#' @noRd
format_main_function <- function(one_function) {
  call_line <- sprintf("%s(%s)", one_function$function_name,
                       paste(one_function$arguments[[1]], collapse = ", "))
  summary_line <- if (is.na(one_function$description)) {
    stringr::str_remove(one_function$title, "\\.$")
  } else {
    stringr::str_remove(first_sentence(one_function$description), "\\.$")
  }
  n_examples <- length(split_examples(one_function$examples[[1]]))
  c(sprintf("**`%s`**", call_line), "",
    paste0(rd_to_markdown(summary_line), "."), "",
    paste("- **Returns:**",
          opening_sentences(rd_to_markdown(one_function$returns))),
    paste("- **Used by:**", describe_users(one_function$used_by[[1]])),
    sprintf("- **Source:** `%s`, with %d worked examples", one_function$path,
            n_examples), "")
}

#' The whole guide, one element per line
#' @param function_docs Result of `read_function_docs()`.
#' @return Character vector of Markdown lines.
#' @noRd
format_function_reference <- function(function_docs) {
  function_docs$used_by <- find_users(function_docs)
  main_functions <- dplyr::filter(function_docs, .data$is_main)
  helper_functions <- dplyr::filter(
    function_docs, !.data$is_main, .data$function_name != "%||%")
  topics <- shared_file_topics()
  files_in_order <- file.path("R", paste0(names(topics), ".R"))
  stopifnot(setequal(files_in_order, unique(main_functions$path)))

  main_sections <- purrr::map2(files_in_order, unname(topics),
                               \(file_path, topic) {
    in_file <- dplyr::filter(main_functions, .data$path == file_path)
    c(paste("###", topic), "",
      purrr::map(seq_len(nrow(in_file)), \(row_number) {
        format_main_function(in_file[row_number, ])
      }) |>
        purrr::list_c())
  }) |>
    purrr::list_c()

  helper_sections <- split(helper_functions,
                           factor(helper_functions$path,
                                  unique(helper_functions$path))) |>
    purrr::map(format_helpers) |>
    unname() |>
    purrr::list_c()

  c("<!-- GENERATED FILE. Do not edit by hand.",
    "     Source: the roxygen comments in R/, scripts/ and shiny/",
    "     Regenerate: Rscript scripts/build_function_reference.R -->", "",
    "# Function reference", "",
    sprintf(paste("%d functions: %d shared ones, listed first, and %d helpers",
                  "that serve a single step."),
            nrow(function_docs), nrow(main_functions),
            nrow(function_docs) - nrow(main_functions)), "",
    "The full description of a function stands above it in the source: every",
    "argument, what comes back, and at least three worked examples with their",
    "output. `tests/testthat/test-function_docs.R` runs the examples, so the",
    "output shown is what the code returns. Examples that ask PubMed or another",
    "public service are the exception, and say so.", "",
    "\"Used by\" is worked out from the code. Where it says \"tests only\", no step",
    "of the pipeline calls the function. For `classify_study_design()` and its",
    "neighbours the scripts hold the same rules in a copy of their own, so a",
    "change to one has to be made in the other.", "",
    "This repository is a set of scripts, not an installed package, so `?name`",
    "does not work. Load a file with `source()` before calling its functions:",
    "", "```r", "source(here::here(\"R\", \"utils_text.R\"))",
    "jaccard_similarity(\"Fibroids and fertility\", \"Fertility and fibroids\")",
    "#> [1] 1", "```", "",
    "## Shared functions", "", main_sections,
    "## Helpers", "",
    "Each serves one file, or one group of shared functions. `%||%`, defined in",
    "many of them, returns its right side when its left side is empty.", "",
    helper_sections[-length(helper_sections)])
}

if (sys.nframe() == 0L) {
  function_docs <- read_function_docs()
  reference_path <- here::here("docs", "FUNCTION_REFERENCE.md")
  reference_lines <- format_function_reference(function_docs)
  writeLines(reference_lines, reference_path, useBytes = TRUE)
  message(sprintf("[function docs] wrote %d lines to %s",
                  length(reference_lines), reference_path))
}
