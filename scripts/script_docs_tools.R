# script_docs_tools.R - read and check the header comment of every script.
#
# A script here is run from top to bottom, so its header is its help page. Some
# headers said what the script read and wrote, some named files the code had
# stopped using, and a dozen were a single line. These functions read the
# headers as data, so tests/testthat/test-script_docs.R can compare each one
# with the code under it and scripts/build_script_reference.R can turn them into
# docs/SCRIPT_REFERENCE.md. Sourcing this file does nothing else.
#
# The standard, for every script that is not a file of shared functions:
#   * the first line is "# <file name> - <what it is for>"
#   * "# Reads:"  every file the code opens, and no other
#   * "# Writes:" every file the code creates or changes
#   * "# Needs:"  network services, credentials, packages from outside CRAN
#   * "# Run:"    the command that runs it
# A field can run over several lines, indented by three spaces or more.
# R/utils_*.R and the *_tools.R files only define functions, and need the first
# line alone: docs/FUNCTION_REFERENCE.md covers what is in them.

#' Files whose header comment is checked
#' @param root Path of the repository.
#' @return Character vector of full paths.
#' @noRd
script_files <- function(root = here::here()) {
  patterns <- c("00_run_all.R", "reproduce.R", "R/*.R", "scripts/*.R", "deploy_shiny.R",
                "shiny/adjudication_app/*.R")
  purrr::map(patterns, \(pattern) Sys.glob(file.path(root, pattern))) |>
    purrr::list_c()
}

#' Does this file only define functions for other files?
#' @param relative_path Path from the top of the repository.
#' @return TRUE or FALSE, one per path.
#' @noRd
is_function_file <- function(relative_path) {
  stringr::str_detect(relative_path, "^R/utils_|_tools\\.R$")
}

#' The comment block at the top of a script
#' @param source_lines Lines of the script.
#' @return The lines up to the first line of code, without the leading `#` and
#'   without a `#!` line.
#' @noRd
header_lines <- function(source_lines) {
  is_comment <- stringr::str_starts(source_lines, "#")
  first_code_line <- which(!is_comment)[1]
  top_lines <- if (is.na(first_code_line)) source_lines else
    source_lines[seq_len(first_code_line - 1)]
  top_lines[!stringr::str_starts(top_lines, "#!")] |>
    stringr::str_remove("^# ?")
}

#' One field of a header, such as "Reads"
#' @param header Result of `header_lines()`.
#' @param field_name Name of the field, without its colon.
#' @return The text on one line, or NA when the header has no such field.
#' @noRd
header_field <- function(header, field_name) {
  first_line <- which(stringr::str_starts(header, paste0(field_name, ":")))[1]
  if (is.na(first_line)) return(NA_character_)
  continues <- stringr::str_starts(header, "   ") & seq_along(header) > first_line
  last_line <- first_line
  while (last_line < length(header) && continues[last_line + 1]) {
    last_line <- last_line + 1
  }
  header[first_line:last_line] |>
    paste(collapse = " ") |>
    stringr::str_remove(paste0("^", field_name, ":")) |>
    stringr::str_squish()
}

#' File names in a text, with "name.{png,pdf}" read as two files
#' @param text One string, or NA.
#' @return Character vector of file names, without their folders.
#' @noRd
files_named_in <- function(text) {
  if (is.na(text)) return(character())
  paths <- stringr::str_extract_all(
    text, "[A-Za-z0-9_<>*./-]+\\.(\\{[a-z,]+\\}|[A-Za-z]+)")[[1]]
  purrr::map(paths, \(path) {
    endings <- stringr::str_match(path, "\\{([a-z,]+)\\}$")[, 2]
    if (is.na(endings)) return(path)
    paste0(stringr::str_remove(path, "\\{.*$"),
           stringr::str_split_1(endings, ","))
  }) |>
    purrr::list_c(ptype = character()) |>
    basename() |>
    purrr::keep(is_data_file)
}

#' Is this the name of a data, settings, figure or document file?
#'
#' A name that starts with "_" is only the end of one, such as "_person.rds".
#' @param name Character vector.
#' @return TRUE or FALSE, one per name.
#' @noRd
is_data_file <- function(name) {
  stringr::str_detect(
    name, "^(?!_)[A-Za-z0-9_<>*./-]+\\.(csv|rds|yml|yaml|png|pdf|txt|json|md|lock)$")
}

#' Data files that the code of a script names
#' @param script_expressions Result of `parse()`.
#' @return Character vector of file names, without their folders. Names that
#'   are put together while the script runs are not found.
#' @noRd
files_used_by <- function(script_expressions) {
  found <- character()
  visit <- function(expression) {
    if (is.character(expression)) found <<- c(found, expression)
    if (is.call(expression) || is.pairlist(expression)) {
      purrr::walk(as.list(expression), \(part) {
        if (!missing(part)) visit(part)
      })
    }
  }
  purrr::walk(as.list(script_expressions), visit)
  unique(basename(found[!is.na(found) & is_data_file(found)]))
}

#' Scripts that another script runs with source(), in order
#' @param path Full path of the script that runs the others.
#' @return Character vector of paths from the top of the repository.
#' @noRd
sourced_scripts <- function(path) {
  found <- character()
  visit <- function(expression) {
    if (!is.call(expression)) return(invisible(NULL))
    parts <- purrr::keep(as.list(expression)[-1], is.character)
    called <- paste(deparse(expression[[1]]), collapse = "")
    if (called == "here" && length(parts) > 0 &&
          stringr::str_ends(utils::tail(parts, 1)[[1]], "\\.R")) {
      found <<- c(found, paste(unlist(parts), collapse = "/"))
    }
    purrr::walk(as.list(expression), \(part) {
      if (!missing(part)) visit(part)
    })
  }
  purrr::walk(as.list(parse(path, encoding = "UTF-8")), visit)
  unique(found)
}

#' Read the header of every script
#' @param root Path of the repository.
#' @param verbose TRUE to print how many were read.
#' @return A tibble, one row per script: `path`, `title`, `about` (the text
#'   between the title and the fields), `reads`, `writes`, `needs`, `run`,
#'   `files_used` and `in_run_all`.
#' @noRd
read_script_docs <- function(root = here::here(), verbose = TRUE) {
  paths <- script_files(root)
  run_all <- file.path(root, "00_run_all.R")
  run_order <- if (file.exists(run_all)) sourced_scripts(run_all) else
    character()
  script_docs <- purrr::map(paths, \(path) {
    source_lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    header <- header_lines(source_lines)
    relative_path <- stringr::str_remove(path,
                                         stringr::fixed(paste0(root, "/")))
    title_pattern <- paste0("^", stringr::str_escape(basename(path)),
                            " [-\u2014] (.+)$")
    first_field <- which(stringr::str_detect(
      header, "^(Reads|Writes|Needs|Run):"))[1]
    about_end <- if (is.na(first_field)) length(header) else first_field - 1
    tibble::tibble(
      path = relative_path,
      title = stringr::str_match(header[1], title_pattern)[, 2],
      about = list(header[seq_len(about_end)][-1]),
      reads = header_field(header, "Reads"),
      writes = header_field(header, "Writes"),
      needs = header_field(header, "Needs"),
      run = header_field(header, "Run"),
      files_used = list(files_used_by(parse(text = source_lines,
                                            keep.source = FALSE))),
      in_run_all = relative_path %in% run_order)
  }) |>
    purrr::list_rbind()
  if (verbose) {
    message(sprintf("[script docs] %d files, %d run by 00_run_all.R",
                    nrow(script_docs), sum(script_docs$in_run_all)))
  }
  script_docs
}

#' Everything wrong with one script's header
#' @param one_script One row of `read_script_docs()`.
#' @return Character vector of problems. Empty when there are none.
#' @noRd
describe_script_problems <- function(one_script) {
  problems <- character()
  note <- function(condition, problem) {
    if (isTRUE(condition)) problems <<- c(problems, problem)
  }
  note(is.na(one_script$title),
       "does not open with '# <file name> - <what it is for>'")
  if (is_function_file(one_script$path)) return(problems)

  purrr::walk(c("reads", "writes", "needs", "run"), \(field) {
    note(is.na(one_script[[field]]),
         sprintf("has no '%s:' line", stringr::str_to_title(field)))
  })
  named <- unique(c(files_named_in(one_script$reads),
                    files_named_in(one_script$writes)))
  used <- one_script$files_used[[1]]
  unnamed <- setdiff(used, named)
  note(length(unnamed) > 0,
       paste("uses files its header leaves out:",
             paste(sort(unnamed), collapse = ", ")))
  fixed_names <- named[!stringr::str_detect(named, "[<>*]")]
  unused <- setdiff(fixed_names, used)
  note(length(unused) > 0,
       paste("names files the code does not use:",
             paste(sort(unused), collapse = ", ")))
  note(!is.na(one_script$run) && !stringr::str_detect(
    one_script$run, stringr::fixed(one_script$path)),
       "has a 'Run:' line that does not name the script")
  problems
}

#' Check every header against the code under it
#' @param script_docs Result of `read_script_docs()`.
#' @return A tibble with `path` and `problem`. Zero rows means the standard
#'   holds.
#' @noRd
find_script_problems <- function(script_docs) {
  purrr::map(seq_len(nrow(script_docs)), \(row_number) {
    tibble::tibble(path = script_docs$path[row_number],
                   problem = describe_script_problems(script_docs[row_number, ]))
  }) |>
    purrr::list_rbind()
}
