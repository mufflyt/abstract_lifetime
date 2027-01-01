# function_docs_tools.R - read, check and run the function documentation
#
# The repository is a set of sourced scripts, not a package, so nothing ever
# parsed its roxygen comments. They drifted: an example claimed 0.44 where the
# code returns 0.5, and a third of the functions had no comment at all. These
# functions read the comments as data, so tests/testthat/test-function_docs.R
# can hold them to a standard and scripts/build_function_reference.R can turn
# them into docs/FUNCTION_REFERENCE.md. Sourcing this file does nothing else.
#
# The standard:
#   * a MAIN function is defined in R/utils_*.R, without a leading dot and
#     without @noRd. It has a title, every argument, @return, @importFrom for
#     every outside function it calls, and at least three numbered examples.
#     Each example uses every argument and shows its true output.
#   * every other function is a HELPER: a title, every argument, @return and
#     @noRd, kept short.

#' Files whose top-level functions must be documented
#' @param root Path of the repository.
#' @return Character vector of full paths.
#' @noRd
documented_files <- function(root = here::here()) {
  patterns <- c("R/*.R", "scripts/*.R", "deploy_shiny.R",
                "shiny/adjudication_app/*.R")
  purrr::map(patterns, \(pattern) Sys.glob(file.path(root, pattern))) |>
    purrr::list_c()
}

#' Split a roxygen block into its tags
#' @param roxygen_lines The comment lines above one function.
#' @return A list with one entry per tag: its name, `tag`, and its `lines`.
#'   Text above the first tag is named "intro".
#' @noRd
split_roxygen_tags <- function(roxygen_lines) {
  roxygen_text <- stringr::str_remove(roxygen_lines, "^#' ?")
  starts_tag <- stringr::str_detect(roxygen_text, "^@[A-Za-z]")
  tag_number <- cumsum(starts_tag)
  purrr::map(split(roxygen_text, tag_number), \(tag_lines) {
    tag_name <- stringr::str_match(tag_lines[1], "^@([A-Za-z]+)")[, 2]
    first_line <- stringr::str_remove(tag_lines[1], "^@[A-Za-z]+\\s?")
    list(tag = dplyr::coalesce(tag_name, "intro"),
         lines = c(first_line, tag_lines[-1]))
  }) |>
    unname()
}

#' All tags of one kind
#' @param roxygen_tags Result of `split_roxygen_tags()`.
#' @param tag_name Name of the tag, without `@`.
#' @return The matching entries, possibly none.
#' @noRd
pick_tags <- function(roxygen_tags, tag_name) {
  purrr::keep(roxygen_tags, \(one_tag) one_tag$tag == tag_name)
}

#' One tag as a single squished string, or NA
#' @param roxygen_tags Result of `split_roxygen_tags()`.
#' @param tag_name Name of the tag, without `@`.
#' @return One string. The first tag counts when there are several.
#' @noRd
tag_text <- function(roxygen_tags, tag_name) {
  found_tags <- pick_tags(roxygen_tags, tag_name)
  if (length(found_tags) == 0) return(NA_character_)
  stringr::str_squish(paste(found_tags[[1]]$lines, collapse = " "))
}

#' The title: @title, or the first paragraph of an untagged block
#' @param roxygen_tags Result of `split_roxygen_tags()`.
#' @return One string, "" when there is no title.
#' @noRd
title_text <- function(roxygen_tags) {
  explicit_title <- tag_text(roxygen_tags, "title")
  if (!is.na(explicit_title)) return(explicit_title)
  intro_tags <- pick_tags(roxygen_tags, "intro")
  if (length(intro_tags) == 0) return("")
  intro_lines <- intro_tags[[1]]$lines
  blank_lines <- which(!nzchar(trimws(intro_lines)))
  title_end <- if (length(blank_lines) == 0) length(intro_lines) else
    blank_lines[1] - 1
  stringr::str_squish(paste(intro_lines[seq_len(title_end)], collapse = " "))
}

#' Argument names a block documents
#' @param roxygen_tags Result of `split_roxygen_tags()`.
#' @return Character vector. "a,b" counts as two names.
#' @noRd
documented_arguments <- function(roxygen_tags) {
  pick_tags(roxygen_tags, "param") |>
    purrr::map(\(one_tag) {
      stringr::word(one_tag$lines[1], 1) |> stringr::str_split_1(",")
    }) |>
    purrr::list_c(ptype = character())
}

#' Outside functions a block imports, as "package::function"
#' @param roxygen_tags Result of `split_roxygen_tags()`.
#' @return Character vector.
#' @noRd
documented_imports <- function(roxygen_tags) {
  pick_tags(roxygen_tags, "importFrom") |>
    purrr::map(\(one_tag) {
      import_words <- paste(one_tag$lines, collapse = " ") |>
        stringr::str_squish() |>
        stringr::str_split_1(" ")
      paste0(import_words[1], "::", import_words[-1])
    }) |>
    purrr::list_c(ptype = character())
}

#' Is this expression `name <- function(...)`?
#' @param expression One parsed expression.
#' @return TRUE or FALSE.
#' @noRd
is_function_definition <- function(expression) {
  is.call(expression) && length(expression) == 3 &&
    as.character(expression[[1]])[1] %in% c("<-", "=") &&
    is.name(expression[[2]]) && is.call(expression[[3]]) &&
    identical(expression[[3]][[1]], as.name("function"))
}

#' Read the documentation of every top-level function in one file
#'
#' @return A tibble, one row per function: where it is, its arguments, and what
#'   its comment block says.
#' @param path Full path of the file.
#' @param root Path of the repository, removed from the paths in the result.
#' @noRd
read_file_docs <- function(path, root = here::here()) {
  source_lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  parsed_file <- parse(text = source_lines, keep.source = TRUE)
  first_lines <- purrr::map_int(attr(parsed_file, "srcref"), \(ref) ref[1])
  expressions <- as.list(parsed_file)
  relative_path <- stringr::str_remove(path, stringr::fixed(paste0(root, "/")))

  purrr::map(which(purrr::map_lgl(expressions, is_function_definition)),
             \(position) {
    definition_line <- first_lines[position]
    is_roxygen <- stringr::str_detect(source_lines, "^#'")
    earlier_gap <- utils::tail(which(!is_roxygen[seq_len(definition_line - 1)]),
                               1)
    block_start <- if (length(earlier_gap) == 0) 1 else earlier_gap + 1
    roxygen_lines <- source_lines[seq_len(definition_line - 1)]
    roxygen_lines <- roxygen_lines[seq_along(roxygen_lines) >= block_start]
    roxygen_tags <- if (length(roxygen_lines) == 0) list() else
      split_roxygen_tags(roxygen_lines)
    function_name <- as.character(expressions[[position]][[2]])
    argument_list <- expressions[[position]][[3]][[2]]
    example_tags <- pick_tags(roxygen_tags, "examples")

    tibble::tibble(
      path = relative_path, line = definition_line,
      function_name = function_name,
      arguments = list(as.character(names(argument_list))),
      body = list(expressions[[position]][[3]]),
      title = title_text(roxygen_tags),
      description = tag_text(roxygen_tags, "description"),
      returns = tag_text(roxygen_tags, "return"),
      documented = list(documented_arguments(roxygen_tags)),
      imports = list(documented_imports(roxygen_tags)),
      examples = list(if (length(example_tags) == 0) character() else
        example_tags[[1]]$lines[-1]),
      is_main = stringr::str_detect(relative_path, "^R/utils_") &&
        !stringr::str_starts(function_name, "[.%]") &&
        length(pick_tags(roxygen_tags, "noRd")) == 0,
      has_nord = length(pick_tags(roxygen_tags, "noRd")) > 0)
  }) |>
    purrr::list_rbind()
}

#' Read the documentation of every function in the repository
#' @param root Path of the repository.
#' @param verbose TRUE to print how many functions were read.
#' @return A tibble, one row per function, as `read_file_docs()` returns it.
#' @noRd
read_function_docs <- function(root = here::here(), verbose = TRUE) {
  paths <- documented_files(root)
  function_docs <- purrr::map(paths, read_file_docs, root = root) |>
    purrr::list_rbind()
  if (verbose) {
    message(sprintf("[function docs] %d functions in %d files, %d main",
                    nrow(function_docs), length(paths),
                    sum(function_docs$is_main)))
  }
  function_docs
}

#' Split examples at their numbered comments, "# 1. What it shows"
#' @param example_lines Lines of an `@examples` tag.
#' @return A list of character vectors, one per example.
#' @noRd
split_examples <- function(example_lines) {
  code_lines <- example_lines
  if (examples_need_network(code_lines)) {
    opening <- which(stringr::str_starts(
      code_lines, stringr::fixed("\\dontrun{")))[1]
    closing <- utils::tail(which(stringr::str_detect(code_lines, "^\\}")), 1)
    code_lines <- code_lines[-c(opening, closing)]
  }
  example_number <- cumsum(stringr::str_detect(code_lines, "^# [0-9]+\\. "))
  split(code_lines, example_number)[as.character(
    seq_len(max(c(example_number, 0))))]
}

#' Were these examples marked as not to be run?
#' @param example_lines Lines of an `@examples` tag.
#' @return TRUE or FALSE.
#' @noRd
examples_need_network <- function(example_lines) {
  any(stringr::str_starts(example_lines, stringr::fixed("\\dontrun{")))
}

#' Arguments one example never passes to the function
#' @param example_lines Lines of one example.
#' @param function_name Name of the function.
#' @param function_body Its definition, as an expression.
#' @return Character vector of argument names.
#' @noRd
unused_arguments <- function(example_lines, function_name, function_body) {
  definition <- eval(function_body, envir = baseenv())
  used_arguments <- character()
  visit <- function(expression) {
    if (!is.call(expression)) return(invisible(NULL))
    if (identical(expression[[1]], as.name(function_name))) {
      used_arguments <<- c(used_arguments,
                           names(match.call(definition, expression))[-1])
    }
    purrr::walk(as.list(expression), \(part) {
      if (!missing(part)) visit(part)
    })
  }
  purrr::walk(as.list(parse(text = example_lines)), visit)
  setdiff(names(formals(definition)), used_arguments)
}

#' Outside functions a definition calls, as "package::function"
#'
#' Calls written with `::` are read off directly. Unqualified calls are looked
#' up among the packages the pipeline attaches with library().
#' @param function_body Definition of the function, as an expression.
#' @param own_names Names of the repository's own functions.
#' @return Sorted character vector.
#' @noRd
called_imports <- function(function_body, own_names) {
  attached_packages <- c("stringr", "dplyr", "tibble", "xml2", "httr", "cli")
  qualified <- character()
  called <- character()
  assigned <- character()
  visit <- function(expression) {
    if (!is.call(expression)) return(invisible(NULL))
    operator <- expression[[1]]
    if (is.name(operator)) {
      operator_name <- as.character(operator)
      if (operator_name == "::") {
        qualified <<- c(qualified, paste0(expression[[2]], "::",
                                          expression[[3]]))
        return(invisible(NULL))
      }
      if (operator_name == "<-" && is.name(expression[[2]])) {
        assigned <<- c(assigned, as.character(expression[[2]]))
      }
      called <<- c(called, operator_name)
    }
    purrr::walk(as.list(expression), \(part) {
      if (!missing(part)) visit(part)
    })
  }
  visit(function_body)
  called <- setdiff(unique(called), c(assigned, own_names, ls(baseenv())))
  unqualified <- purrr::map(called, \(name) {
    home <- purrr::detect(attached_packages, \(package) {
      requireNamespace(package, quietly = TRUE) &&
        name %in% getNamespaceExports(package)
    })
    if (is.null(home)) character() else paste0(home, "::", name)
  }) |>
    purrr::list_c(ptype = character())
  sort(unique(c(qualified[!stringr::str_starts(qualified, "base::")],
                unqualified)))
}

#' Files that use each function
#'
#' Looks for the name anywhere in the code, so a function that is passed to
#' another one counts. A helper counts only inside its own file, because several
#' files can hold a helper of the same name. A function that calls itself does
#' not count as a user.
#' @param function_docs Result of `read_function_docs()`.
#' @param root Path of the repository.
#' @return A list with one character vector of paths per row, in the same order.
#'   Tests and the technical appendix are included.
#' @noRd
find_users <- function(function_docs, root = here::here()) {
  code_paths <- c(documented_files(root),
                  file.path(root, c("00_run_all.R", "reproduce.R")),
                  Sys.glob(file.path(root, "docs", "*.Rmd")),
                  Sys.glob(file.path(root, "tests", "testthat", "*.R")))
  code_paths <- code_paths[file.exists(code_paths)]
  relative_paths <- stringr::str_remove(code_paths,
                                        stringr::fixed(paste0(root, "/")))
  names_in <- function(path) {
    if (stringr::str_ends(path, "\\.Rmd")) {
      document <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"),
                        collapse = "\n")
      # Code chunks only: the text around them mentions functions too.
      chunks <- stringr::str_extract_all(
        document, stringr::regex("^```\\{r.*?^```", multiline = TRUE,
                                 dotall = TRUE))[[1]]
      return(unlist(stringr::str_extract_all(chunks,
                                             "[A-Za-z_.][A-Za-z0-9_.]*")))
    }
    purrr::map(as.list(parse(path, encoding = "UTF-8")), \(expression) {
      if (!is_function_definition(expression)) return(all.names(expression))
      # all.names() passes over the defaults of the arguments.
      defaults <- purrr::map(as.list(expression[[3]][[2]]), all.names)
      setdiff(c(all.names(expression), unlist(defaults)),
              as.character(expression[[2]]))
    }) |>
      purrr::list_c(ptype = character())
  }
  names_used <- purrr::map(code_paths, \(path) unique(names_in(path)))
  is_helper_of_one_file <- !function_docs$is_main &
    !stringr::str_detect(function_docs$path, "^R/utils_|_tools\\.R$")
  purrr::map(seq_len(nrow(function_docs)), \(row_number) {
    uses_name <- purrr::map_lgl(names_used, \(names) {
      function_docs$function_name[row_number] %in% names
    })
    users <- relative_paths[uses_name]
    if (is_helper_of_one_file[row_number]) {
      tests <- users[stringr::str_starts(users, "tests/")]
      users <- c(intersect(users, function_docs$path[row_number]), tests)
    }
    users
  })
}

#' Everything wrong with one function's comment block
#' @param one_function One row of `read_function_docs()`.
#' @param own_names Names of the repository's own functions.
#' @return Character vector of problems. Empty when there are none.
#' @noRd
describe_doc_problems <- function(one_function, own_names) {
  arguments <- one_function$arguments[[1]]
  documented <- one_function$documented[[1]]
  example_lines <- one_function$examples[[1]]
  problems <- character()
  note <- function(condition, problem) {
    if (isTRUE(condition)) problems <<- c(problems, problem)
  }

  note(nchar(one_function$title) < 8, "has no title")
  stale <- setdiff(documented, c(arguments, "..."))
  note(length(stale) > 0,
       paste("documents an argument that is gone:",
             paste(stale, collapse = ", ")))
  undocumented <- setdiff(arguments, documented)
  note(length(undocumented) > 0,
       paste("has undocumented arguments:",
             paste(undocumented, collapse = ", ")))
  note(is.na(one_function$returns), "has no @return")
  if (!one_function$is_main) {
    note(!one_function$has_nord, "is a helper without @noRd")
    return(problems)
  }

  missing_imports <- setdiff(
    called_imports(one_function$body[[1]], own_names),
    one_function$imports[[1]])
  note(length(missing_imports) > 0,
       paste("lacks @importFrom for:",
             paste(missing_imports, collapse = ", ")))
  long_lines <- sum(nchar(example_lines) > 80)
  note(long_lines > 0, paste("has example lines over 80 characters:",
                             long_lines))

  examples <- split_examples(example_lines)
  note(length(examples) < 3,
       paste("has fewer than three numbered examples:", length(examples)))
  purrr::iwalk(examples, \(one_example, number) {
    left_out <- unused_arguments(one_example, one_function$function_name,
                                 one_function$body[[1]])
    note(length(left_out) > 0,
         sprintf("example %s leaves out: %s", number,
                 paste(left_out, collapse = ", ")))
    note(!any(stringr::str_starts(one_example, "#>")),
         sprintf("example %s shows no output", number))
  })
  problems
}

#' Check every function against the documentation standard
#' @return A tibble with `path`, `function_name` and `problem`. Zero rows means
#'   the standard holds.
#' @param function_docs Result of `read_function_docs()`.
#' @noRd
find_doc_problems <- function(function_docs) {
  own_names <- unique(function_docs$function_name)
  purrr::map(seq_len(nrow(function_docs)), \(row_number) {
    one_function <- function_docs[row_number, ]
    tibble::tibble(path = one_function$path,
                   function_name = one_function$function_name,
                   problem = describe_doc_problems(one_function, own_names))
  }) |>
    purrr::list_rbind()
}

#' Load the shared functions without running library() or source()
#'
#' Skipping library() lets the examples run where a package only the network
#' functions need, such as rentrez, is not installed.
#' @param root Path of the repository.
#' @param last_file File to load last, whose functions win over others of the
#'   same name.
#' @param parent_env Environment in which the functions look for everything
#'   else.
#' @return An environment that holds the functions.
#' @noRd
load_shared_functions <- function(root = here::here(), last_file = NULL,
                                  parent_env = globalenv()) {
  shared <- new.env(parent = parent_env)
  paths <- Sys.glob(file.path(root, "R", "utils_*.R"))
  if (!is.null(last_file)) {
    paths <- c(setdiff(paths, file.path(root, last_file)),
               file.path(root, last_file))
  }
  purrr::walk(paths, \(path) {
    purrr::walk(as.list(parse(path, encoding = "UTF-8")), \(expression) {
      operator <- if (is.call(expression)) as.character(expression[[1]])[1]
      if (!isTRUE(operator %in% c("library", "source",
                                  "suppressPackageStartupMessages"))) {
        eval(expression, envir = shared)
      }
    })
  })
  shared
}

#' Run example code and write each result under the call that made it
#' @return The code, with `#>` lines holding what R printed.
#' @param example_lines Lines of an `@examples` tag. Old `#>` lines are
#'   dropped.
#' @param shared_functions Result of `load_shared_functions()`.
#' @noRd
run_example_code <- function(example_lines, shared_functions) {
  code_lines <- example_lines[!stringr::str_starts(example_lines, "#>")]
  expressions <- parse(text = code_lines, keep.source = TRUE)
  references <- attr(expressions, "srcref")
  workspace <- new.env(parent = shared_functions)
  old_options <- options(width = 74, digits = 7, cli.unicode = FALSE,
                         cli.num_colors = 1L, warn = 1)
  on.exit(options(old_options), add = TRUE)

  written <- character()
  next_line <- 1
  for (position in seq_along(expressions)) {
    # Two calls can share a line, which is then written once.
    last_line <- max(references[[position]][3], next_line - 1)
    printed <- character()
    printed_values <- utils::capture.output(withCallingHandlers({
      evaluated <- withVisible(eval(expressions[[position]], workspace))
      if (evaluated$visible) print(evaluated$value)
    }, message = \(condition) {
      printed <<- c(printed, stringr::str_remove(conditionMessage(condition),
                                                 "\n$"))
      invokeRestart("muffleMessage")
    }, warning = \(condition) {
      printed <<- c(printed, paste("Warning:", conditionMessage(condition)))
      invokeRestart("muffleWarning")
    }))
    printed <- unlist(stringr::str_split(c(printed, printed_values), "\n"))
    written <- c(written,
                 code_lines[seq_len(last_line - next_line + 1) + next_line - 1],
                 if (length(printed) > 0)
                   stringr::str_trim(paste("#>", printed), side = "right"))
    next_line <- last_line + 1
  }
  if (next_line <= length(code_lines)) {
    written <- c(written, code_lines[next_line:length(code_lines)])
  }
  written
}

#' Examples whose shown output is not what R returns
#'
#' Spacing is ignored, because column widths depend on the package versions.
#' Examples in `\dontrun{}` call a public service and are not run. An example
#' that needs a package this machine lacks is reported like any other error.
#' @param function_docs Result of `read_function_docs()`.
#' @param root Path of the repository.
#' @param parent_env Environment in which the examples look for everything
#'   else.
#' @return A tibble, one row per function whose examples are wrong: the first
#'   line that differs, as `shown` and as `actual`.
#' @noRd
find_wrong_outputs <- function(function_docs, root = here::here(),
                               parent_env = globalenv()) {
  offline <- dplyr::filter(
    function_docs, .data$is_main,
    !purrr::map_lgl(.data$examples, examples_need_network),
    lengths(.data$examples) > 0)
  as_shown <- function(lines) {
    stringr::str_squish(lines[stringr::str_starts(lines, "#>")])
  }
  purrr::map(split(offline, offline$path), \(one_file) {
    shared_functions <- load_shared_functions(root, one_file$path[1],
                                              parent_env)
    purrr::map(seq_len(nrow(one_file)), \(row_number) {
      shown <- as_shown(one_file$examples[[row_number]])
      actual <- tryCatch(
        as_shown(run_example_code(one_file$examples[[row_number]],
                                  shared_functions)),
        error = \(condition) paste("#> Error:", conditionMessage(condition)))
      if (identical(shown, actual)) return(NULL)
      first_difference <- which(!purrr::map2_lgl(
        shown[seq_len(max(length(shown), length(actual)))],
        actual[seq_len(max(length(shown), length(actual)))], identical))[1]
      tibble::tibble(function_name = one_file$function_name[row_number],
                     shown = shown[first_difference],
                     actual = actual[first_difference])
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()
}
