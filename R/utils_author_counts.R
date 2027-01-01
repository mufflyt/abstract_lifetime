# utils_author_counts.R - count all authors of an abstract, not the first five.
#
# ScienceDirect's listing shows at most five names and an ellipsis. OpenAlex
# holds the full list for every abstract of the cohort, under the abstract's own
# DOI. Where the listing is complete the two agree, apart from one abstract that
# lists a guideline group (tests/testthat/test-author_counts.R).

source(here::here("R", "utils_openalex_author.R"))

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_author_counts <- function(verbose, template, ...) {
  if (verbose) message("[author counts] ", sprintf(template, ...))
  invisible(NULL)
}

#' Write a DOI in one way, so that two sources can be compared
#' @param doi Character vector, with or without `https://doi.org/`.
#' @return The DOIs in lower case, without the address.
#' @noRd
plain_doi <- function(doi) {
  stringr::str_remove(stringr::str_to_lower(stringr::str_trim(doi)),
                      "^https?://(dx\\.)?doi\\.org/")
}

#' @title Count the Authors of Each Abstract in OpenAlex
#'
#' @description
#' Looks up each abstract by its DOI and counts the authors in OpenAlex. A
#' request that fails stops the run, so that it cannot pass for an abstract
#' without authors.
#'
#' @param abstract_dois Data frame with one row per abstract and the columns
#'   \code{abstract_id} and \code{doi}. A DOI may start with
#'   \code{https://doi.org/}.
#' @param batch_size Integer scalar. DOIs per request, 50 at most. Defaults to
#'   \code{50}.
#' @param fetch_works Function that queries OpenAlex and returns a list of works.
#'   Defaults to \code{openalexR::oa_fetch}. Tests pass a stand-in.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble in the order of \code{abstract_dois}: \code{abstract_id},
#'   \code{doi} and \code{n_authors_openalex}. The count is \code{NA}, with a
#'   warning, for a DOI that OpenAlex does not know, and 0 for a withdrawn
#'   abstract. Stops with class \code{openalex_search_failed} when OpenAlex does
#'   not answer.
#'
#' @importFrom assertthat assert_that has_name is.count is.flag
#' @importFrom purrr map map_chr map_int
#' @importFrom stringr str_remove str_to_lower str_trim
#' @importFrom tibble tibble
#' @importFrom utils head
#'
#' @examples
#' # A stand-in for OpenAlex, so the examples need no network.
#' stand_in <- function(...) {
#'   list(list(doi = "https://doi.org/10.1/a", authorships = list(1, 2, 3)),
#'        list(doi = "https://doi.org/10.1/b", authorships = list()))
#' }
#'
#' # 1. Two abstracts, one of them withdrawn and without authors.
#' fetch_author_counts(
#'   abstract_dois = data.frame(abstract_id = c("A1", "A2"),
#'                              doi = c("10.1/a", "10.1/b")),
#'   batch_size = 50, fetch_works = stand_in, verbose = FALSE) |>
#'   as.data.frame()
#' #>   abstract_id    doi n_authors_openalex
#' #> 1          A1 10.1/a                  3
#' #> 2          A2 10.1/b                  0
#'
#' # 2. Addresses and capitals do not matter.
#' fetch_author_counts(
#'   abstract_dois = data.frame(abstract_id = "A1",
#'                              doi = "https://doi.org/10.1/A"),
#'   batch_size = 1, fetch_works = stand_in, verbose = FALSE)$doi
#' #> [1] "10.1/a"
#'
#' # 3. With the log printed.
#' fetch_author_counts(
#'   abstract_dois = data.frame(abstract_id = c("A1", "A2"),
#'                              doi = c("10.1/a", "10.1/b")),
#'   batch_size = 2, fetch_works = stand_in,
#'   verbose = TRUE)$n_authors_openalex
#' #> [author counts] asking OpenAlex about 2 abstracts in 1 requests
#' #> [author counts] 2 found, 0 unknown, most authors on one abstract: 3
#' #> [1] 3 0
#'
#' @export
fetch_author_counts <- function(abstract_dois, batch_size = 50,
                                fetch_works = openalexR::oa_fetch,
                                verbose = TRUE) {
  assertthat::assert_that(
    is.data.frame(abstract_dois),
    assertthat::has_name(abstract_dois, "abstract_id"),
    assertthat::has_name(abstract_dois, "doi"),
    !anyNA(abstract_dois$doi), nrow(abstract_dois) > 0)
  assertthat::assert_that(assertthat::is.count(batch_size), batch_size <= 50,
                          is.function(fetch_works),
                          assertthat::is.flag(verbose))
  dois <- plain_doi(abstract_dois$doi)
  batches <- split(dois, ceiling(seq_along(dois) / batch_size))
  say_author_counts(verbose, "asking OpenAlex about %d abstracts in %d requests",
                    length(dois), length(batches))

  works <- unlist(purrr::map(unname(batches), function(batch_dois) {
    batch_works <- fetch_or_stop(
      fetch_works, entity = "works", doi = batch_dois,
      options = list(select = c("id", "doi", "authorships")),
      output = "list", verbose = FALSE)
    # A single work can come back bare rather than inside a list.
    if (!is.null(batch_works$doi)) list(batch_works) else batch_works
  }), recursive = FALSE)

  found_dois <- plain_doi(purrr::map_chr(works, \(work) text_or_na(work$doi)))
  found_counts <- purrr::map_int(works, \(work) length(work$authorships))
  author_counts <- tibble::tibble(
    abstract_id = abstract_dois$abstract_id, doi = dois,
    n_authors_openalex = found_counts[match(dois, found_dois)])

  unknown_ids <- author_counts$abstract_id[
    is.na(author_counts$n_authors_openalex)]
  say_author_counts(
    verbose, "%d found, %d unknown, most authors on one abstract: %d",
    nrow(author_counts) - length(unknown_ids), length(unknown_ids),
    max(c(0L, found_counts)))
  if (length(unknown_ids) > 0) {
    warning(sprintf("OpenAlex does not know %d abstracts: %s",
                    length(unknown_ids),
                    paste(utils::head(unknown_ids, 10), collapse = ", ")),
            call. = FALSE)
  }
  author_counts
}

#' @title Replace the Author Counts of Cut Lists with Full Counts
#'
#' @description
#' Changes \code{n_authors} only where the listing was cut, and never to a
#' smaller number. A complete listing is the program itself and is kept.
#'
#' @param abstract_table Data frame with one row per abstract and the columns
#'   \code{abstract_id}, \code{n_authors} and \code{authors_truncated}.
#' @param author_counts Data frame from \code{fetch_author_counts()}, with
#'   \code{abstract_id} and \code{n_authors_openalex}.
#' @param verbose Logical scalar. Print what changed to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return \code{abstract_table} with the same rows and columns, and the full
#'   count in \code{n_authors}. Stops when a cut list has no full count, or when
#'   \code{author_counts} has an abstract twice.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr coalesce if_else
#' @importFrom utils head
#'
#' @examples
#' listing <- data.frame(abstract_id = c("A1", "A2", "A3"),
#'                       n_authors = c(5, 5, 2),
#'                       authors_truncated = c(TRUE, FALSE, FALSE))
#'
#' # 1. Only the cut list changes, although A2 has a different count too.
#' use_full_author_counts(
#'   abstract_table = listing,
#'   author_counts = data.frame(abstract_id = c("A1", "A2", "A3"),
#'                              n_authors_openalex = c(9, 4, 2)),
#'   verbose = FALSE)$n_authors
#' #> [1] 9 5 2
#'
#' # 2. The order of the counts does not matter, and the change is logged.
#' use_full_author_counts(
#'   abstract_table = listing,
#'   author_counts = data.frame(abstract_id = c("A3", "A2", "A1"),
#'                              n_authors_openalex = c(2, 5, 7)),
#'   verbose = TRUE)$n_authors
#' #> [author counts] 1 of 3 lists were cut; 1 counts raised, highest now 7
#' #> [1] 7 5 2
#'
#' # 3. A cut list without a full count stops the run.
#' tryCatch(
#'   use_full_author_counts(
#'     abstract_table = listing,
#'     author_counts = data.frame(abstract_id = "A2",
#'                                n_authors_openalex = 5),
#'     verbose = FALSE),
#'   error = function(condition) cat(conditionMessage(condition)))
#' #> no full author count for 1 cut lists: A1
#'
#' @export
use_full_author_counts <- function(abstract_table, author_counts,
                                   verbose = TRUE) {
  assertthat::assert_that(
    is.data.frame(abstract_table),
    assertthat::has_name(abstract_table, "abstract_id"),
    assertthat::has_name(abstract_table, "n_authors"),
    assertthat::has_name(abstract_table, "authors_truncated"))
  assertthat::assert_that(
    is.data.frame(author_counts),
    assertthat::has_name(author_counts, "abstract_id"),
    assertthat::has_name(author_counts, "n_authors_openalex"),
    assertthat::is.flag(verbose))
  if (anyDuplicated(author_counts$abstract_id) > 0) {
    stop("author_counts has more than one row for an abstract", call. = FALSE)
  }

  full_count <- author_counts$n_authors_openalex[
    match(abstract_table$abstract_id, author_counts$abstract_id)]
  list_was_cut <- dplyr::coalesce(abstract_table$authors_truncated, FALSE)
  without_count <- abstract_table$abstract_id[list_was_cut & is.na(full_count)]
  if (length(without_count) > 0) {
    stop(sprintf("no full author count for %d cut lists: %s",
                 length(without_count),
                 paste(utils::head(without_count, 10), collapse = ", ")),
         call. = FALSE)
  }

  listed_count <- abstract_table$n_authors
  abstract_table$n_authors <- dplyr::if_else(
    list_was_cut, pmax(as.numeric(listed_count), as.numeric(full_count),
                       na.rm = TRUE), as.numeric(listed_count))
  say_author_counts(
    verbose, "%d of %d lists were cut; %d counts raised, highest now %d",
    sum(list_was_cut), nrow(abstract_table),
    sum(abstract_table$n_authors > listed_count, na.rm = TRUE),
    as.integer(max(abstract_table$n_authors, na.rm = TRUE)))
  abstract_table
}
