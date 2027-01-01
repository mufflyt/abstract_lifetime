# utils_openalex_author.R - search OpenAlex by author name.
#
# search_openalex() places the surname in a text search, which does not cover
# author names. These functions ask the author field, through openalexR, and
# require only one title word in common, so that a retitled paper is still
# offered. On the 202 abstracts with a known paper the first-author search alone
# found 187, against 45 for the text search. A search that fails is never
# recorded as a search that found nothing (docs/FAILURE_MODES.md F5).

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_openalex <- function(verbose, template, ...) {
  if (verbose) message("[openalex author] ", sprintf(template, ...))
  invisible(NULL)
}

#' Return a text value, or NA when the field is absent
#' @param field_value Value of one field, or NULL.
#' @return One string: the first value, or NA.
#' @noRd
text_or_na <- function(field_value) {
  if (is.null(field_value) || length(field_value) == 0) return(NA_character_)
  as.character(field_value[[1]])
}

#' Turn one OpenAlex work into a row
#' @param work One work as openalexR returns it, a list.
#' @param strategy_label Name of the search that found it, kept in
#'   `oa_strategy`.
#' @return A one-row tibble: identifiers, title, first, last and all authors,
#'   journal, date, `oa_strategy` and `source`. Absent fields are NA.
#' @noRd
work_to_row <- function(work, strategy_label) {
  author_names <- vapply(work$authorships, function(authorship) {
    text_or_na(authorship$author$display_name)
  }, character(1))
  author_names <- author_names[!is.na(author_names)]
  publication_date <- text_or_na(work$publication_date)
  tibble::tibble(
    oa_id = text_or_na(work$id),
    pmid = sub(".*/", "", text_or_na(work$ids$pmid)),
    doi = sub("^https?://doi\\.org/", "", text_or_na(work$doi)),
    oa_title = stringr::str_squish(text_or_na(work$display_name)),
    oa_first_author = if (length(author_names) == 0) NA_character_ else
      author_names[1],
    oa_last_author = if (length(author_names) == 0) NA_character_ else
      author_names[length(author_names)],
    oa_all_authors = paste(author_names, collapse = "; "),
    oa_journal = text_or_na(work$primary_location$source$display_name),
    oa_year = substr(publication_date, 1, 4),
    oa_pub_date = publication_date,
    oa_strategy = strategy_label,
    source = "openalex_author")
}

#' Ask OpenAlex once, and stop if it did not answer
#'
#' openalexR reports a service that keeps refusing as a warning plus an empty
#' list. Left alone, that reads as "no papers found".
#' @param fetch_works Function that sends the request, such as
#'   `openalexR::oa_fetch`.
#' @param ... Arguments for that function.
#' @return What `fetch_works` returned. Otherwise an error of class
#'   `openalex_search_failed`.
#' @noRd
fetch_or_stop <- function(fetch_works, ...) {
  stop_search <- function(condition) {
    rlang::abort(paste("OpenAlex did not answer:", conditionMessage(condition)),
                 class = "openalex_search_failed")
  }
  # openalexR prints a line per request. Keep only its retry notices.
  withCallingHandlers(
    tryCatch(fetch_works(...),
             openalexR_http_warning = stop_search, error = stop_search),
    message = function(notice) {
      if (!inherits(notice, "openalexR_retry")) invokeRestart("muffleMessage")
    })
}

#' @title Search OpenAlex for Papers by an Abstract's Authors
#'
#' @description
#' Looks for papers with the abstract's first author, and then its last author,
#' in OpenAlex's author field, and at least one of the title's main words in the
#' paper's title.
#'
#' @param title Character scalar. The conference abstract title. Returns no rows
#'   when \code{NA} or shorter than 10 characters.
#' @param first_author Character scalar. Normalized first author, such as
#'   \code{"smith A"}, or \code{NA}.
#' @param last_author Character scalar. Normalized last author, or \code{NA}.
#'   Not searched when it repeats the first author.
#' @param max_first_author Integer scalar. Most papers to return for the first
#'   author, best title match first. Defaults to \code{50}.
#' @param max_last_author Integer scalar. The same for the last author. Defaults
#'   to \code{25}.
#' @param date_start,date_end Character scalars, \code{"YYYY-MM-DD"}. Range of
#'   publication dates to search.
#' @param fetch_works Function that queries OpenAlex and returns a list of works.
#'   Defaults to \code{openalexR::oa_fetch}. Tests pass a stand-in.
#' @param verbose Logical scalar. Print each request and its result to the
#'   console. Defaults to \code{TRUE}.
#'
#' @return A tibble with one row per paper: \code{oa_id}, \code{pmid},
#'   \code{doi}, \code{oa_title}, \code{oa_first_author},
#'   \code{oa_last_author}, \code{oa_all_authors}, \code{oa_journal},
#'   \code{oa_year}, \code{oa_pub_date}, \code{oa_strategy} and \code{source}.
#'   Zero rows when nothing is found. Stops with class
#'   \code{openalex_search_failed} when OpenAlex does not answer.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom dplyr bind_rows distinct
#' @importFrom purrr map
#' @importFrom tibble tibble
#'
#' @examples
#' # A stand-in for OpenAlex, so the examples need no network.
#' stand_in <- function(...) {
#'   list(list(id = "https://openalex.org/W1", display_name = "A paper",
#'             ids = list(pmid = "https://pubmed.ncbi.nlm.nih.gov/111")))
#' }
#'
#' # 1. Both authors searched. The same paper is returned once.
#' search_openalex_by_author(
#'   title = "Laparoscopic myomectomy and blood loss",
#'   first_author = "smith A", last_author = "jones B",
#'   max_first_author = 50, max_last_author = 25,
#'   date_start = "2012-11-01", date_end = "2026-04-01",
#'   fetch_works = stand_in, verbose = FALSE)[
#'     c("pmid", "oa_strategy")] |>
#'   as.data.frame()
#' #>   pmid        oa_strategy
#' #> 1  111 first_author_field
#'
#' # 2. Only a last author is known.
#' search_openalex_by_author(
#'   title = "Laparoscopic myomectomy and blood loss",
#'   first_author = NA, last_author = "jones B",
#'   max_first_author = 50, max_last_author = 10,
#'   date_start = "2020-11-07", date_end = "2026-04-01",
#'   fetch_works = stand_in, verbose = FALSE)[
#'     c("pmid", "oa_strategy")] |>
#'   as.data.frame()
#' #>   pmid       oa_strategy
#' #> 1  111 last_author_field
#'
#' # 3. Nothing found, with the log printed.
#' search_openalex_by_author(
#'   title = "Laparoscopic myomectomy and blood loss",
#'   first_author = "smith A", last_author = NA,
#'   max_first_author = 5, max_last_author = 5,
#'   date_start = "2012-11-01", date_end = "2026-04-01",
#'   fetch_works = function(...) list(), verbose = TRUE) |>
#'   nrow()
#' #> [openalex author] first_author_field: smith, 0 papers
#' #> [1] 0
#'
#' @export
search_openalex_by_author <- function(title, first_author, last_author,
                                      max_first_author = 50,
                                      max_last_author = 25,
                                      date_start, date_end,
                                      fetch_works = openalexR::oa_fetch,
                                      verbose = TRUE) {
  assertthat::assert_that(is.function(fetch_works),
                          assertthat::is.flag(verbose))
  assertthat::assert_that(assertthat::is.count(max_first_author),
                          assertthat::is.count(max_last_author))
  assertthat::assert_that(assertthat::is.string(date_start),
                          assertthat::is.string(date_end))
  if (is.na(title) || nchar(title) < 10) return(tibble::tibble())
  title_words <- .title_keywords(title, n = 6)
  if (length(title_words) == 0) return(tibble::tibble())

  surnames <- list(first_author_field = .author_lastname(first_author),
                   last_author_field = .author_lastname(last_author))
  result_limits <- c(first_author_field = max_first_author,
                     last_author_field = max_last_author)
  surnames <- surnames[!vapply(surnames, is.null, logical(1))]
  surnames <- surnames[!duplicated(surnames)]

  papers_by_author <- purrr::map(names(surnames), function(strategy_label) {
    works <- fetch_or_stop(
      fetch_works, entity = "works",
      raw_author_name.search = surnames[[strategy_label]],
      title.search = paste(title_words, collapse = "|"),
      from_publication_date = date_start, to_publication_date = date_end,
      options = list(
        select = c("id", "doi", "ids", "display_name", "publication_date",
                   "authorships", "primary_location"),
        per_page = result_limits[[strategy_label]], pages = 1),
      output = "list", verbose = FALSE)
    # A single work can come back bare rather than inside a list.
    if (!is.null(works$id)) works <- list(works)
    say_openalex(verbose, "%s: %s, %d papers", strategy_label,
                 surnames[[strategy_label]], length(works))
    dplyr::bind_rows(purrr::map(works, work_to_row, strategy_label))
  })
  papers_found <- dplyr::bind_rows(papers_by_author)
  if (nrow(papers_found) == 0) return(tibble::tibble())
  dplyr::distinct(papers_found, .data$oa_id, .keep_all = TRUE)
}

#' Run the author search for every abstract, resuming from a checkpoint
#'
#' An abstract whose search failed is left out of the checkpoint, so the next
#' run tries it again, and the warning at the end names it.
#' @param abstracts Table with `abstract_id`, `title`,
#'   `first_author_normalized` and `last_author_normalized`.
#' @param checkpoint_path File that keeps the progress, written every 50
#'   abstracts.
#' @param date_start,date_end First and last publication date, as "YYYY-MM-DD".
#' @param search_one Function that searches for one abstract. Tests pass a
#'   stand-in.
#' @param pause_seconds Seconds to wait between abstracts.
#' @param verbose TRUE to print progress.
#' @return A tibble of every paper found in this and earlier runs, with its
#'   `abstract_id`.
#' @noRd
run_openalex_author_search <- function(abstracts, checkpoint_path,
                                       date_start, date_end,
                                       search_one = search_openalex_by_author,
                                       pause_seconds = 0.1, verbose = TRUE) {
  assertthat::assert_that(
    assertthat::has_name(abstracts, "abstract_id"),
    assertthat::has_name(abstracts, "title"),
    assertthat::has_name(abstracts, "first_author_normalized"),
    assertthat::has_name(abstracts, "last_author_normalized"))
  progress <- if (file.exists(checkpoint_path)) readRDS(checkpoint_path) else
    list(completed_ids = character(), found_papers = list())
  waiting <- abstracts[!abstracts$abstract_id %in% progress$completed_ids, ]
  say_openalex(verbose, "%d abstracts, %d already done, %d to search",
               nrow(abstracts), length(progress$completed_ids), nrow(waiting))

  failed_ids <- character()
  for (row_number in seq_len(nrow(waiting))) {
    abstract_id <- waiting$abstract_id[row_number]
    papers <- tryCatch(
      search_one(title = waiting$title[row_number],
                 first_author = waiting$first_author_normalized[row_number],
                 last_author = waiting$last_author_normalized[row_number],
                 date_start = date_start, date_end = date_end,
                 verbose = FALSE),
      openalex_search_failed = function(condition) NULL)
    if (is.null(papers)) {
      failed_ids <- c(failed_ids, abstract_id)
    } else {
      progress$completed_ids <- c(progress$completed_ids, abstract_id)
      if (nrow(papers) > 0) {
        papers$abstract_id <- abstract_id
        progress$found_papers <- c(progress$found_papers, list(papers))
      }
    }
    if (row_number %% 50 == 0) {
      saveRDS(progress, checkpoint_path)
      say_openalex(verbose, "%d of %d searched", row_number, nrow(waiting))
    }
    Sys.sleep(pause_seconds)
  }
  saveRDS(progress, checkpoint_path)
  say_openalex(verbose, "checkpoint written to %s", checkpoint_path)
  if (length(failed_ids) > 0) {
    warning(sprintf(
      "OpenAlex did not answer for %d of %d abstracts; run again to retry: %s",
      length(failed_ids), nrow(waiting),
      paste(utils::head(failed_ids, 10), collapse = ", ")), call. = FALSE)
  }
  all_papers <- dplyr::bind_rows(progress$found_papers)
  say_openalex(verbose, "%d papers across %d abstracts", nrow(all_papers),
               length(unique(all_papers$abstract_id)))
  all_papers
}
