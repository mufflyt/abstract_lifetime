# utils_saved_inputs.R - what came from outside, saved so that a rerun agrees.
#
# PubMed corrects its records, ScienceDirect blocks the scraper, and a search
# gives other papers a year later. So whatever the analysis took from outside is
# kept in data/saved_inputs/, and a rerun reads it from there.

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_saved_inputs <- function(verbose, template, ...) {
  if (verbose) message("[saved inputs] ", sprintf(template, ...))
  invisible(NULL)
}

#' @title Turn a PubMed Year and Month Into a Date
#'
#' @description
#' PubMed gives the month as a number, as an English abbreviation or not at all.
#' The date is the first day of that month, and of January where no month is
#' given.
#'
#' @param pub_year Vector of years, as numbers or text. May hold \code{NA}.
#' @param pub_month Vector of months, such as \code{"Feb"}, \code{"02"} or
#'   \code{NA}. As long as \code{pub_year}.
#'
#' @return A \code{Date} vector, \code{NA} where the year is missing. Before
#'   January 2027 a missing year in the first row stopped the analysis.
#'
#' @importFrom assertthat assert_that
#' @importFrom dplyr case_when
#'
#' @examples
#' # 1. A name, a number and no month.
#' publication_date(pub_year = c("2016", "2017", "2018"),
#'                  pub_month = c("Feb", "11", NA))
#' #> [1] "2016-02-01" "2017-11-01" "2018-01-01"
#'
#' # 2. A missing year, also in the first place.
#' publication_date(pub_year = c(NA, 2020), pub_month = c(NA, "May"))
#' #> [1] NA           "2020-05-01"
#'
#' # 3. A season is not a month, so the date is the first of January.
#' publication_date(pub_year = "2015", pub_month = "Winter")
#' #> [1] "2015-01-01"
#' @export
publication_date <- function(pub_year, pub_month) {
  assertthat::assert_that(length(pub_year) == length(pub_month))
  month_as_number <- suppressWarnings(as.integer(pub_month))
  month_number <- dplyr::case_when(
    !is.na(month_as_number) ~ month_as_number,
    pub_month %in% month.abb ~ match(pub_month, month.abb),
    TRUE ~ 1L)
  year_number <- suppressWarnings(as.integer(pub_year))
  as.Date(ifelse(is.na(year_number), NA_character_,
                 sprintf("%d-%02d-01", year_number, month_number)),
          format = "%Y-%m-%d")
}

#' @title Put Saved Abstract Texts and Affiliations Back
#'
#' @description
#' Cleaning starts from the congress listing, which lacks many abstract texts
#' and all affiliations. They were fetched from PubMed and ScienceDirect. This fills
#' the gaps from the saved copy, and never replaces a value that is there.
#'
#' @param abstract_table Data frame with the columns \code{abstract_id},
#'   \code{abstract_text} and \code{affiliation_raw}, as
#'   \code{R/02_clean_abstracts.R} writes it.
#' @param saved_fields Data frame with the same three columns, from
#'   \code{data/saved_inputs/fetched_abstract_fields.csv}.
#' @param verbose Logical scalar. Print the counts to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return \code{abstract_table} with the gaps filled. Stops when an abstract is
#'   missing from the saved copy.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr if_else
#' @importFrom utils head
#'
#' @examples
#' cleaned <- data.frame(abstract_id = c("A1", "A2"),
#'                       abstract_text = c(NA, "Our own text."),
#'                       affiliation_raw = c(NA, NA))
#' saved <- data.frame(abstract_id = c("A2", "A1"),
#'                     abstract_text = c("Another text.", "A fetched text."),
#'                     affiliation_raw = c("Clinic B", "Clinic A"))
#'
#' # 1. Only the gap is filled, whatever the order of the rows.
#' restore_fetched_fields(abstract_table = cleaned, saved_fields = saved,
#'                        verbose = FALSE)$abstract_text
#' #> [1] "A fetched text." "Our own text."
#'
#' # 2. The affiliations come back too.
#' restore_fetched_fields(abstract_table = cleaned, saved_fields = saved,
#'                        verbose = FALSE)$affiliation_raw
#' #> [1] "Clinic A" "Clinic B"
#'
#' # 3. An abstract that was never saved stops the run.
#' tryCatch(
#'   restore_fetched_fields(abstract_table = cleaned,
#'                          saved_fields = saved[1, ], verbose = FALSE),
#'   error = function(e) conditionMessage(e))
#' #> [1] "1 abstract(s) not in the saved copy: A1"
#' @export
restore_fetched_fields <- function(abstract_table, saved_fields,
                                   verbose = TRUE) {
  needed <- c("abstract_id", "abstract_text", "affiliation_raw")
  assertthat::assert_that(is.data.frame(abstract_table))
  assertthat::assert_that(is.data.frame(saved_fields))
  assertthat::assert_that(assertthat::has_name(abstract_table, needed))
  assertthat::assert_that(assertthat::has_name(saved_fields, needed))
  assertthat::assert_that(assertthat::is.flag(verbose))
  saved_row <- match(abstract_table$abstract_id, saved_fields$abstract_id)
  if (anyNA(saved_row)) {
    stop(sprintf("%d abstract(s) not in the saved copy: %s",
                 sum(is.na(saved_row)),
                 paste(utils::head(abstract_table$abstract_id[is.na(saved_row)],
                                   5), collapse = ", ")), call. = FALSE)
  }
  # A few characters are a parsing remnant and not a text, as in 02b.
  fill_gaps <- function(present, saved, shortest) {
    present <- as.character(present)
    dplyr::if_else(is.na(present) | nchar(present) < shortest,
                   as.character(saved), present)
  }
  before <- colSums(!is.na(abstract_table[needed]))
  abstract_table$abstract_text <- fill_gaps(
    abstract_table$abstract_text, saved_fields$abstract_text[saved_row], 10)
  abstract_table$affiliation_raw <- fill_gaps(
    abstract_table$affiliation_raw, saved_fields$affiliation_raw[saved_row], 3)
  after <- colSums(!is.na(abstract_table[needed]))
  say_saved_inputs(verbose, "abstract texts: %d before, %d after",
                   before[["abstract_text"]], after[["abstract_text"]])
  say_saved_inputs(verbose, "affiliations: %d before, %d after",
                   before[["affiliation_raw"]], after[["affiliation_raw"]])
  abstract_table
}

#' @title Stop When a Credited Paper Has No Saved Details
#'
#' @description
#' Every paper that is linked to an abstract needs a date. A paper without one
#' would be counted as published even when it is older than its congress: that is how a fresh copy used to give 172 instead of 170.
#'
#' @param needed_pmids Vector of PubMed numbers that are linked to an abstract.
#'   Missing values are ignored.
#' @param linked_papers Data frame with the columns \code{pmid} and
#'   \code{pub_year}, from \code{data/saved_inputs/linked_papers.csv}.
#' @param need_date Logical scalar. Also stop when a paper has a row but no year.
#'   Defaults to \code{TRUE}. \code{FALSE} suits candidates that nobody
#'   credited yet: PubMed gives no year for a few.
#' @param verbose Logical scalar. Print the count to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return \code{linked_papers} with \code{pmid} as text, one row per paper.
#'   Stops with class \code{linked_paper_missing} when a paper has no row or no year.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr distinct mutate
#' @importFrom rlang .data
#' @importFrom utils head
#'
#' @examples
#' papers <- data.frame(pmid = c(101, 102), pub_year = c(2016, NA))
#'
#' # 1. All there.
#' nrow(check_linked_papers(needed_pmids = c("101", NA), linked_papers = papers,
#'                          need_date = TRUE, verbose = FALSE))
#' #> [1] 2
#'
#' # 2. A paper without a year is fine only as a candidate.
#' nrow(check_linked_papers(needed_pmids = 102, linked_papers = papers,
#'                          need_date = FALSE, verbose = FALSE))
#' #> [1] 2
#'
#' # 3. Credited, the same paper stops the run.
#' tryCatch(check_linked_papers(needed_pmids = 102, linked_papers = papers,
#'                              need_date = TRUE, verbose = FALSE),
#'          linked_paper_missing = function(e) "stopped")
#' #> [1] "stopped"
#' @export
check_linked_papers <- function(needed_pmids, linked_papers, need_date = TRUE,
                                verbose = TRUE) {
  assertthat::assert_that(is.data.frame(linked_papers))
  assertthat::assert_that(
    assertthat::has_name(linked_papers, c("pmid", "pub_year")))
  assertthat::assert_that(assertthat::is.flag(need_date))
  assertthat::assert_that(assertthat::is.flag(verbose))
  linked_papers <- dplyr::distinct(
    dplyr::mutate(linked_papers, pmid = as.character(.data$pmid)),
    .data$pmid, .keep_all = TRUE)
  needed_pmids <- unique(as.character(needed_pmids[!is.na(needed_pmids)]))
  usable <- !need_date | !is.na(linked_papers$pub_year)
  undated <- setdiff(needed_pmids, linked_papers$pmid[usable])
  if (length(undated) > 0) {
    stop(structure(class = c("linked_paper_missing", "error", "condition"), list(
      message = sprintf(
        paste("%d linked paper(s) have no saved details or date: %s.",
              "Run Rscript scripts/update_saved_inputs.R"),
        length(undated), paste(utils::head(undated, 5), collapse = ", ")),
      call = NULL)))
  }
  say_saved_inputs(verbose, "%d linked papers, all with saved details%s",
                   length(needed_pmids), if (need_date) " and a date" else "")
  linked_papers
}

#' @title Which PubMed Searches Return a Paper
#'
#' @description
#' Repeats each saved PubMed search of an abstract and looks for its paper among
#' the first results, as many as \code{R/03_search_pubmed.R} kept. The original
#' record of which search found which paper was lost in April 2026.
#'
#' @param abstract_papers Data frame with \code{abstract_id} and \code{pmid},
#'   one row per abstract with a paper.
#' @param saved_searches Data frame with \code{abstract_id}, \code{strategy} and
#'   \code{query}, from \code{data/processed/pubmed_strategy_results.csv}.
#' @param ask_pubmed Function that takes one query and returns the PubMed
#'   numbers it finds, as text. It has to stop when PubMed does not answer, because an
#'   empty answer counts as "not found".
#' @param verbose Logical scalar. Print the count to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble with one row per abstract and search: \code{abstract_id},
#'   \code{pmid}, \code{strategy} and \code{found}.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr inner_join
#' @importFrom purrr map2_lgl
#' @importFrom tibble tibble
#'
#' @examples
#' papers <- data.frame(abstract_id = "A1", pmid = "101")
#' searches <- data.frame(abstract_id = "A1", strategy = c("title", "author"),
#'                        query = c("myoma[TI]", "Doe J[AU]"))
#'
#' # 1. A stand-in for PubMed that knows two searches.
#' answers <- list("myoma[TI]" = c("7", "8"), "Doe J[AU]" = c("101", "9"))
#' repeat_saved_searches(abstract_papers = papers, saved_searches = searches,
#'                       ask_pubmed = function(query) answers[[query]],
#'                       verbose = FALSE)$found
#' #> [1] FALSE  TRUE
#'
#' # 2. An abstract without a search gives no row.
#' nrow(repeat_saved_searches(
#'   abstract_papers = papers, saved_searches = searches[0, ],
#'   ask_pubmed = function(query) answers[[query]], verbose = FALSE))
#' #> [1] 0
#'
#' # 3. An empty search is never sent.
#' searches$query[1] <- NA
#' repeat_saved_searches(abstract_papers = papers, saved_searches = searches,
#'                       ask_pubmed = function(query) answers[[query]],
#'                       verbose = FALSE)$found
#' #> [1] FALSE  TRUE
#' @export
repeat_saved_searches <- function(abstract_papers, saved_searches, ask_pubmed,
                                  verbose = TRUE) {
  assertthat::assert_that(is.data.frame(abstract_papers))
  assertthat::assert_that(is.data.frame(saved_searches))
  assertthat::assert_that(
    assertthat::has_name(abstract_papers, c("abstract_id", "pmid")))
  assertthat::assert_that(assertthat::has_name(
    saved_searches, c("abstract_id", "strategy", "query")))
  assertthat::assert_that(is.function(ask_pubmed))
  assertthat::assert_that(assertthat::is.flag(verbose))
  to_ask <- dplyr::inner_join(abstract_papers, saved_searches,
                              by = "abstract_id",
                              relationship = "many-to-many")
  found <- purrr::map2_lgl(
    to_ask$query, as.character(to_ask$pmid),
    function(query, pmid) !is.na(query) && pmid %in% ask_pubmed(query))
  say_saved_inputs(verbose, "%d searches repeated, %d returned the paper",
                   nrow(to_ask), sum(found))
  tibble::tibble(abstract_id = to_ask$abstract_id,
                 pmid = as.character(to_ask$pmid),
                 strategy = to_ask$strategy, found = found)
}
