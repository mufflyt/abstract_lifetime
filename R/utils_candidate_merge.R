# utils_candidate_merge.R - add supplementary search hits to the candidate pool.
#
# R/03b_search_crossref.R used to carry four copies of this step. Each compared
# PMIDs without the abstract they belong to, so a paper already found for one
# abstract was never offered to another, and each carried its own version of the
# supplement rule that removed every regular JMIG paper of 2012-2023. Together
# they discarded 27 papers that reviewers later linked by hand. See
# docs/FAILURE_MODES.md F20 and tests/testthat/test-candidate_merge.R.

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_merge <- function(verbose, template, ...) {
  if (verbose) message("[candidate merge] ", sprintf(template, ...))
  invisible(NULL)
}

#' Give an empty pool the two key columns, and store every column as text
#' @param candidate_pool Candidate pool, possibly without rows or columns.
#' @return The pool with text columns, or an empty one with `abstract_id` and
#'   `pmid`.
#' @noRd
standardise_pool <- function(candidate_pool) {
  if (nrow(candidate_pool) == 0 && !"pmid" %in% names(candidate_pool)) {
    return(tibble::tibble(abstract_id = character(), pmid = character()))
  }
  dplyr::mutate(candidate_pool,
                dplyr::across(dplyr::everything(), as.character))
}

#' Pairs of abstract and PMID that the pool does not hold yet
#'
#' The comparison is on the PAIR. The same paper can be a candidate for several
#' abstracts, and must be offered to each of them.
#' @param source_candidates Results of one search, with `abstract_id` and
#'   `pmid`.
#' @param candidate_pool Pool from `standardise_pool()`.
#' @return A tibble of distinct `abstract_id` and `pmid` pairs, without blank
#'   PMIDs.
#' @noRd
find_new_pairs <- function(source_candidates, candidate_pool) {
  source_candidates |>
    dplyr::transmute(abstract_id = as.character(.data$abstract_id),
                     pmid = trimws(as.character(.data$pmid))) |>
    dplyr::filter(!is.na(.data$pmid), .data$pmid != "") |>
    dplyr::distinct() |>
    dplyr::anti_join(candidate_pool, by = c("abstract_id", "pmid"))
}

#' Remove records of the congress supplement itself
#' @param publication_details One row per paper, as PubMed describes it.
#' @param cfg Settings from `config.yml`.
#' @param is_supplement Function that takes one row and `cfg` and returns TRUE
#'   for a supplement record.
#' @return The rows that are not supplement records. All of them when there are
#'   none.
#' @noRd
drop_supplement_records <- function(publication_details, cfg, is_supplement) {
  if (nrow(publication_details) == 0) return(publication_details)
  from_supplement <- vapply(
    seq_len(nrow(publication_details)),
    function(row_number) {
      isTRUE(is_supplement(publication_details[row_number, ], cfg))
    },
    logical(1))
  publication_details[!from_supplement, ]
}

#' @title Add One Search Source to the PubMed Candidate Pool
#'
#' @description
#' Takes the papers a supplementary search found, looks up the PubMed record of
#' each paper that is new for its abstract, removes records of the congress
#' supplement itself, and appends the rest to the candidate pool.
#'
#' @param source_candidates Data frame. One row per paper a search returned for
#'   an abstract, with columns \code{abstract_id} and \code{pmid}. Rows with a
#'   missing or blank PMID are ignored. May have zero rows.
#' @param candidate_pool Data frame. The current pool, with columns
#'   \code{abstract_id} and \code{pmid} plus any \code{pub_*} columns. An empty
#'   tibble is accepted.
#' @param cfg List. The parsed \code{config.yml}, passed to
#'   \code{fetch_details} and \code{is_supplement}.
#' @param source_label Character scalar. Name of the search, written to the
#'   \code{strategies} column and used in messages.
#' @param fetch_details Function of \code{(pmids, cfg)} that returns one row per
#'   PMID. Defaults to \code{fetch_pubmed_details()}.
#' @param is_supplement Function of \code{(details_row, cfg)} that returns
#'   \code{TRUE} for a record of the congress supplement. Defaults to
#'   \code{is_supplement_article()}.
#' @param verbose Logical scalar. Print the inputs, each step and the result to
#'   the console. Defaults to \code{TRUE}.
#'
#' @return A tibble: the pool with the new candidates added, one row per
#'   abstract and PMID, every column stored as character. Nothing is written to
#'   disk. Warns when PubMed does not return a requested paper.
#'
#' @importFrom assertthat assert_that has_name is.flag is.string
#' @importFrom dplyr across bind_rows distinct everything inner_join mutate
#'
#' @examples
#' # A stand-in for PubMed, so the examples need no network.
#' look_up <- function(pmids, cfg) {
#'   tibble::tibble(pmid = pmids, pub_title = paste("Paper", pmids))
#' }
#' never_supplement <- function(details_row, cfg) FALSE
#' pool <- tibble::tibble(abstract_id = "AAGL2020_001", pmid = "111")
#'
#' # 1. The same paper found for a second abstract is added for it too.
#' merge_candidate_source(
#'   source_candidates = tibble::tibble(
#'     abstract_id = "AAGL2020_002", pmid = "111"),
#'   candidate_pool = pool, cfg = list(), source_label = "europmc",
#'   fetch_details = look_up, is_supplement = never_supplement,
#'   verbose = FALSE) |>
#'   as.data.frame()
#' #>    abstract_id pmid pub_title strategies n_strategies
#' #> 1 AAGL2020_001  111      <NA>       <NA>         <NA>
#' #> 2 AAGL2020_002  111 Paper 111    europmc            1
#'
#' # 2. A pair the pool already holds changes nothing.
#' merge_candidate_source(
#'   source_candidates = pool, candidate_pool = pool, cfg = list(),
#'   source_label = "openalex", fetch_details = look_up,
#'   is_supplement = never_supplement, verbose = TRUE) |>
#'   as.data.frame()
#' #> [candidate merge] openalex: 1 rows found, pool holds 1 rows
#' #> [candidate merge] openalex: nothing new
#' #>    abstract_id pmid
#' #> 1 AAGL2020_001  111
#'
#' # 3. A record of the supplement itself is left out.
#' merge_candidate_source(
#'   source_candidates = tibble::tibble(
#'     abstract_id = "AAGL2015_001", pmid = c("222", "333")),
#'   candidate_pool = pool, cfg = list(),
#'   source_label = "semantic_scholar", fetch_details = look_up,
#'   is_supplement = function(details_row, cfg) details_row$pmid == "333",
#'   verbose = FALSE) |>
#'   as.data.frame()
#' #>    abstract_id pmid pub_title       strategies n_strategies
#' #> 1 AAGL2020_001  111      <NA>             <NA>         <NA>
#' #> 2 AAGL2015_001  222 Paper 222 semantic_scholar            1
#'
#' @export
merge_candidate_source <- function(source_candidates, candidate_pool, cfg,
                                   source_label,
                                   fetch_details = fetch_pubmed_details,
                                   is_supplement = is_supplement_article,
                                   verbose = TRUE) {
  assertthat::assert_that(is.data.frame(source_candidates),
                          is.data.frame(candidate_pool), is.list(cfg))
  assertthat::assert_that(assertthat::is.string(source_label),
                          assertthat::is.flag(verbose))
  assertthat::assert_that(is.function(fetch_details), is.function(is_supplement))

  candidate_pool <- standardise_pool(candidate_pool)
  assertthat::assert_that(assertthat::has_name(candidate_pool, "abstract_id"),
                          assertthat::has_name(candidate_pool, "pmid"))
  say_merge(verbose, "%s: %d rows found, pool holds %d rows",
            source_label, nrow(source_candidates), nrow(candidate_pool))
  if (nrow(source_candidates) == 0) return(candidate_pool)
  assertthat::assert_that(
    assertthat::has_name(source_candidates, "abstract_id"),
    assertthat::has_name(source_candidates, "pmid"))

  new_pairs <- find_new_pairs(source_candidates, candidate_pool)
  if (nrow(new_pairs) == 0) {
    say_merge(verbose, "%s: nothing new", source_label)
    return(candidate_pool)
  }

  wanted_pmids <- unique(new_pairs$pmid)
  say_merge(verbose, "%s: %d new pairs, looking up %d papers in PubMed",
            source_label, nrow(new_pairs), length(wanted_pmids))
  publication_details <- fetch_details(wanted_pmids, cfg)
  returned_pmids <- if (nrow(publication_details) == 0) character() else
    as.character(publication_details$pmid)
  n_unreturned <- length(setdiff(wanted_pmids, returned_pmids))
  if (n_unreturned > 0) {
    warning(sprintf("PubMed did not return %d of %d papers from %s",
                    n_unreturned, length(wanted_pmids), source_label),
            call. = FALSE)
  }
  if (nrow(publication_details) == 0) return(candidate_pool)

  article_details <- drop_supplement_records(publication_details, cfg,
                                             is_supplement)
  say_merge(verbose, "%s: %d supplement records removed", source_label,
            nrow(publication_details) - nrow(article_details))

  new_candidates <- article_details |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    dplyr::inner_join(new_pairs, by = "pmid",
                      relationship = "many-to-many") |>
    dplyr::mutate(strategies = source_label, n_strategies = "1")
  extended_pool <- dplyr::bind_rows(candidate_pool, new_candidates) |>
    dplyr::distinct(.data$abstract_id, .data$pmid, .keep_all = TRUE)
  say_merge(verbose, "%s: %d candidates added, pool now holds %d rows",
            source_label, nrow(extended_pool) - nrow(candidate_pool),
            nrow(extended_pool))
  extended_pool
}
