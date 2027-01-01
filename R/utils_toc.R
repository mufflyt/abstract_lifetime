# utils_toc.R — find where the oral block ends in a congress supplement.
#
# Ten of the twelve congresses are truncated: the ScienceDirect listing caps at
# ~100 items, and for 2012-2021 every captured record carries an "Oral"
# section header, meaning abstraction stopped while still inside the oral block.
# Completing those frames needs one number per congress -- the page at which
# oral presentations end -- and that number is printed in the supplement's own
# table of contents.
#
# The text parsing is separated from the PDF reading so it can be tested on
# character vectors. A parser that can only be exercised by feeding it a 400-page
# PDF is a parser nobody checks.

#' Canonical session label for a table-of-contents heading.
#'
#' The printed headings are not stable across years: 2022 uses "Video Sessions"
#' and 2023 "Video Presentations", and case varies. Only the family matters.
#'
#' @param x Character vector of candidate heading text.
#' @return Character vector as long as `x`: `"Oral"`, `"Video"`, `"Poster"`, or
#'   `NA_character_` for other text and for a heading that names both oral and
#'   video sessions.
#'
#' @examples
#' # 1. The wording changes from year to year. The family does not.
#' normalize_session_label(x = c("Oral Presentations", "VIDEO SESSIONS",
#'                               "Virtual Posters"))
#' #> [1] "Oral"   "Video"  "Poster"
#'
#' # 2. A heading that names both families is left unresolved.
#' normalize_session_label(x = "Oral and Video Presentations")
#' #> [1] NA
#'
#' # 3. Text that is not a session heading.
#' normalize_session_label(x = c("Author Index", ""))
#' #> [1] NA NA
#'
#' @export
normalize_session_label <- function(x) {
  y <- tolower(trimws(x %||% ""))
  out <- rep(NA_character_, length(y))
  # Order matters: a heading reading "Oral and Video Presentations" is ambiguous
  # and must not be silently resolved, so it is matched by neither branch below.
  amb <- grepl("oral", y) & grepl("video", y)
  out[grepl("oral", y)   & !amb] <- "Oral"
  out[grepl("video", y)  & !amb] <- "Video"
  out[grepl("poster", y) & !amb] <- "Poster"
  out
}

#' Extract the S-page number from a line of table-of-contents text.
#'
#' @param x Character vector, one table-of-contents line per element.
#' @return Integer vector as long as `x`: the first S-page of each line, or `NA`
#'   where there is none.
#'
#' @examples
#' # 1. The S-page at the end of an entry.
#' toc_page_number(x = "12. Myomectomy and fertility ... S45")
#' #> [1] 45
#'
#' # 2. Several lines. A line without a page gives NA in its own place.
#' toc_page_number(x = c("Oral Presentations", "1. A study ... S1",
#'                       "2. Another ... s 12"))
#' #> [1] NA  1 12
#'
#' # 3. An ordinary page number is not an S-page.
#' toc_page_number(x = "Editorial ... 7")
#' #> [1] NA
#'
#' @export
toc_page_number <- function(x) {
  # regmatches() returns one element PER MATCH, not per input, so the hits have
  # to be placed back by position rather than assumed parallel to x.
  m <- regexpr("\\bS[[:space:]]?[0-9]+", x, perl = TRUE, ignore.case = TRUE)
  n <- rep(NA_integer_, length(x))
  hit <- m > 0
  if (any(hit)) n[hit] <- as.integer(gsub("[^0-9]", "", regmatches(x, m)))
  n
}

#' Locate session-block boundaries in supplement table-of-contents text.
#'
#' Walks the lines in order. A line that is a session heading opens a block; the
#' first S-page seen after it starts that block, and the last S-page before the
#' next heading ends it.
#'
#' @param lines Character vector, the table of contents in printed order.
#' @param min_items Integer. A block yielding fewer entries than this is
#'   reported but flagged, because a stray heading in running text can otherwise
#'   masquerade as a session.
#' @return A data frame with one row per session family, in page order:
#'   `section`, `heading`, `first_page`, `last_page`, `n_entries` and `sparse`,
#'   which is `TRUE` below `min_items`. Several headings of one family are
#'   merged into one row. Zero rows when no heading is recognised -- callers
#'   must treat that as failure, not as "no sections".
#'
#' @examples
#' # 1. Oral abstracts run from S1 to S12, and videos start at S37.
#' contents_page <- c("Oral Presentations", "1. A study ... S1",
#'                    "2. Another ... S12", "Video Sessions",
#'                    "91. A video ... S37")
#' find_session_boundaries(lines = contents_page, min_items = 1)
#' #>   section            heading first_page last_page n_entries sparse
#' #> 1    Oral Oral Presentations          1        12         2  FALSE
#' #> 2   Video     Video Sessions         37        37         1  FALSE
#'
#' # 2. A higher minimum marks blocks with too few entries as sparse.
#' find_session_boundaries(lines = contents_page, min_items = 2)$sparse
#' #> [1] FALSE  TRUE
#'
#' # 3. The oral block is often printed under several headings. They are merged.
#' split_block <- c("Oral Session 1", "1. A ... S1", "2. B ... S4",
#'                  "Oral Session 2", "3. C ... S9")
#' find_session_boundaries(lines = split_block, min_items = 3)[
#'   c("section", "first_page", "last_page", "n_entries")]
#' #>   section first_page last_page n_entries
#' #> 1    Oral          1         9         3
#'
#' # 4. No heading recognized: zero rows, to be treated as a failure.
#' nrow(find_session_boundaries(lines = "Author Index", min_items = 3))
#' #> [1] 0
#'
#' @export
find_session_boundaries <- function(lines, min_items = 3L) {
  lines <- as.character(lines)
  lab <- normalize_session_label(lines)
  pg  <- toc_page_number(lines)

  # A heading is a short line that names a session family and carries no page
  # reference of its own; "see Oral Presentations, page S4" is not a heading.
  is_head <- !is.na(lab) & is.na(pg) & nchar(trimws(lines)) <= 60

  if (!any(is_head)) {
    return(data.frame(section = character(0), heading = character(0),
                      first_page = integer(0), last_page = integer(0),
                      n_entries = integer(0), stringsAsFactors = FALSE))
  }

  idx <- which(is_head)
  ends <- c(idx[-1] - 1L, length(lines))
  out <- lapply(seq_along(idx), function(k) {
    span <- seq.int(idx[k], ends[k])
    p <- pg[span]; p <- p[!is.na(p)]
    data.frame(section = lab[idx[k]], heading = trimws(lines[idx[k]]),
               first_page = if (length(p)) min(p) else NA_integer_,
               last_page  = if (length(p)) max(p) else NA_integer_,
               n_entries  = length(p), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)

  # Merge repeated headings of the same family: supplements often break the
  # oral block across several "Open Communications" headings under one session.
  agg <- lapply(split(out, out$section), function(g) data.frame(
    section = g$section[1], heading = paste(unique(g$heading), collapse = " | "),
    first_page = suppressWarnings(min(g$first_page, na.rm = TRUE)),
    last_page  = suppressWarnings(max(g$last_page,  na.rm = TRUE)),
    n_entries  = sum(g$n_entries), stringsAsFactors = FALSE))
  agg <- do.call(rbind, agg)
  agg <- agg[order(agg$first_page), , drop = FALSE]
  agg$sparse <- agg$n_entries < min_items
  rownames(agg) <- NULL
  agg
}

#' Use `b` when `a` is NULL
#' @param a Value to use when there is one.
#' @param b Value to use otherwise.
#' @return `a` or `b`.
#' @noRd
`%||%` <- function(a, b) if (is.null(a)) b else a
