# utils_source_chart.R - an UpSet chart of the searches that found the papers
#
# Use it with two calls: find_paper_sources() makes the table, and
# draw_source_chart() draws it. R/06f_publication_sources.R does both for AAGL.

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_source_chart <- function(verbose, template, ...) {
  if (verbose) message("[source chart] ", sprintf(template, ...))
  invisible(NULL)
}

#' Was each paper returned for its own abstract?
#' @param published_papers Data frame with `abstract_id`, `pmid` and `doi`.
#' @param returned_papers Data frame with `abstract_id`, and `pmid` or `doi`.
#' @return A logical vector, one per published paper.
#' @noRd
was_returned <- function(published_papers, returned_papers) {
  same_pair <- function(own_number, returned_number) {
    tidy_number <- function(paper_number) {
      tolower(sub("^https?://(dx\\.)?doi\\.org/", "",
                  as.character(paper_number)))
    }
    !is.na(own_number) &
      paste(published_papers$abstract_id, tidy_number(own_number)) %in%
        paste(returned_papers$abstract_id, tidy_number(returned_number))
  }
  found <- rep(FALSE, nrow(published_papers))
  for (number_type in intersect(c("pmid", "doi"), names(returned_papers))) {
    found <- found | same_pair(published_papers[[number_type]],
                               returned_papers[[number_type]])
  }
  found
}

#' @title Which Searches Found Each Published Paper
#'
#' @description
#' Looks for every published paper among those that each search returned for the
#' same abstract. A paper counts as found by a search when its PubMed number or
#' its DOI is among them.
#'
#' @param published_papers Data frame with one row per published abstract and
#'   the columns \code{abstract_id}, \code{pmid} and \code{doi}.
#' @param returned_by_source Named list of data frames, one per search. Each has
#'   \code{abstract_id} and \code{pmid}, \code{doi} or both, one row per paper
#'   it returned. The names are shown on the chart, such as \code{"Europe PMC"}.
#' @param verbose Logical scalar. Print the count of each search to the console.
#'   Defaults to \code{TRUE}.
#'
#' @return A tibble with \code{abstract_id}, \code{pmid} and one logical column
#'   per search. Stops when a paper was found by none, because a search is then
#'   missing from the list.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr bind_cols
#' @importFrom purrr map map_lgl
#' @importFrom tibble as_tibble
#' @importFrom utils head
#'
#' @examples
#' papers <- data.frame(abstract_id = c("A1", "A2"), pmid = c("101", "102"),
#'                      doi = c("10.1/x", "10.1/y"))
#' returned <- list(
#'   PubMed = data.frame(abstract_id = c("A1", "A1"), pmid = c("101", "7")),
#'   CrossRef = data.frame(abstract_id = c("A1", "A2"),
#'                         doi = c("10.1/X", "10.1/y")))
#'
#' # 1. Each column is one search.
#' as.data.frame(find_paper_sources(published_papers = papers,
#'                                  returned_by_source = returned,
#'                                  verbose = FALSE))
#' #>   abstract_id pmid PubMed CrossRef
#' #> 1          A1  101   TRUE     TRUE
#' #> 2          A2  102  FALSE     TRUE
#'
#' # 2. How many papers each search found.
#' colSums(find_paper_sources(published_papers = papers,
#'                            returned_by_source = returned,
#'                            verbose = FALSE)[c("PubMed", "CrossRef")])
#' #>   PubMed CrossRef
#' #>        1        2
#'
#' # 3. A paper that no search explains stops the run.
#' tryCatch(
#'   find_paper_sources(published_papers = papers,
#'                      returned_by_source = returned["PubMed"],
#'                      verbose = FALSE),
#'   error = function(e) conditionMessage(e))
#' #> [1] "1 published paper(s) found by no search: A2"
#' @export
find_paper_sources <- function(published_papers, returned_by_source,
                               verbose = TRUE) {
  assertthat::assert_that(is.data.frame(published_papers))
  assertthat::assert_that(
    assertthat::has_name(published_papers, c("abstract_id", "pmid", "doi")))
  assertthat::assert_that(!anyDuplicated(published_papers$abstract_id),
                          msg = "an abstract is listed twice")
  assertthat::assert_that(is.list(returned_by_source),
                          length(returned_by_source) > 0,
                          !is.null(names(returned_by_source)))
  assertthat::assert_that(
    all(purrr::map_lgl(returned_by_source, function(returned_papers) {
      is.data.frame(returned_papers) &&
        "abstract_id" %in% names(returned_papers) &&
        any(c("pmid", "doi") %in% names(returned_papers))
    })), msg = "each search needs abstract_id and pmid or doi")
  assertthat::assert_that(assertthat::is.flag(verbose))
  say_source_chart(verbose, "input: %d published papers, %d searches",
                   nrow(published_papers), length(returned_by_source))
  found_by_source <- purrr::map(returned_by_source, function(returned_papers) {
    was_returned(published_papers, returned_papers)
  })
  for (source_name in names(found_by_source)) {
    say_source_chart(verbose, "%s found %d of %d", source_name,
                     sum(found_by_source[[source_name]]),
                     nrow(published_papers))
  }
  found_by_none <- !Reduce(`|`, found_by_source)
  if (any(found_by_none)) {
    stop(sprintf("%d published paper(s) found by no search: %s",
                 sum(found_by_none),
                 paste(utils::head(
                   published_papers$abstract_id[found_by_none], 5),
                   collapse = ", ")), call. = FALSE)
  }
  dplyr::bind_cols(
    tibble::as_tibble(published_papers[c("abstract_id", "pmid")]),
    tibble::as_tibble(found_by_source))
}

#' @title Count the Papers in Each Combination of Searches
#'
#' @description
#' The numbers behind an UpSet chart: how many papers were found by exactly this
#' combination of searches, and by no other.
#'
#' @param paper_sources Data frame from \code{find_paper_sources()}.
#' @param source_names Character vector with the names of the search columns, in
#'   the order in which a combination lists them.
#'
#' @return A tibble, largest combination first: \code{combination} (the names,
#'   joined with " + "), \code{n_sources} and \code{n_papers}. \code{n_papers}
#'   adds up to the number of rows of \code{paper_sources}.
#'
#' @importFrom assertthat assert_that has_name
#' @importFrom dplyr arrange count desc
#' @importFrom tibble tibble
#'
#' @examples
#' found <- data.frame(PubMed = c(TRUE, TRUE, FALSE),
#'                     CrossRef = c(TRUE, TRUE, TRUE))
#'
#' # 1. Two papers were found by both, one by CrossRef alone.
#' as.data.frame(count_source_combinations(
#'   paper_sources = found, source_names = c("PubMed", "CrossRef")))
#' #>         combination n_sources n_papers
#' #> 1 PubMed + CrossRef         2        2
#' #> 2          CrossRef         1        1
#'
#' # 2. Every paper is in exactly one combination.
#' sum(count_source_combinations(
#'   paper_sources = found, source_names = c("PubMed", "CrossRef"))$n_papers)
#' #> [1] 3
#'
#' # 3. The order of the names is yours.
#' count_source_combinations(
#'   paper_sources = found,
#'   source_names = c("CrossRef", "PubMed"))$combination
#' #> [1] "CrossRef + PubMed" "CrossRef"
#' @export
count_source_combinations <- function(paper_sources, source_names) {
  assertthat::assert_that(is.data.frame(paper_sources), nrow(paper_sources) > 0)
  assertthat::assert_that(assertthat::has_name(paper_sources, source_names))
  found <- as.matrix(as.data.frame(paper_sources)[source_names])
  each_paper <- tibble::tibble(
    combination = apply(found, 1, function(one_paper) {
      paste(source_names[one_paper], collapse = " + ")
    }),
    n_sources = unname(rowSums(found)))
  dplyr::arrange(
    dplyr::count(each_paper, combination, n_sources, name = "n_papers"),
    dplyr::desc(n_papers), dplyr::desc(n_sources), combination)
}

#' @title Draw an UpSet Chart of the Searches That Found the Papers
#'
#' @description
#' An UpSet chart replaces a Venn diagram when there are more than three sets.
#' Each column is one combination of searches. The dots say which searches, and
#' the bar above says how many papers were found by exactly those. The rows give
#' the total of each search and on which abstracts it was used, because a search
#' that was not used on all abstracts cannot be compared with one that was.
#'
#' @param paper_sources Data frame from \code{find_paper_sources()}.
#' @param source_notes Named character vector. The names are the search columns,
#'   in the order of the rows. The values say on which abstracts each was used,
#'   such as \code{"all 1,106 abstracts"}.
#' @param main_source Character scalar. The search that the colors compare the
#'   others with, one of the names of \code{source_notes}.
#' @param chart_title Character scalar. Title, with one \code{\%d} for the
#'   number of abstracts.
#' @param note_below Character scalar. Text below the chart.
#' @param verbose Logical scalar. Print what is drawn to the console. Defaults
#'   to \code{TRUE}.
#'
#' @return A ggplot object. Save it about 10 inches wide and 6.5 high.
#'
#' @importFrom assertthat assert_that has_name is.flag is.string
#' @importFrom ggplot2 aes annotate coord_cartesian element_blank element_text
#' @importFrom ggplot2 geom_col geom_point geom_rect geom_segment geom_text
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 labs margin scale_colour_manual scale_fill_manual theme
#' @importFrom ggplot2 theme_void
#' @importFrom stats setNames
#'
#' @examples
#' found <- data.frame(
#'   abstract_id = 1:12, pmid = 101:112,
#'   PubMed = rep(c(TRUE, TRUE, FALSE), 4),
#'   CrossRef = rep(c(TRUE, FALSE, TRUE), 4))
#' notes <- c(PubMed = "all 40 abstracts", CrossRef = "only 15 abstracts")
#'
#' # 1. The colors compare with PubMed.
#' pubmed_chart <- draw_source_chart(
#'   paper_sources = found, source_notes = notes, main_source = "PubMed",
#'   chart_title = "Where the papers of %d abstracts were found",
#'   note_below = "40 made-up abstracts.", verbose = FALSE)
#' pubmed_chart$labels$title
#' #> [1] "Where the papers of 12 abstracts were found"
#'
#' # 2. The colors compare with CrossRef.
#' crossref_chart <- draw_source_chart(
#'   paper_sources = found, source_notes = notes, main_source = "CrossRef",
#'   chart_title = "Where the papers of %d abstracts were found",
#'   note_below = "40 made-up abstracts.", verbose = FALSE)
#' crossref_chart$labels$subtitle
#' #> [1] "CrossRef found the paper of 8 (67%). The other sources added 4."
#'
#' # 3. A search without a note is refused.
#' tryCatch(
#'   draw_source_chart(
#'     paper_sources = found, source_notes = notes["PubMed"],
#'     main_source = "CrossRef", chart_title = "%d papers",
#'     note_below = "", verbose = FALSE),
#'   error = function(e) "stopped")
#' #> [1] "stopped"
#' @export
draw_source_chart <- function(
    paper_sources, source_notes, main_source,
    chart_title = "Where the papers of %d published abstracts were found",
    note_below = "", verbose = TRUE) {
  assertthat::assert_that(is.character(source_notes),
                          length(source_notes) > 0, !is.null(names(source_notes)))
  assertthat::assert_that(
    assertthat::has_name(paper_sources, names(source_notes)))
  assertthat::assert_that(assertthat::is.string(main_source),
                          main_source %in% names(source_notes))
  assertthat::assert_that(assertthat::is.string(chart_title))
  assertthat::assert_that(assertthat::is.string(note_below))
  assertthat::assert_that(assertthat::is.flag(verbose))
  source_names <- names(source_notes)
  n_papers <- nrow(paper_sources)
  combinations <- count_source_combinations(paper_sources, source_names)
  say_source_chart(verbose, "drawing %d papers in %d combinations", n_papers,
                   nrow(combinations))

  # One drawing area: the bars stand on y = 0, and each search has a row below.
  tallest <- max(combinations$n_papers)
  row_height <- tallest * 0.17
  row_centre <- stats::setNames(-row_height * seq_along(source_names) -
                                  row_height * 0.35, source_names)
  found_in <- strsplit(combinations$combination, " + ", fixed = TRUE)
  combinations$column <- seq_len(nrow(combinations))
  combinations$kind <- ifelse(
    vapply(found_in, function(one) main_source %in% one, logical(1)),
    "with", "without")
  combinations$top_row <- vapply(
    found_in, function(one) max(row_centre[one]), numeric(1))
  combinations$bottom_row <- vapply(
    found_in, function(one) min(row_centre[one]), numeric(1))
  all_dots <- expand.grid(column = combinations$column,
                          source_name = source_names, stringsAsFactors = FALSE)
  all_dots$centre <- row_centre[all_dots$source_name]
  all_dots$filled <- mapply(
    function(column, source_name) source_name %in% found_in[[column]],
    all_dots$column, all_dots$source_name)
  all_dots$kind <- combinations$kind[all_dots$column]
  totals <- colSums(as.data.frame(paper_sources)[source_names])
  # The left part: name, number of abstracts searched, and a bar with the total.
  total_bars <- data.frame(
    source_name = source_names, centre = row_centre, total = totals,
    label = sprintf("%d (%.0f%%)", totals, 100 * totals / n_papers),
    searched = unname(source_notes))
  column_width <- nrow(combinations) / 19
  name_edge <- -15.5 * column_width
  bar_start <- -4.9 * column_width
  full_bar <- 3.2 * column_width
  n_main <- totals[[main_source]]
  kind_colours <- c(with = "#0072B2", without = "#D55E00")
  kind_labels <- c(
    with = sprintf("%s found the paper (%d)", main_source, n_main),
    without = sprintf("%s missed it, another source found it (%d)", main_source,
                      n_papers - n_main))

  ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = total_bars[seq(1, nrow(total_bars), 2), ],
      ggplot2::aes(xmin = name_edge, xmax = nrow(combinations) + 0.6,
                   ymin = centre - row_height / 2, ymax = centre + row_height / 2),
      fill = "grey95") +
    ggplot2::geom_col(
      data = combinations,
      ggplot2::aes(column, n_papers, fill = kind), width = 0.7) +
    ggplot2::geom_text(
      data = combinations, ggplot2::aes(column, n_papers, label = n_papers),
      vjust = -0.5, size = 3.4) +
    ggplot2::geom_point(
      data = all_dots[!all_dots$filled, ], ggplot2::aes(column, centre),
      colour = "grey82", size = 2.3) +
    ggplot2::geom_segment(
      data = combinations,
      ggplot2::aes(x = column, xend = column, y = top_row, yend = bottom_row,
                   colour = kind), linewidth = 0.9, show.legend = FALSE) +
    ggplot2::geom_point(
      data = all_dots[all_dots$filled, ],
      ggplot2::aes(column, centre, colour = kind), size = 3.1,
      show.legend = FALSE) +
    ggplot2::geom_rect(
      data = total_bars,
      ggplot2::aes(xmin = bar_start, ymin = centre - row_height * 0.28,
                   xmax = bar_start + full_bar * total / n_papers,
                   ymax = centre + row_height * 0.28), fill = "grey45") +
    ggplot2::geom_text(
      data = total_bars,
      ggplot2::aes(bar_start + full_bar * total / n_papers + 0.15 * column_width,
                   centre, label = label), hjust = 0, size = 3) +
    ggplot2::geom_text(
      data = total_bars,
      ggplot2::aes(name_edge + 0.2 * column_width, centre + row_height * 0.2,
                   label = source_name),
      hjust = 0, size = 3.5, fontface = "bold") +
    ggplot2::geom_text(
      data = total_bars,
      ggplot2::aes(name_edge + 0.2 * column_width, centre - row_height * 0.22,
                   label = searched), hjust = 0, size = 2.75, colour = "grey30") +
    ggplot2::annotate(
      "text", x = bar_start, y = -row_height * 0.45, hjust = 0, size = 3,
      label = "Papers this source found", lineheight = 0.95) +
    ggplot2::annotate(
      "text", x = name_edge + 0.2 * column_width, y = -row_height * 0.45,
      hjust = 0, size = 3, label = "Source, and where it was used") +
    ggplot2::annotate(
      "text", x = -0.2 * column_width, y = tallest * 0.55, hjust = 1, size = 3.4,
      lineheight = 1.05,
      label = paste0("Number of abstracts whose\npaper was found by exactly\n",
                     "the sources with a colored\ndot below the bar")) +
    ggplot2::scale_fill_manual(values = kind_colours, labels = kind_labels,
                               name = NULL) +
    ggplot2::scale_colour_manual(values = kind_colours) +
    ggplot2::coord_cartesian(
      xlim = c(name_edge, nrow(combinations) + 0.6),
      ylim = c(min(row_centre) - row_height * 0.5, tallest * 1.08),
      expand = FALSE, clip = "off") +
    ggplot2::labs(
      title = sprintf(chart_title, n_papers),
      subtitle = sprintf(
        "%s found the paper of %d (%.0f%%). The other sources added %d.",
        main_source, n_main, 100 * n_main / n_papers, n_papers - n_main),
      caption = note_below) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(
        size = 11, colour = "grey20",
        margin = ggplot2::margin(t = 4, b = 6)),
      plot.caption = ggplot2::element_text(
        size = 8.5, colour = "grey30", hjust = 0, lineheight = 1.15,
        margin = ggplot2::margin(t = 8)),
      legend.position = "top", legend.justification = "left",
      legend.text = ggplot2::element_text(size = 10),
      plot.margin = ggplot2::margin(10, 12, 8, 12))
}
