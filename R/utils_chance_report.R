# utils_chance_report.R - sentences and figures for the Results section.
#
# Turns the logistic model into plain sentences and figures for a clinical
# reader: chances in percent, no odds ratios. The sentence style follows
# mysterycall_abstract_numbers() and the look of the figures follows
# mysterycall_theme_green_journal(), both in mufflyt/mysterycall. That package
# writes sentences about waiting times. Here the outcome is a published paper.

source(here::here("R", "utils_publication_models.R"))

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_chance_report <- function(verbose, template, ...) {
  if (verbose) message("[chance report] ", sprintf(template, ...))
  invisible(NULL)
}

#' Write a p value, never as zero
#' @param p_value A number.
#' @return Text such as `p = 0.067` or `p < 0.001`.
#' @noRd
write_p_value <- function(p_value) {
  ifelse(p_value < 0.001, "p < 0.001", sprintf("p = %.3f", p_value))
}

#' Start a sentence with a capital letter
#' @param words Text.
#' @return The text with its first letter in upper case.
#' @noRd
start_sentence <- function(words) {
  paste0(toupper(substr(words, 1, 1)), substring(words, 2))
}

#' Write a count in words up to ten
#' @param count A whole number.
#' @return Text such as `four`, or the number itself above ten.
#' @noRd
count_in_words <- function(count) {
  number_words <- c("one", "two", "three", "four", "five", "six", "seven",
                    "eight", "nine", "ten")
  if (count %in% seq_along(number_words)) number_words[count] else
    as.character(count)
}

#' Add the reader's name of each group, and stop where one is missing
#' @param chances Table of estimate_publication_chances().
#' @param group_names Table with predictor, group and group_name.
#' @return `chances` with the column `group_name`.
#' @noRd
name_the_groups <- function(chances, group_names) {
  assertthat::assert_that(is.data.frame(chances), is.data.frame(group_names))
  assertthat::assert_that(
    assertthat::has_name(group_names, c("predictor", "group", "group_name")))
  named <- dplyr::left_join(
    dplyr::mutate(chances, group = as.character(group)),
    dplyr::mutate(dplyr::distinct(dplyr::select(
      group_names, predictor, group, group_name)),
      group = as.character(group)),
    by = c("predictor", "group"))
  without_name <- dplyr::filter(named, is.na(group_name))
  if (nrow(without_name) > 0) {
    stop("No group_name for: ",
         paste(without_name$predictor, without_name$group, collapse = ", "),
         call. = FALSE)
  }
  named
}

#' @title Write Results Sentences About the Chance of Publication
#'
#' @description
#' Writes one sentence pair per predictor, in words for a clinical reader. A
#' clear difference (p below \code{alpha}) is given as percentages, percentage
#' points and papers per 100 abstracts. Any other difference is reported as not
#' clear, with the same numbers.
#'
#' @param chances Data frame from \code{estimate_publication_chances()}.
#' @param group_names Data frame with the columns \code{predictor}, \code{group}
#'   and \code{group_name}. The name is a plural that can start a sentence, such
#'   as \code{"randomized trials"}.
#' @param alpha Numeric scalar. Differences with a p value below it are called
#'   clear. Defaults to \code{0.05}.
#' @param verbose Logical scalar. Print each sentence to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble with the columns \code{predictor}, \code{clear_difference}
#'   and \code{sentence}, one row per compared group.
#'
#' @importFrom assertthat assert_that has_name is.flag is.number
#' @importFrom dplyr distinct filter left_join mutate select
#' @importFrom purrr pmap_chr walk
#' @importFrom tibble tibble
#'
#' @examples
#' chances <- data.frame(
#'   predictor = "is_rct", group = c("FALSE", "TRUE"),
#'   chance_pct = c(14.8, 30.4), conf_low_pct = c(12.5, 21.1),
#'   conf_high_pct = c(17.1, 39.7), difference_pct = c(NA, 15.6),
#'   difference_low_pct = c(NA, 6.1), difference_high_pct = c(NA, 25.2),
#'   p_value = c(NA, 0.0014), n_abstracts = 1018)
#' names_to_show <- data.frame(
#'   predictor = "is_rct", group = c("TRUE", "FALSE"),
#'   group_name = c("randomized trials", "all other study designs"))
#'
#' # 1. A clear difference.
#' written <- write_chance_sentences(
#'   chances = chances, group_names = names_to_show, alpha = 0.05,
#'   verbose = FALSE)
#' cat(strwrap(written$sentence, 70), sep = "\n")
#' #> Randomized trials were published more often: 30.4% became a full
#' #> paper, compared with 14.8% of all other study designs. The difference
#' #> was 15.6 percentage points (95% CI 6.1 to 25.2, p = 0.001), or about
#' #> 16 more papers for every 100 abstracts.
#'
#' # 2. A stricter limit turns it into an unclear one.
#' stricter <- write_chance_sentences(
#'   chances = chances, group_names = names_to_show, alpha = 0.001,
#'   verbose = FALSE)
#' stricter$clear_difference
#' #> [1] FALSE
#' cat(strwrap(stricter$sentence, 70), sep = "\n")
#' #> We found no clear difference between randomized trials (30.4% became
#' #> a full paper) and all other study designs (14.8%). The difference was
#' #> 15.6 percentage points (95% CI 6.1 to 25.2, p = 0.001).
#'
#' # 3. A group that publishes less.
#' fewer <- transform(chances, chance_pct = c(30.4, 14.8),
#'                    difference_pct = c(NA, -15.6),
#'                    difference_low_pct = c(NA, -25.2),
#'                    difference_high_pct = c(NA, -6.1))
#' less_often <- write_chance_sentences(
#'   chances = fewer, group_names = names_to_show, alpha = 0.05,
#'   verbose = FALSE)
#' grepl("published less often", less_often$sentence)
#' #> [1] TRUE
#' @export
write_chance_sentences <- function(chances, group_names, alpha = 0.05,
                                   verbose = TRUE) {
  assertthat::assert_that(assertthat::is.number(alpha), alpha > 0, alpha < 1)
  assertthat::assert_that(assertthat::is.flag(verbose))
  named_chances <- name_the_groups(chances, group_names)
  first_groups <- dplyr::select(
    dplyr::filter(named_chances, is.na(difference_pct)),
    predictor, first_name = group_name, first_chance = chance_pct)
  compared <- dplyr::left_join(
    dplyr::filter(named_chances, !is.na(difference_pct)),
    first_groups, by = "predictor")
  compared <- dplyr::mutate(compared, clear_difference = p_value < alpha)

  write_one <- function(group_name, chance_pct, first_name, first_chance,
                        difference_pct, difference_low_pct,
                        difference_high_pct, p_value, clear_difference, ...) {
    gap <- sprintf(
      "%.1f percentage points (95%% CI %.1f to %.1f, %s)",
      if (clear_difference) abs(difference_pct) else difference_pct,
      if (clear_difference) min(abs(c(difference_low_pct, difference_high_pct)))
      else difference_low_pct,
      if (clear_difference) max(abs(c(difference_low_pct, difference_high_pct)))
      else difference_high_pct,
      write_p_value(p_value))
    if (!clear_difference) {
      return(sprintf(
        paste("We found no clear difference between %s (%.1f%% became a full",
              "paper) and %s (%.1f%%). The difference was %s."),
        group_name, chance_pct, first_name, first_chance, gap))
    }
    more <- difference_pct > 0
    sprintf(
      paste("%s were published %s often: %.1f%% became a full paper, compared",
            "with %.1f%% of %s. The difference was %s, or about %.0f %s papers",
            "for every 100 abstracts."),
      start_sentence(group_name), if (more) "more" else "less", chance_pct,
      first_chance, first_name, gap, abs(difference_pct),
      if (more) "more" else "fewer")
  }
  sentences <- tibble::tibble(
    predictor = compared$predictor,
    clear_difference = compared$clear_difference,
    sentence = purrr::pmap_chr(compared, write_one))
  purrr::walk(sentences$sentence,
              function(one) say_chance_report(verbose, "%s", one))
  sentences
}

#' @title Write the Results Sentence About the Number of Authors
#'
#' @description
#' Says how the chance of publication rises with the number of authors, and from
#' which count on it stays within one percentage point of its highest value.
#'
#' @param author_curve Data frame from \code{estimate_author_curve()}.
#' @param alpha Numeric scalar. The link is called clear when the p value of any
#'   effect is below it. Defaults to \code{0.05}.
#' @param verbose Logical scalar. Print the sentence to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return One character string.
#'
#' @importFrom assertthat assert_that has_name is.flag is.number
#' @importFrom dplyr arrange filter
#'
#' @examples
#' curve <- data.frame(n_authors = 1:6,
#'                     chance_pct = c(6, 11, 16, 18, 18.2, 18),
#'                     p_any_effect = 0.017)
#'
#' # 1. A rise that stops at four authors.
#' cat(strwrap(write_author_sentence(
#'   author_curve = curve, alpha = 0.05, verbose = FALSE), 70), sep = "\n")
#' #> Abstracts from very small teams were published less often. The chance
#' #> of a full paper rose from 6.0% with one author to 18.0% with four,
#' #> and did not rise further with more authors (p = 0.017).
#'
#' # 2. No clear link.
#' unclear <- transform(curve, p_any_effect = 0.4)
#' cat(strwrap(write_author_sentence(
#'   author_curve = unclear, alpha = 0.05, verbose = FALSE), 70), sep = "\n")
#' #> We found no clear link between the number of authors and publication
#' #> (p = 0.400).
#'
#' # 3. A stricter limit.
#' startsWith(write_author_sentence(
#'   author_curve = curve, alpha = 0.01, verbose = FALSE), "We found no")
#' #> [1] TRUE
#' @export
write_author_sentence <- function(author_curve, alpha = 0.05, verbose = TRUE) {
  assertthat::assert_that(is.data.frame(author_curve), nrow(author_curve) > 1)
  assertthat::assert_that(assertthat::has_name(
    author_curve, c("n_authors", "chance_pct", "p_any_effect")))
  assertthat::assert_that(assertthat::is.number(alpha), alpha > 0, alpha < 1)
  assertthat::assert_that(assertthat::is.flag(verbose))
  ordered_curve <- dplyr::arrange(author_curve, n_authors)
  p_words <- write_p_value(ordered_curve$p_any_effect[1])
  if (ordered_curve$p_any_effect[1] >= alpha) {
    sentence <- sprintf(paste("We found no clear link between the number of",
                              "authors and publication (%s)."), p_words)
  } else {
    fewest <- ordered_curve[1, ]
    highest <- max(ordered_curve$chance_pct)
    levels_off <- dplyr::filter(ordered_curve, chance_pct >= highest - 1)[1, ]
    sentence <- sprintf(
      paste("Abstracts from very small teams were published less often. The",
            "chance of a full paper rose from %.1f%% with %s author%s to %.1f%%",
            "with %s, and did not rise further with more authors (%s)."),
      fewest$chance_pct, count_in_words(fewest$n_authors),
      if (fewest$n_authors == 1) "" else "s", levels_off$chance_pct,
      count_in_words(levels_off$n_authors), p_words)
  }
  say_chance_report(verbose, "%s", sentence)
  sentence
}

#' The look of the figures: white, sans serif, black axes, 10 points
#' @return A ggplot2 theme.
#' @noRd
journal_look <- function() {
  ggplot2::theme_minimal(base_size = 10, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 12),
      plot.subtitle = ggplot2::element_text(colour = "grey25", size = 9.5,
                                            lineheight = 1.15),
      plot.caption = ggplot2::element_text(colour = "grey35", size = 8,
                                           hjust = 0, lineheight = 1.15),
      plot.title.position = "plot", plot.caption.position = "plot",
      axis.line.x = ggplot2::element_line(colour = "black", linewidth = 0.4),
      axis.ticks.x = ggplot2::element_line(colour = "black", linewidth = 0.3),
      axis.text = ggplot2::element_text(colour = "black", size = 9),
      axis.title = ggplot2::element_text(size = 9.5),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "grey92",
                                                 linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(8, 12, 8, 8))
}

#' @title Draw the Chance of Publication in Each Group
#'
#' @description
#' One row per group, with the chance as a dot, its 95\% interval as a line and
#' the number written beside it. Clear differences are blue and the rest grey.
#'
#' @param chances Data frame from \code{estimate_publication_chances()}.
#' @param group_names Data frame with the columns \code{predictor}, \code{group}
#'   and \code{group_name}.
#' @param alpha Numeric scalar. Differences with a p value below it are drawn as
#'   clear. Defaults to \code{0.05}.
#' @param verbose Logical scalar. Print what is drawn to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A ggplot object.
#'
#' @importFrom assertthat assert_that is.flag is.number
#' @importFrom dplyr arrange group_by mutate ungroup
#' @importFrom ggplot2 aes element_blank element_line element_rect element_text
#' @importFrom ggplot2 facet_grid geom_linerange geom_point geom_text ggplot labs
#' @importFrom ggplot2 margin scale_colour_manual scale_x_continuous theme
#' @importFrom ggplot2 theme_minimal unit
#' @importFrom stats reorder
#'
#' @examples
#' chances <- data.frame(
#'   predictor = "is_rct", group = c("FALSE", "TRUE"),
#'   chance_pct = c(14.8, 30.4), conf_low_pct = c(12.5, 21.1),
#'   conf_high_pct = c(17.1, 39.7), difference_pct = c(NA, 15.6),
#'   difference_low_pct = c(NA, 6.1), difference_high_pct = c(NA, 25.2),
#'   p_value = c(NA, 0.0014), n_abstracts = 1018)
#' names_to_show <- data.frame(
#'   predictor = "is_rct", group = c("TRUE", "FALSE"),
#'   group_name = c("randomized trials", "all other study designs"))
#'
#' # 1. The figure is an ordinary ggplot object.
#' figure <- draw_chance_figure(
#'   chances = chances, group_names = names_to_show, alpha = 0.05,
#'   verbose = FALSE)
#' inherits(figure, "ggplot")
#' #> [1] TRUE
#' figure$labels$title
#' #> [1] "Chance that an abstract became a full paper, by type of abstract"
#'
#' # 2. A stricter limit draws the same numbers in grey.
#' stricter <- draw_chance_figure(
#'   chances = chances, group_names = names_to_show, alpha = 0.001,
#'   verbose = FALSE)
#' unique(as.character(stricter$data$shade))
#' #> [1] "No clear difference"
#'
#' # 3. Every group has one row in the data of the figure.
#' every_row <- draw_chance_figure(
#'   chances = chances, group_names = names_to_show, alpha = 0.05,
#'   verbose = FALSE)
#' every_row$data$row_label
#' #> [1] "All other study designs" "Randomized trials"
#' @export
draw_chance_figure <- function(chances, group_names, alpha = 0.05,
                               verbose = TRUE) {
  assertthat::assert_that(assertthat::is.number(alpha), alpha > 0, alpha < 1)
  assertthat::assert_that(assertthat::is.flag(verbose))
  named_chances <- dplyr::ungroup(dplyr::mutate(
    dplyr::group_by(name_the_groups(chances, group_names), predictor),
    smallest_p = min(p_value, na.rm = TRUE),
    largest_gap = max(abs(difference_pct), na.rm = TRUE)))
  panel_order <- unique(dplyr::arrange(named_chances, smallest_p)$predictor)
  named_chances <- dplyr::mutate(
    named_chances,
    shade = factor(ifelse(smallest_p < alpha, "Clear difference",
                          "No clear difference"),
                   levels = c("Clear difference", "No clear difference")),
    panel = factor(predictor, levels = panel_order),
    row_label = start_sentence_each(group_name),
    compared_group = !is.na(difference_pct),
    gap_label = ifelse(
      is.na(difference_pct), "",
      sprintf("%+.1f points (%.1f to %.1f)\n%s", difference_pct,
              difference_low_pct, difference_high_pct,
              write_p_value(p_value))))
  right_edge <- max(named_chances$conf_high_pct)
  say_chance_report(verbose, "drawing %d groups of %d predictors",
                    nrow(named_chances), length(panel_order))
  ggplot2::ggplot(named_chances,
                  ggplot2::aes(
                    chance_pct, colour = shade,
                    # The compared group goes on top, its reference below.
                    stats::reorder(row_label, compared_group))) +
    ggplot2::geom_linerange(
      ggplot2::aes(xmin = conf_low_pct, xmax = conf_high_pct),
      linewidth = 0.7) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", chance_pct)),
                       vjust = -0.85, size = 3, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(x = right_edge + 2, label = gap_label),
                       hjust = 0, size = 2.9, lineheight = 1, vjust = 0.5,
                       show.legend = FALSE) +
    ggplot2::facet_grid(panel ~ ., scales = "free_y", space = "free_y") +
    ggplot2::scale_colour_manual(
      values = c("Clear difference" = "#0072B2",
                 "No clear difference" = "grey45"), drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(
      limits = c(0, right_edge + 22),
      breaks = seq(0, floor(right_edge / 10) * 10, 10),
      labels = function(percent) paste0(percent, "%")) +
    ggplot2::labs(
      title = "Chance that an abstract became a full paper, by type of abstract",
      subtitle = paste0(
        "Each dot is the chance for that type, with the other characteristics ",
        "held equal.\nThe line is the 95% confidence interval. On the right: ",
        "the difference between the two types."),
      x = "Chance of becoming a full paper", y = NULL,
      caption = sprintf("%s abstracts presented at the AAGL congress, 2012 to 2023.",
                        format(named_chances$n_abstracts[1], big.mark = ","))) +
    journal_look() +
    ggplot2::theme(strip.text = ggplot2::element_blank(),
                   panel.spacing.y = ggplot2::unit(9, "pt"),
                   legend.position = "top",
                   legend.justification = "left")
}

#' Start each text of a vector with a capital letter
#' @param words Character vector.
#' @return The texts with an upper-case first letter.
#' @noRd
start_sentence_each <- function(words) {
  vapply(words, start_sentence, character(1), USE.NAMES = FALSE)
}

#' @title Draw the Chance of Publication by Number of Authors
#'
#' @description
#' The chance of a full paper for each number of authors, with its 95\% interval
#' and the number of abstracts behind each point.
#'
#' @param author_curve Data frame from \code{estimate_author_curve()}.
#' @param verbose Logical scalar. Print what is drawn to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A ggplot object.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr mutate
#' @importFrom ggplot2 aes element_blank element_line geom_line geom_point
#' @importFrom ggplot2 geom_ribbon geom_text ggplot labs scale_x_continuous
#' @importFrom ggplot2 scale_y_continuous theme
#'
#' @examples
#' curve <- data.frame(
#'   n_authors = 1:4, chance_pct = c(6, 11, 16, 18),
#'   conf_low_pct = c(3, 7, 12, 14), conf_high_pct = c(12, 16, 20, 22),
#'   abstracts_with_count = c(61, 130, 185, 190), n_abstracts = 1018)
#'
#' # 1. An ordinary ggplot object.
#' figure <- draw_author_figure(author_curve = curve, verbose = FALSE)
#' inherits(figure, "ggplot")
#' #> [1] TRUE
#' # The axis says what is counted.
#' figure$labels$x
#' #> [1] "Number of authors on the abstract (number of abstracts below)"
#'
#' # 2. A part of the curve.
#' part <- draw_author_figure(author_curve = curve[1:2, ], verbose = FALSE)
#' nrow(part$data)
#' #> [1] 2
#'
#' # 3. The number of abstracts is in the note under the figure.
#' larger <- draw_author_figure(
#'   author_curve = transform(curve, n_abstracts = 2036), verbose = FALSE)
#' larger$labels$caption
#' #> [1] "2,036 abstracts presented at the AAGL congress, 2012 to 2023."
#' @export
draw_author_figure <- function(author_curve, verbose = TRUE) {
  assertthat::assert_that(is.data.frame(author_curve))
  assertthat::assert_that(assertthat::has_name(
    author_curve, c("n_authors", "chance_pct", "conf_low_pct", "conf_high_pct",
                    "abstracts_with_count", "n_abstracts")))
  assertthat::assert_that(assertthat::is.flag(verbose))
  say_chance_report(verbose, "drawing %d author counts", nrow(author_curve))
  axis_labels <- sprintf("%d\n(%d)", as.integer(author_curve$n_authors),
                         as.integer(author_curve$abstracts_with_count))
  ggplot2::ggplot(author_curve, ggplot2::aes(n_authors, chance_pct)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = conf_low_pct, ymax = conf_high_pct),
      fill = "#0072B2", alpha = 0.15) +
    ggplot2::geom_line(colour = "#0072B2", linewidth = 0.8) +
    ggplot2::geom_point(colour = "#0072B2", size = 2.4) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", chance_pct)),
                       vjust = -1, size = 3.1) +
    ggplot2::scale_x_continuous(breaks = author_curve$n_authors,
                                labels = axis_labels) +
    ggplot2::scale_y_continuous(
      limits = c(0, max(author_curve$conf_high_pct) + 2),
      labels = function(percent) paste0(percent, "%")) +
    ggplot2::labs(
      title = "Chance that an abstract became a full paper, by number of authors",
      subtitle = paste0(
        "Each dot is the chance with that many authors, with the other ",
        "characteristics held equal.\nThe shaded band is the 95% confidence ",
        "interval."),
      x = "Number of authors on the abstract (number of abstracts below)",
      y = "Chance of becoming a full paper",
      caption = sprintf(paste("%s abstracts presented at the AAGL congress, 2012",
                              "to 2023."),
                        format(author_curve$n_abstracts[1], big.mark = ","))) +
    journal_look() +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "grey92",
                                                 linewidth = 0.3),
      axis.line.y = ggplot2::element_line(colour = "black", linewidth = 0.4))
}

#' Save a figure as PNG, PDF and TIFF at 300 dots per inch
#' @param figure A ggplot object.
#' @param figure_folder Folder to save in.
#' @param file_stem File name without its ending.
#' @param height,width Size in inches. 7 wide is two columns of a journal.
#' @param verbose TRUE to print the paths.
#' @return The three paths.
#' @noRd
save_journal_figure <- function(figure, figure_folder, file_stem, height,
                                verbose = TRUE, width = 7) {
  dir.create(figure_folder, showWarnings = FALSE, recursive = TRUE)
  figure_paths <- file.path(figure_folder,
                            paste0(file_stem, c(".png", ".pdf", ".tiff")))
  purrr::walk(figure_paths, function(one_path) {
    compression <- if (grepl("tiff$", one_path)) list(compression = "lzw") else
      list()
    do.call(ggplot2::ggsave, c(list(
      filename = one_path, plot = figure, width = width, height = height,
      dpi = 300, bg = "white"), compression))
    say_chance_report(verbose, "saved %s", one_path)
  })
  figure_paths
}

#' @title Results Sentences and Figures From One Call
#'
#' @description
#' Fits the logistic model, turns it into chances with the package
#' marginaleffects, and returns sentences for the Results section and figures for
#' publication. The sentences use percentages and papers per 100 abstracts, so
#' that a clinical reader needs no statistics to follow them.
#'
#' @param abstract_table Data frame with one row per abstract, the logical column
#'   \code{final_published} and the columns named in \code{predictors}.
#' @param predictors Character vector. The predictors of the logistic model. It
#'   must hold \code{"n_authors"}.
#' @param group_names Data frame with the columns \code{predictor}, \code{group}
#'   and \code{group_name}: how each group is called in the text.
#' @param author_values Numeric vector. The author counts to report. Defaults to
#'   \code{1:10}.
#' @param alpha Numeric scalar. Differences with a p value below it are called
#'   clear. Defaults to \code{0.05}.
#' @param figure_folder Character scalar, or \code{NULL} to save no files. Each
#'   figure is saved there as PNG, PDF and TIFF. Defaults to \code{NULL}.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A list: \code{paragraph} (one string, ready for the Results section),
#'   \code{sentences}, \code{chances}, \code{author_curve} (tables),
#'   \code{figures} (two ggplot objects) and \code{figure_files} (the paths).
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @importFrom dplyr arrange bind_rows desc n_distinct
#' @importFrom ggplot2 ggsave
#' @importFrom purrr walk
#' @importFrom tibble tibble
#'
#' @examples
#' # 360 made-up abstracts. Trials and larger teams publish more.
#' abstracts <- data.frame(
#'   is_rct = rep(c(TRUE, FALSE, FALSE), 120),
#'   n_authors = rep(1:9, each = 40),
#'   order = rep(1:40, 9))
#' abstracts$final_published <- abstracts$order <=
#'   rep(c(3, 6, 9, 11, 11, 11, 11, 11, 11), each = 40) +
#'   ifelse(abstracts$is_rct, 8, 0)
#' names_to_show <- data.frame(
#'   predictor = "is_rct", group = c("TRUE", "FALSE"),
#'   group_name = c("randomized trials", "all other study designs"))
#'
#' # 1. Text and figures, nothing saved.
#' report <- report_publication_chances(
#'   abstract_table = abstracts, predictors = c("is_rct", "n_authors"),
#'   group_names = names_to_show, author_values = 1:9, alpha = 0.05,
#'   figure_folder = NULL, verbose = FALSE)
#' names(report$figures)
#' #> [1] "chances_by_group"      "chances_by_team_size"
#' substr(report$paragraph, 1, 43)
#' #> [1] "We compared abstracts with each other while"
#'
#' # 2. The same, with the figures saved for a journal.
#' saved <- report_publication_chances(
#'   abstract_table = abstracts, predictors = c("is_rct", "n_authors"),
#'   group_names = names_to_show, author_values = 1:9, alpha = 0.05,
#'   figure_folder = tempdir(), verbose = FALSE)
#' basename(saved$figure_files)
#' #> [1] "chances_by_group.png"      "chances_by_group.pdf"
#' #> [3] "chances_by_group.tiff"     "chances_by_team_size.png"
#' #> [5] "chances_by_team_size.pdf"  "chances_by_team_size.tiff"
#'
#' # 3. A stricter limit for a clear difference, and fewer counts.
#' stricter <- report_publication_chances(
#'   abstract_table = abstracts, predictors = c("is_rct", "n_authors"),
#'   group_names = names_to_show, author_values = c(1, 4, 8), alpha = 1e-9,
#'   figure_folder = NULL, verbose = FALSE)
#' stricter$sentences$clear_difference
#' #> [1] FALSE FALSE
#' @export
report_publication_chances <- function(abstract_table, predictors, group_names,
                                       author_values = 1:10, alpha = 0.05,
                                       figure_folder = NULL, verbose = TRUE) {
  assertthat::assert_that(is.null(figure_folder) ||
                            assertthat::is.string(figure_folder))
  chances <- estimate_publication_chances(abstract_table, predictors, verbose)
  author_curve <- estimate_author_curve(abstract_table, predictors,
                                        author_values, knots = 4, verbose)
  sentences <- dplyr::bind_rows(
    write_chance_sentences(chances, group_names, alpha, verbose),
    tibble::tibble(
      predictor = "n_authors",
      clear_difference = author_curve$p_any_effect[1] < alpha,
      sentence = write_author_sentence(author_curve, alpha, verbose)))
  # The clear findings first, otherwise in the order of the predictors.
  sentences <- dplyr::arrange(sentences, dplyr::desc(clear_difference))
  paragraph <- paste(
    c(sprintf(paste("We compared abstracts with each other while holding their",
                    "other characteristics equal (%s abstracts)."),
              format(chances$n_abstracts[1], big.mark = ",")),
      sentences$sentence), collapse = " ")
  figures <- list(
    chances_by_group = draw_chance_figure(chances, group_names, alpha, verbose),
    chances_by_team_size = draw_author_figure(author_curve, verbose))
  figure_files <- character(0)
  if (!is.null(figure_folder)) {
    figure_files <- c(
      save_journal_figure(figures$chances_by_group, figure_folder,
                          "chances_by_group",
                          1.9 + 0.75 * dplyr::n_distinct(chances$predictor),
                          verbose),
      save_journal_figure(figures$chances_by_team_size, figure_folder,
                          "chances_by_team_size", 4.4, verbose))
  }
  list(paragraph = paragraph, sentences = sentences, chances = chances,
       author_curve = author_curve, figures = figures,
       figure_files = figure_files)
}
