# utils_flow_chart.R - draw the inclusion and exclusion flow chart

#' Where each box of the flow chart stands and what it says
#' @param flow_counts Named list from `derive_flow_counts()`.
#' @param video_outcomes Named integer vector: how many of the marked videos had
#'   counted as `published`, `not published` and `not settled`.
#' @param congress_years Integer vector with the first and last congress.
#' @return Tibble, one row per box, with its corners, heading, number and text.
#' @noRd
flow_chart_boxes <- function(flow_counts, video_outcomes, congress_years) {
  count <- function(name) scales::comma(flow_counts[[name]])
  share <- function(name) {
    scales::percent(flow_counts[[name]] / flow_counts$evaluated, accuracy = 0.1)
  }
  tibble::tribble(
    ~box, ~xmin, ~xmax, ~ymin, ~ymax, ~kind, ~headline, ~detail,
    "collected", 0, 50, 86, 100, "study",
    paste(count("parsed"), "presentations collected"),
    sprintf("from the first pages of each AAGL congress\nprogram, %d to %d",
            min(congress_years), max(congress_years)),
    "videos", 57, 112, 66, 88, "left out",
    paste(count("video"), "left out: videos"),
    sprintf(paste0("%s the journal lists as videos\n%s the journal lists as ",
                   "oral presentations,\nbut two reviewers marked as videos\n",
                   "(%d had become a paper, %d had not,\n",
                   "%d were undecided)"),
            count("listed_video"), count("marked_video"),
            video_outcomes[["published"]], video_outcomes[["not published"]],
            video_outcomes[["not settled"]]),
    "cohort", 0, 50, 58, 68, "study",
    paste(count("cohort"), "oral presentations"), "",
    "undecided", 57, 112, 46, 60, "left out",
    paste(count("pending"), "left out: no answer yet"),
    "the computer found a possible paper,\nand no person has checked it",
    "evaluated", 0, 50, 34, 48, "main",
    paste(count("evaluated"), "oral presentations"),
    "with a known answer: did it\nbecome a full paper?",
    "published", 0, 46, 7, 22, "published",
    paste0(count("published"), " became a paper (", share("published"), ")"),
    "in a journal, on or after the date\nof the congress",
    "not_published", 52, 112, 7, 22, "study",
    paste0(count("not_published"), " did not (", share("not_published"), ")"),
    sprintf(paste0("%s no paper found\n%s the paper was older than the ",
                   "congress,\nso it did not come from the presentation"),
            count("no_pub_found"), count("pre_congress")))
}

#' Draw the Flow of Presentations Through the Study
#'
#' Shows how the collected presentations become the ones that the publication
#' rate is calculated from. Boxes on the right leave the study. Every number
#' comes from `flow_counts`, and the function stops when the boxes do not add up.
#'
#' @param flow_counts Named list from `derive_flow_counts()`.
#' @param video_outcomes Named integer vector with `published`, `not published`
#'   and `not settled`: what the videos that reviewers marked had counted as
#'   before they were left out. Has to add up to `flow_counts$marked_video`.
#' @param congress_years Integer vector. The first and last year are shown.
#'   Defaults to 2012 to 2023.
#' @param verbose Logical scalar. Print the boxes to the console. Defaults to
#'   `TRUE`.
#' @return A ggplot object.
#'
#' @examples
#' small_study <- list(
#'   parsed = 20L, video = 6L, listed_video = 2L, marked_video = 4L,
#'   cohort = 14L, pending = 4L, evaluated = 10L, published = 3L,
#'   not_published = 7L, pre_congress = 1L, no_pub_found = 6L)
#'
#' # 1. The chart, and its title.
#' flow_chart <- draw_inclusion_flow(
#'   flow_counts = small_study,
#'   video_outcomes = c(published = 1, `not published` = 2, `not settled` = 1),
#'   congress_years = c(2012, 2023), verbose = FALSE)
#' flow_chart$labels$title
#' #> [1] "30 of every 100 AAGL oral presentations became a full paper"
#'
#' # 2. What a box says.
#' chart_boxes <- draw_inclusion_flow(
#'   flow_counts = small_study,
#'   video_outcomes = c(published = 1, `not published` = 2, `not settled` = 1),
#'   congress_years = c(2018, 2021), verbose = FALSE)$data
#' chart_boxes$headline[chart_boxes$box == "videos"]
#' #> [1] "6 left out: videos"
#'
#' # 3. Boxes that do not add up are refused.
#' tryCatch(
#'   draw_inclusion_flow(
#'     flow_counts = utils::modifyList(small_study, list(pending = 5L)),
#'     video_outcomes = c(published = 1, `not published` = 2,
#'                        `not settled` = 1),
#'     congress_years = c(2012, 2023), verbose = FALSE),
#'   error = function(condition) conditionMessage(condition))
#' #> [1] "The boxes do not add up: cohort - pending is not evaluated"
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom cli cli_alert_info
#' @importFrom ggplot2 aes annotate arrow coord_cartesian element_text
#'   geom_rect geom_segment geom_text ggplot labs margin
#'   scale_fill_manual theme theme_void unit
#' @importFrom purrr pwalk
#' @importFrom scales comma percent
#' @importFrom tibble tribble
draw_inclusion_flow <- function(flow_counts, video_outcomes,
                                congress_years = c(2012, 2023),
                                verbose = TRUE) {
  box_names <- c("parsed", "video", "listed_video", "marked_video", "cohort",
                 "pending", "evaluated", "published", "not_published",
                 "pre_congress", "no_pub_found")
  assertthat::assert_that(
    is.list(flow_counts), assertthat::has_name(flow_counts, box_names),
    assertthat::has_name(video_outcomes,
                         c("published", "not published", "not settled")),
    is.numeric(congress_years), assertthat::is.flag(verbose))
  adds_up <- with(flow_counts, c(
    "listed_video + marked_video is not video" =
      listed_video + marked_video == video,
    "parsed - video is not cohort" = parsed - video == cohort,
    "cohort - pending is not evaluated" = cohort - pending == evaluated,
    "published + not_published is not evaluated" =
      published + not_published == evaluated,
    "no_pub_found + pre_congress is not not_published" =
      no_pub_found + pre_congress == not_published,
    "video_outcomes do not add up to marked_video" =
      sum(video_outcomes) == marked_video))
  if (!all(adds_up)) {
    stop("The boxes do not add up: ",
         paste(names(adds_up)[!adds_up], collapse = ", "), call. = FALSE)
  }

  chart_boxes <- flow_chart_boxes(flow_counts, video_outcomes, congress_years)
  if (verbose) {
    purrr::pwalk(chart_boxes[c("box", "headline")], function(box, headline) {
      cli::cli_alert_info("{box}: {headline}")
    })
  }
  arrows <- tibble::tribble(
    ~x, ~y, ~xend, ~yend,
    25, 86, 25, 68,
    25, 77, 57, 77,
    25, 58, 25, 48,
    25, 53, 57, 53,
    23, 34, 23, 22,
    82, 28, 82, 22)
  box_colors <- c("study" = "#EAF1F5", "left out" = "#F4F1EC",
                  "main" = "#CFE0EA", "published" = "#1B6CA8")
  box_text <- ifelse(chart_boxes$kind == "published", "white", "#1B2A33")
  line_color <- "#4A5B66"
  centers <- (chart_boxes$xmin + chart_boxes$xmax) / 2
  has_detail <- chart_boxes$detail != ""

  ggplot2::ggplot(chart_boxes) +
    ggplot2::geom_segment(
      data = arrows,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
      colour = line_color, linewidth = 0.6,
      arrow = ggplot2::arrow(length = ggplot2::unit(2.4, "mm"),
                             type = "closed")) +
    ggplot2::annotate("segment", x = 23, xend = 82, y = 28, yend = 28,
                      colour = line_color, linewidth = 0.6) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                   fill = kind),
      colour = line_color, linewidth = 0.4) +
    ggplot2::geom_text(
      ggplot2::aes(label = headline),
      x = centers, y = ifelse(has_detail, chart_boxes$ymax - 3.2,
                              (chart_boxes$ymin + chart_boxes$ymax) / 2),
      colour = box_text, fontface = "bold", size = 4.6) +
    ggplot2::geom_text(
      ggplot2::aes(label = detail),
      x = centers, y = chart_boxes$ymax - 6, vjust = 1, lineheight = 1.05,
      colour = box_text, size = 3.7) +
    ggplot2::scale_fill_manual(values = box_colors, guide = "none") +
    ggplot2::coord_cartesian(xlim = c(0, 112), ylim = c(7, 100),
                             expand = FALSE, clip = "off") +
    ggplot2::labs(
      title = sprintf(
        "%.0f of every 100 AAGL oral presentations became a full paper",
        100 * flow_counts$published / flow_counts$evaluated),
      subtitle = paste("How the presentations were chosen.",
                       "Boxes on the right left the study.")) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 16),
      plot.subtitle = ggplot2::element_text(
        size = 11.5, colour = "#4A5B66", margin = ggplot2::margin(t = 4, b = 10)),
      plot.margin = ggplot2::margin(12, 14, 12, 14))
}
