# utils_videos.R - take videos out of the cohort
#
# The study is about oral presentations. The journal lists 48 videos as such.
# Reviewers found 149 more, all of which the journal lists as oral
# presentations, and wrote "video" in their notes. They were excluded on
# 2027-01-01, after the first analysis. See docs/COHORT_ASSEMBLY.md section 5.

#' Abstracts that reviewers marked as videos
#'
#' Looks for the word "video" in the notes of the reviewers, in any case, and
#' for the one misspelling that occurs, "vdeo". The entries of the algorithm
#' (`AUTO`) don't count.
#'
#' @param decisions Data frame of review decisions, one row per abstract and
#'   reviewer, with `abstract_id`, `reviewer` and `reviewer_notes`.
#' @param min_reviewers Integer scalar. How many reviewers have to have marked
#'   the abstract. Defaults to 2.
#' @return A tibble with one row per abstract, in the order of `abstract_id`:
#'   `abstract_id`, `reviewers` and `notes`, the last two with "; " between the
#'   reviewers.
#'
#' @examples
#' review_log <- data.frame(
#'   abstract_id = c("A1", "A1", "A2", "A3", "A3"),
#'   reviewer = c("R01", "R02", "R01", "R01", "AUTO"),
#'   reviewer_notes = c("video", "Video-match", "vdeo", "no paper", "video"))
#'
#' # 1. Marked by two reviewers.
#' find_marked_videos(decisions = review_log, min_reviewers = 2)$abstract_id
#' #> [1] "A1"
#'
#' # 2. Marked by at least one.
#' find_marked_videos(decisions = review_log, min_reviewers = 1)$abstract_id
#' #> [1] "A1" "A2"
#'
#' # 3. What they wrote.
#' find_marked_videos(decisions = review_log, min_reviewers = 2)$notes
#' #> [1] "video; Video-match"
#' @importFrom assertthat assert_that has_name
#' @importFrom dplyr arrange distinct filter n_distinct select summarise
#' @importFrom stringr str_detect str_to_lower
#' @importFrom tibble as_tibble
find_marked_videos <- function(decisions, min_reviewers = 2) {
  assertthat::assert_that(
    is.data.frame(decisions),
    assertthat::has_name(decisions,
                         c("abstract_id", "reviewer", "reviewer_notes")),
    is.numeric(min_reviewers), length(min_reviewers) == 1)
  decisions |>
    dplyr::filter(
      reviewer != "AUTO",
      stringr::str_detect(stringr::str_to_lower(reviewer_notes), "vi?deo")) |>
    dplyr::arrange(abstract_id, reviewer) |>
    dplyr::distinct(abstract_id, reviewer, .keep_all = TRUE) |>
    dplyr::summarise(
      n_reviewers = dplyr::n_distinct(reviewer),
      reviewers = paste(reviewer, collapse = "; "),
      notes = paste(reviewer_notes, collapse = "; "),
      .by = abstract_id) |>
    dplyr::filter(n_reviewers >= min_reviewers) |>
    dplyr::select(abstract_id, reviewers, notes) |>
    tibble::as_tibble()
}

#' Take the videos out of the presentations
#'
#' Removes what the journal lists as a video and what is on the list of ruled
#' videos. Stops when a ruled video is not among the presentations, because the
#' list then belongs to other data.
#'
#' @param presentations Data frame with one row per presentation, with
#'   `abstract_id` and `session_type`. A missing `session_type` counts as
#'   "Oral".
#' @param ruled_videos Data frame with the column `abstract_id`. The pipeline
#'   passes `data/saved_inputs/video_presentations.csv`.
#' @param verbose Logical scalar. Say how many were removed. Defaults to `TRUE`.
#' @return `presentations` without the videos.
#'
#' @examples
#' collected <- data.frame(
#'   abstract_id = c("A1", "A2", "A3", "A4"),
#'   session_type = c("Oral", "Video", NA, "Oral"))
#'
#' # 1. A2 is listed as a video, and A4 was ruled one.
#' exclude_videos(presentations = collected,
#'                ruled_videos = data.frame(abstract_id = "A4"),
#'                verbose = FALSE)$abstract_id
#' #> [1] "A1" "A3"
#'
#' # 2. Without a ruling, only the listed video goes.
#' exclude_videos(presentations = collected,
#'                ruled_videos = data.frame(abstract_id = character(0)),
#'                verbose = FALSE)$abstract_id
#' #> [1] "A1" "A3" "A4"
#'
#' # 3. A ruling on something that is not there stops the run.
#' tryCatch(
#'   exclude_videos(presentations = collected,
#'                  ruled_videos = data.frame(abstract_id = "A9"),
#'                  verbose = FALSE),
#'   error = function(condition) conditionMessage(condition))
#' #> [1] "Ruled videos that are not among the presentations: A9"
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom cli cli_alert_info
#' @importFrom dplyr filter mutate
#' @importFrom tidyr replace_na
exclude_videos <- function(presentations, ruled_videos, verbose = TRUE) {
  assertthat::assert_that(
    is.data.frame(presentations),
    assertthat::has_name(presentations, c("abstract_id", "session_type")),
    is.data.frame(ruled_videos),
    assertthat::has_name(ruled_videos, "abstract_id"),
    assertthat::is.flag(verbose))
  unknown_videos <- setdiff(ruled_videos$abstract_id, presentations$abstract_id)
  if (length(unknown_videos) > 0) {
    stop("Ruled videos that are not among the presentations: ",
         paste(unknown_videos, collapse = ", "), call. = FALSE)
  }
  without_listed <- presentations |>
    dplyr::mutate(session_type = tidyr::replace_na(session_type, "Oral")) |>
    dplyr::filter(session_type != "Video")
  without_videos <- without_listed |>
    dplyr::filter(!abstract_id %in% ruled_videos$abstract_id)
  if (verbose) {
    cli::cli_alert_info("{nrow(presentations)} presentations collected")
    cli::cli_alert_info(
      "{nrow(presentations) - nrow(without_listed)} listed as videos by the journal")
    cli::cli_alert_info(
      "{nrow(without_listed) - nrow(without_videos)} more marked as videos by reviewers")
    cli::cli_alert_info("{nrow(without_videos)} oral presentations remain")
  }
  without_videos
}
