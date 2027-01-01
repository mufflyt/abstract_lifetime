# The study is about oral presentations. 149 videos that the journal lists as
# orals were left out on 2027-01-01, by ruling of the PI (F27).

suppressPackageStartupMessages({library(dplyr); library(readr)})
source(here::here("R", "utils_videos.R"))
source(here::here("R", "utils_flow_counts.R"))
source(here::here("R", "utils_flow_chart.R"))

read_study_table <- function(...) {
  read_csv(here::here(...), show_col_types = FALSE)
}
ruled_videos <- read_study_table("data", "saved_inputs",
                                 "video_presentations.csv")

test_that("the list holds what two reviewers marked, and nothing else", {
  # When a new note says "video", this fails: the PI has to rule on it first.
  marked <- find_marked_videos(
    read_study_table("output", "manual_review_decisions.csv"), 2)
  parsed <- read_study_table("data", "processed", "abstracts_parsed.csv")
  listed_as_oral <- parsed$abstract_id[parsed$session_type == "Oral"]
  expect_setequal(ruled_videos$abstract_id,
                  intersect(marked$abstract_id, listed_as_oral))
  expect_equal(nrow(ruled_videos), 149L)
  expect_false(anyDuplicated(ruled_videos$abstract_id) > 0)
})

test_that("no abstract that only one reviewer calls a video was overlooked", {
  one_or_more <- find_marked_videos(
    read_study_table("output", "manual_review_decisions.csv"), 1)
  cohort <- read_study_table("data", "processed", "abstracts_cleaned.csv")
  expect_length(intersect(one_or_more$abstract_id, cohort$abstract_id), 0)
})

test_that("no video is left in any table with a row per abstract", {
  for (table_path in c("data/processed/abstracts_cleaned.csv",
                       "output/abstracts_with_matches.csv",
                       "output/final_analytical_dataset.csv",
                       "output/manual_review_queue.csv",
                       "output/publication_sources.csv",
                       "output/shared_publication_matches.csv")) {
    study_table <- read_study_table(table_path)
    expect_length(intersect(study_table$abstract_id, ruled_videos$abstract_id),
                  0)
  }
})

test_that("finding videos ignores case, the algorithm and repeated entries", {
  review_log <- data.frame(
    abstract_id = c("A1", "A1", "A2", "A2", "A3", "A3", "A4", "A4"),
    reviewer = c("R01", "R02", "R01", "R01", "R01", "AUTO", "R01", "R02"),
    reviewer_notes = c("VIDEO", "vdeo", "video", "video", "video", "video",
                       NA, "no paper"))
  expect_equal(find_marked_videos(review_log, 2)$abstract_id, "A1")
  expect_equal(find_marked_videos(review_log, 1)$abstract_id,
               c("A1", "A2", "A3"))
})

test_that("taking videos out keeps the rest and counts an untagged row as oral", {
  collected <- data.frame(abstract_id = paste0("A", 1:4),
                          session_type = c("Oral", "Video", NA, "Oral"))
  expect_equal(
    exclude_videos(collected, data.frame(abstract_id = "A4"),
                   verbose = FALSE)$abstract_id, c("A1", "A3"))
  expect_error(
    exclude_videos(collected, data.frame(abstract_id = "A9"), verbose = FALSE),
    "A9")
})

test_that("the flow chart shows the counts of the data", {
  cohort_counts <- derive_flow_counts(
    read_study_table("output", "final_analytical_dataset.csv"),
    nrow(read_study_table("data", "processed", "abstracts_parsed.csv")),
    nrow(read_study_table("data", "processed", "abstracts_cleaned.csv")),
    nrow(ruled_videos))
  saved_counts <- read_study_table("output", "flow_counts.csv")
  expect_equal(saved_counts$box, names(cohort_counts))
  expect_equal(saved_counts$n, unname(unlist(cohort_counts)))

  flow_chart <- draw_inclusion_flow(
    cohort_counts, c(table(ruled_videos$first_analysis)), c(2012, 2023),
    verbose = FALSE)
  box_text <- paste(flow_chart$data$headline, flow_chart$data$detail,
                    collapse = " ")
  for (box_count in unlist(cohort_counts)) {
    expect_match(box_text, scales::comma(box_count), fixed = TRUE)
  }
})

test_that("the chart refuses boxes that do not add up", {
  small_study <- list(
    parsed = 20L, video = 6L, listed_video = 2L, marked_video = 4L,
    cohort = 14L, pending = 4L, evaluated = 10L, published = 3L,
    not_published = 7L, pre_congress = 1L, no_pub_found = 6L)
  outcomes <- c(published = 1, `not published` = 2, `not settled` = 1)
  expect_s3_class(draw_inclusion_flow(small_study, outcomes, verbose = FALSE),
                  "ggplot")
  for (box in names(small_study)) {
    wrong <- small_study
    wrong[[box]] <- wrong[[box]] + 1L
    expect_error(draw_inclusion_flow(wrong, outcomes, verbose = FALSE),
                 "do not add up")
  }
})

test_that("the analysis with the videos is kept, and the comparison matches it", {
  comparison <- read_study_table("docs", "results_with_videos",
                                 "comparison.csv")
  rate <- comparison[comparison$measure == "publication_rate", ]
  expect_equal(rate$value_with_videos, 16.2)
  # Both sides are from before the 17 rulings of appendix A27, so that the
  # comparison shows the videos and nothing else.
  rate_that_day <- read_study_table("docs", "results_before_rulings",
                                    "aim1_publication_rate.csv")
  expect_equal(rate$value_without_videos,
               rate_that_day$value[rate_that_day$metric == "publication_rate"])
  chances_that_day <- read_study_table("docs", "results_before_rulings",
                                       "publication_chances.csv") |>
    filter(!is.na(difference_pct))
  expect_equal(
    comparison$value_without_videos[grepl("^difference", comparison$measure)],
    round(chances_that_day$difference_pct, 1))
})

test_that("no source is said to have found papers for more abstracts than exist", {
  # It did while the candidates of the videos were still counted: 1,000 of 957.
  performance <- read_study_table("output", "aim4_strategy_performance.csv")
  expect_true(all(performance$n_with_hits <= performance$n_searched))
})
