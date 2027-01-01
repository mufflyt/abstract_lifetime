#!/usr/bin/env Rscript
# compare_with_videos.R - what did leaving out the 149 videos change?
#
# The first analysis counted 149 videos as oral presentations. They were left
# out on 2027-01-01, after its results were known. Its main tables are kept in
# docs/results_with_videos/, and this puts them next to the tables of the same
# day without the videos. Those are kept in docs/results_before_rulings/,
# because 17 rulings entered later that day changed the results again.
#
# Reads:  docs/results_with_videos/aim1_publication_rate.csv,
#         docs/results_with_videos/aim2_time_to_pub.csv,
#         docs/results_with_videos/publication_chances.csv,
#         docs/results_before_rulings/aim1_publication_rate.csv,
#         docs/results_before_rulings/aim2_time_to_pub.csv,
#         docs/results_before_rulings/publication_chances.csv
# Writes: docs/results_with_videos/comparison.csv
# Needs:  nothing else
# Run:    Rscript scripts/compare_with_videos.R

suppressPackageStartupMessages({
  library(here); library(dplyr); library(readr); library(cli)
})

#' The main results of one analysis in one table
#' @param results_folder Path of the folder that holds its tables.
#' @return Tibble with `measure`, `value` and `p_value`.
#' @noRd
read_main_results <- function(results_folder) {
  read_result <- function(file_name) {
    read_csv(file.path(results_folder, file_name), show_col_types = FALSE)
  }
  single_values <- bind_rows(read_result("aim1_publication_rate.csv"),
                             read_result("aim2_time_to_pub.csv")) |>
    distinct(metric, .keep_all = TRUE) |>
    filter(metric %in% c("total_abstracts", "pending_review", "n_evaluated",
                         "published", "publication_rate", "ci_lower",
                         "ci_upper", "median_months")) |>
    transmute(measure = metric, value, p_value = NA_real_)
  differences <- read_result("publication_chances.csv") |>
    filter(!is.na(difference_pct)) |>
    transmute(measure = paste("difference in percentage points:", predictor),
              value = round(difference_pct, 1), p_value = signif(p_value, 2))
  bind_rows(single_values, differences)
}

comparison <- full_join(
  read_main_results(here("docs", "results_with_videos")),
  read_main_results(here("docs", "results_before_rulings")),
  by = "measure", suffix = c("_with_videos", "_without_videos")) |>
  mutate(below_0.05 = case_when(
    is.na(p_value_with_videos) ~ NA_character_,
    p_value_with_videos < 0.05 & p_value_without_videos < 0.05 ~ "both",
    p_value_without_videos < 0.05 ~ "only without videos",
    p_value_with_videos < 0.05 ~ "only with videos",
    TRUE ~ "neither")) |>
  relocate(value_without_videos, .after = value_with_videos)

comparison_path <- here("docs", "results_with_videos", "comparison.csv")
write_csv(comparison, comparison_path)
print(comparison, n = Inf, width = Inf)
cli_alert_success("Wrote {comparison_path}")
