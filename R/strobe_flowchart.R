# strobe_flowchart.R - draw Figure 1, the flow of abstracts through the study
#
# How 1,154 presentations become the 933 that form the denominator of the
# publication rate. Every count comes from the pipeline's files, and the
# arithmetic is checked before drawing, so the chart cannot drift from the
# data the way the numbers in the text once did.
#
# Reads:  data/processed/abstracts_parsed.csv,
#         data/processed/abstracts_cleaned.csv,
#         data/saved_inputs/video_presentations.csv,
#         output/final_analytical_dataset.csv
# Writes: output/flow_counts.csv,
#         output/figures/figure1_strobe_flowchart.{png,pdf}
# Needs:  nothing else
# Run:    Rscript R/strobe_flowchart.R

suppressPackageStartupMessages({
  library(readr)
  library(here)
})

source(here("R", "utils_flow_counts.R"))
source(here("R", "utils_flow_chart.R"))

#' Read a table of the project without messages
#' @param ... Parts of its path, from the project folder.
#' @return A tibble.
#' @noRd
read_study_table <- function(...) read_csv(here(...), show_col_types = FALSE)

presentations <- read_study_table("data", "processed", "abstracts_parsed.csv")
marked_videos <- read_study_table("data", "saved_inputs",
                                  "video_presentations.csv")

flow_counts <- derive_flow_counts(
  analytic_tbl = read_study_table("output", "final_analytical_dataset.csv"),
  n_parsed = nrow(presentations),
  n_cohort = nrow(read_study_table("data", "processed",
                                   "abstracts_cleaned.csv")),
  n_marked_video = nrow(marked_videos))

write_csv(tibble::enframe(unlist(flow_counts), name = "box", value = "n"),
          here("output", "flow_counts.csv"))
message("wrote output/flow_counts.csv")

flow_chart <- draw_inclusion_flow(
  flow_counts = flow_counts,
  video_outcomes = c(table(marked_videos$first_analysis)),
  congress_years = range(presentations$congress_year),
  verbose = TRUE)

for (figure_file in c("figure1_strobe_flowchart.png",
                      "figure1_strobe_flowchart.pdf")) {
  ggplot2::ggsave(here("output", "figures", figure_file), flow_chart,
                  width = 9.2, height = 7.6, dpi = 300, bg = "white")
}
message("wrote output/figures/figure1_strobe_flowchart.{png,pdf}")
