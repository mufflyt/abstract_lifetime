# 06e_publication_models.R - chances, the congress year and a curve for team size
#
# Also writes the sentences and the two figures for the Results section.
#
# Three more views of the logistic model of 06, each for a weakness of it:
#   1. Odds ratios are hard to read, so the chance of publication is given in
#      percent for each group.
#   2. The rate differs between congresses, which 06 does not allow for.
#   3. The model of 06 draws a straight line for the number of authors, but the
#      rate rises from the smallest teams and then levels off.
# The predictors are those that 06 recorded in model_variable_screen.csv.
#
# Reads:  output/final_analytical_dataset.csv, output/model_variable_screen.csv
# Writes: output/publication_chances.csv, output/congress_year_model.csv,
#         output/author_count_curve.csv, output/results_sentences.csv,
#         output/figures/chances_by_group.{png,pdf,tiff},
#         output/figures/chances_by_team_size.{png,pdf,tiff}
# Needs:  the packages marginaleffects, lme4 and rms. Stops without them
# Run:    Rscript R/06e_publication_models.R

library(here)
library(readr)
library(dplyr)
library(cli)

source(here("R", "utils_chance_report.R"))
source(here("R", "utils_chance_labels.R"))

cli_h2("Chances, congress year and team size")

needed_packages <- c("marginaleffects", "lme4", "rms")
absent_packages <- needed_packages[
  !vapply(needed_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(absent_packages) > 0) {
  stop("This step needs the package(s) ", paste(absent_packages, collapse = ", "),
       ". Install them with install.packages().", call. = FALSE)
}

evaluated_abstracts <- read_csv(here("output", "final_analytical_dataset.csv"),
                                show_col_types = FALSE) |>
  filter(!is.na(final_published)) |>
  mutate(log_sample_size = log1p(coalesce(sample_size, 0)))
cli_alert_info("Input: {nrow(evaluated_abstracts)} evaluated abstracts")

# The same terms as 06: a fixed core, and what its screen kept.
variable_screen <- read_csv(here("output", "model_variable_screen.csv"),
                            show_col_types = FALSE)
kept_terms <- variable_screen$variable[variable_screen$model == "logistic" &
                                         variable_screen$kept]
predictors <- unique(c("is_rct", "log_sample_size", "is_academic",
                       "is_us_based", kept_terms))
cli_alert_info("Predictors: {paste(predictors, collapse = ', ')}")

#' Round the numbers, save the table and say where it is
#' @param model_table The table to save.
#' @param file_name Name of the file in output/.
#' @return The path, invisibly.
#' @noRd
save_model_table <- function(model_table, file_name) {
  saved_path <- here("output", file_name)
  write_csv(mutate(model_table, across(where(is.double), \(x) signif(x, 6))),
            saved_path)
  cli_alert_success("Saved {nrow(model_table)} rows to {saved_path}")
  print(as.data.frame(model_table), digits = 3)
  invisible(saved_path)
}

chance_report <- report_publication_chances(
  evaluated_abstracts, predictors, group_names = aagl_group_names(),
  author_values = 1:10, figure_folder = here("output", "figures"))
expected_figures <- here("output", "figures", c(
  "chances_by_group.png", "chances_by_group.pdf", "chances_by_group.tiff",
  "chances_by_team_size.png", "chances_by_team_size.pdf",
  "chances_by_team_size.tiff"))
stopifnot(all(file.exists(expected_figures)))
save_model_table(chance_report$chances, "publication_chances.csv")
save_model_table(chance_report$author_curve, "author_count_curve.csv")
save_model_table(chance_report$sentences, "results_sentences.csv")
fit_congress_year_model(evaluated_abstracts, predictors) |>
  save_model_table("congress_year_model.csv")

cli_h2("For the Results section")
cat(strwrap(chance_report$paragraph, 78), sep = "\n")
