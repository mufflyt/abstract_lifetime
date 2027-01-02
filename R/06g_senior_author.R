# 06g_senior_author.R - publication by the senior author's experience
#
# Adds the papers that the last author had before the congress to the logistic
# model of 06. This was added on 2027-01-02, after the results were known, and
# stands beside that model. The predictors are those of 06.
#
# Reads:  output/final_analytical_dataset.csv, output/model_variable_screen.csv,
#         data/saved_inputs/senior_author_papers.csv
# Writes: output/senior_author_chances.csv, output/senior_author_checks.csv,
#         output/senior_author_model.csv,
#         output/figures/senior_author_experience.{png,pdf,tiff}
# Needs:  the packages marginaleffects and lme4. Stops without them
# Run:    Rscript R/06g_senior_author.R

library(here)
library(readr)
library(dplyr)
library(purrr)
library(cli)

source(here("R", "utils_senior_author.R"))

cli_h2("The senior author's earlier papers")

absent_packages <- discard(c("marginaleffects", "lme4"),
                           \(one) requireNamespace(one, quietly = TRUE))
if (length(absent_packages) > 0) {
  stop("This step needs the package(s) ", paste(absent_packages, collapse = ", "),
       ". Install them with install.packages().", call. = FALSE)
}

senior_papers <- read_csv(
  here("data", "saved_inputs", "senior_author_papers.csv"),
  show_col_types = FALSE)
evaluated_abstracts <- read_csv(here("output", "final_analytical_dataset.csv"),
                                show_col_types = FALSE) |>
  filter(!is.na(final_published)) |>
  mutate(log_sample_size = log1p(coalesce(sample_size, 0))) |>
  left_join(senior_papers, by = "abstract_id", relationship = "one-to-one")
cli_alert_info("Input: {nrow(evaluated_abstracts)} evaluated abstracts, \\
  {sum(is.na(evaluated_abstracts$papers_before_congress))} whose senior \\
  author's earlier papers are unknown")

# The same terms as 06: a fixed core, and what its screen kept.
variable_screen <- read_csv(here("output", "model_variable_screen.csv"),
                            show_col_types = FALSE)
predictors <- unique(c(
  "is_rct", "log_sample_size", "is_academic", "is_us_based",
  variable_screen$variable[variable_screen$model == "logistic" &
                             variable_screen$kept]))

senior_effect <- estimate_senior_author_effect(evaluated_abstracts, predictors)
walk2(
  senior_effect[c("chances", "checks", "model")],
  c("senior_author_chances.csv", "senior_author_checks.csv",
    "senior_author_model.csv"),
  function(effect_table, file_name) {
    saved_path <- here("output", file_name)
    write_csv(mutate(effect_table, across(where(is.double), \(x) signif(x, 6))),
              saved_path)
    cli_alert_success("Saved {nrow(effect_table)} rows to {saved_path}")
    print(as.data.frame(effect_table), digits = 3)
  })

save_journal_figure(draw_senior_author_figure(senior_effect$chances),
                    here("output", "figures"), "senior_author_experience", 4.6)
expected_figures <- here("output", "figures", c(
  "senior_author_experience.png", "senior_author_experience.pdf",
  "senior_author_experience.tiff"))
stopifnot(all(file.exists(expected_figures)))

cli_h2("For the Results section")
write_senior_author_sentence(senior_effect$chances, senior_effect$checks)
