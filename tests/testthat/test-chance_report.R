# The sentences and figures for the Results section. A reader copies them into a
# manuscript, so every number in them has to be the number in the table.

library(testthat)
library(dplyr)

source(here::here("R", "utils_chance_report.R"))

chance_table <- function() {
  tibble::tibble(
    predictor = rep(c("is_rct", "gender_unified"), each = 2),
    group = c("FALSE", "TRUE", "female", "male"),
    chance_pct = c(14.8, 30.4, 18.2, 13.9),
    conf_low_pct = c(12.5, 21.1, 14.6, 11.2),
    conf_high_pct = c(17.1, 39.7, 21.8, 16.6),
    difference_pct = c(NA, 15.6, NA, -4.3),
    difference_low_pct = c(NA, 6.1, NA, -8.9),
    difference_high_pct = c(NA, 25.2, NA, 0.3),
    p_value = c(NA, 0.0014, NA, 0.067),
    n_abstracts = 1018L)
}
group_names <- function() {
  tibble::tribble(
    ~predictor,       ~group,   ~group_name,
    "is_rct",         "TRUE",   "randomized trials",
    "is_rct",         "FALSE",  "all other study designs",
    "gender_unified", "male",   "abstracts with a male first author",
    "gender_unified", "female", "abstracts with a female first author")
}
curve_table <- function() {
  tibble::tibble(n_authors = 1:6, chance_pct = c(6, 11, 16, 18, 18.2, 18),
                 conf_low_pct = chance_pct - 3, conf_high_pct = chance_pct + 4,
                 abstracts_with_count = c(61, 130, 185, 190, 155, 120),
                 p_any_effect = 0.017, p_curved = 0.008, n_abstracts = 1018L)
}

test_that("a clear difference is stated in percent, in the right direction", {
  sentences <- write_chance_sentences(chance_table(), group_names(),
                                      verbose = FALSE)
  trial <- sentences$sentence[sentences$predictor == "is_rct"]
  expect_match(trial, "^Randomized trials were published more often")
  expect_match(trial, "30.4% became a full paper, compared with 14.8% of all other",
               fixed = TRUE)
  expect_match(trial, "15.6 percentage points (95% CI 6.1 to 25.2, p = 0.001)",
               fixed = TRUE)
  expect_match(trial, "about 16 more papers for every 100", fixed = TRUE)
})

test_that("an unclear difference is not written up as an effect", {
  sentences <- write_chance_sentences(chance_table(), group_names(),
                                      verbose = FALSE)
  gender <- sentences$sentence[sentences$predictor == "gender_unified"]
  expect_match(gender, "^We found no clear difference")
  expect_match(gender, "(95% CI -8.9 to 0.3, p = 0.067)", fixed = TRUE)
  expect_no_match(gender, "more often|less often|papers for every")
})

test_that("no sentence uses a term that a clinician has to look up", {
  sentences <- write_chance_sentences(chance_table(), group_names(),
                                      verbose = FALSE)
  curve_sentence <- write_author_sentence(curve_table(), verbose = FALSE)
  expect_no_match(c(sentences$sentence, curve_sentence),
                  "odds|hazard|marginal|log-|covariate|spline|regression|TRUE|FALSE|_")
})

test_that("the author sentence says where the rise stops", {
  curve_sentence <- write_author_sentence(curve_table(), verbose = FALSE)
  expect_match(curve_sentence, "6.0% with one author", fixed = TRUE)
  expect_match(curve_sentence, "18.0% with four", fixed = TRUE)
  expect_match(curve_sentence, "p = 0.017", fixed = TRUE)
  flat_curve <- mutate(curve_table(), p_any_effect = 0.4)
  expect_match(write_author_sentence(flat_curve, verbose = FALSE),
               "^We found no clear link")
})

test_that("small p values are not printed as zero", {
  tiny <- mutate(chance_table(), p_value = p_value / 1e4)
  sentences <- write_chance_sentences(tiny, group_names(), verbose = FALSE)
  expect_true(all(grepl("p < 0.001", sentences$sentence, fixed = TRUE)))
})

test_that("a group without a name stops, because its code would be printed", {
  expect_error(
    write_chance_sentences(chance_table(), group_names()[-1, ], verbose = FALSE),
    "is_rct")
})

test_that("the figures show the numbers of the table", {
  chance_figure <- draw_chance_figure(chance_table(), group_names(),
                                      verbose = FALSE)
  expect_s3_class(chance_figure, "ggplot")
  expect_setequal(chance_figure$data$chance_pct, chance_table()$chance_pct)
  author_figure <- draw_author_figure(curve_table(), verbose = FALSE)
  expect_s3_class(author_figure, "ggplot")
  expect_equal(author_figure$data$chance_pct, curve_table()$chance_pct)
})

test_that("one call gives sentences and figures, and saves them for a journal", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("rms")
  set.seed(5)
  abstracts <- tibble::tibble(
    is_rct = rep(c(TRUE, FALSE, FALSE), 120),
    n_authors = sample(1:9, 360, replace = TRUE),
    final_published = stats::runif(360) <
      stats::plogis(-2 + is_rct + 0.3 * pmin(n_authors, 4)))
  figure_folder <- file.path(tempdir(), "chance_figures")
  chance_report <- report_publication_chances(
    abstracts, predictors = c("is_rct", "n_authors"),
    group_names = group_names()[1:2, ], author_values = 1:8,
    figure_folder = figure_folder, verbose = FALSE)
  expect_named(chance_report, c("paragraph", "sentences", "chances",
                                "author_curve", "figures", "figure_files"))
  expect_match(chance_report$paragraph, "360 abstracts")
  expect_true(all(file.exists(chance_report$figure_files)))
  expect_setequal(unique(tools::file_ext(chance_report$figure_files)),
                  c("png", "pdf", "tiff"))
  unlink(figure_folder, recursive = TRUE)
})

test_that("the saved Results text matches the saved tables", {
  text_path <- here::here("output", "results_sentences.csv")
  expect_true(file.exists(text_path))
  saved_sentences <- readr::read_csv(text_path, show_col_types = FALSE)
  saved_chances <- readr::read_csv(here::here("output", "publication_chances.csv"),
                                   show_col_types = FALSE)
  source(here::here("R", "utils_chance_labels.R"), local = TRUE)
  written_again <- write_chance_sentences(saved_chances, aagl_group_names(),
                                          verbose = FALSE)
  matching <- inner_join(saved_sentences, written_again, by = "predictor")
  expect_gt(nrow(matching), 3)
  expect_identical(matching$sentence.x, matching$sentence.y)
})
