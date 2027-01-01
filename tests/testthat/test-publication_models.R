# The three models added in January 2027: chances instead of odds ratios, a model
# that allows for the congress year, and a curve for the number of authors.

library(testthat)
library(dplyr)

source(here::here("R", "utils_publication_models.R"))

# 480 made-up abstracts from six congresses. Trials are published more often,
# the years differ, and the chance rises up to four authors and then stays flat.
make_abstracts <- function() {
  set.seed(20270101)
  made_up <- tibble::tibble(
    congress_year = rep(2012:2017, each = 80),
    is_rct = rep(c(TRUE, FALSE, FALSE, FALSE), 120),
    gender_unified = rep(c("female", "male"), 240),
    n_authors = sample(1:10, 480, replace = TRUE))
  year_shift <- c(-0.9, -0.5, 0, 0.3, 0.6, 1)[made_up$congress_year - 2011]
  log_odds <- -2.6 + 1.2 * made_up$is_rct + year_shift +
    0.5 * pmin(made_up$n_authors, 4)
  made_up$final_published <- stats::runif(480) < stats::plogis(log_odds)
  made_up
}
model_terms <- c("is_rct", "gender_unified", "n_authors")

test_that("chances lie between 0 and 100 and match the model's own averages", {
  skip_if_not_installed("marginaleffects")
  abstracts <- make_abstracts()
  chances <- estimate_publication_chances(abstracts, model_terms,
                                          verbose = FALSE)
  expect_true(all(chances$chance_pct > 0 & chances$chance_pct < 100))
  expect_true(all(chances$conf_low_pct <= chances$chance_pct))
  expect_true(all(chances$conf_high_pct >= chances$chance_pct))

  # By hand: give every abstract each value and average the predictions.
  fitted_model <- stats::glm(final_published ~ is_rct + gender_unified + n_authors,
                             data = abstracts, family = stats::binomial())
  by_hand <- 100 * mean(stats::predict(
    fitted_model, mutate(abstracts, is_rct = TRUE), type = "response"))
  trial_row <- filter(chances, predictor == "is_rct", group == "TRUE")
  expect_equal(trial_row$chance_pct, by_hand, tolerance = 1e-4)
})

test_that("the difference is the gap between two chances", {
  skip_if_not_installed("marginaleffects")
  chances <- estimate_publication_chances(make_abstracts(), model_terms,
                                          verbose = FALSE)
  trial <- filter(chances, predictor == "is_rct")
  expect_equal(trial$difference_pct[trial$group == "TRUE"],
               diff(trial$chance_pct), tolerance = 1e-3)
  expect_true(is.na(trial$difference_pct[trial$group == "FALSE"]))
  # A count has no two groups to compare, so it is left out.
  expect_false("n_authors" %in% chances$predictor)
})

test_that("the congress-year model keeps every term and finds the years", {
  skip_if_not_installed("lme4")
  year_model <- fit_congress_year_model(make_abstracts(), model_terms,
                                        verbose = FALSE)
  expect_setequal(year_model$term,
                  c("is_rctTRUE", "gender_unifiedmale", "n_authors"))
  expect_gt(year_model$odds_ratio[year_model$term == "is_rctTRUE"], 1)
  expect_true(all(year_model$congress_year_sd > 0))
  expect_lt(year_model$congress_year_p_value[1], 0.01)
  expect_true(all(year_model$n_congresses == 6))
})

test_that("the author curve rises and then levels off", {
  skip_if_not_installed("rms")
  author_curve <- estimate_author_curve(make_abstracts(), model_terms,
                                        author_values = c(1, 2, 4, 8),
                                        verbose = FALSE)
  expect_equal(author_curve$n_authors, c(1, 2, 4, 8))
  expect_gt(author_curve$chance_pct[3], author_curve$chance_pct[1])
  early_rise <- author_curve$chance_pct[3] - author_curve$chance_pct[1]
  late_change <- abs(author_curve$chance_pct[4] - author_curve$chance_pct[3])
  expect_lt(late_change, early_rise)
  expect_true(all(author_curve$conf_low_pct > 0 &
                    author_curve$conf_high_pct < 100))
})

test_that("rows without an outcome or a predictor are left out, and reported", {
  skip_if_not_installed("marginaleffects")
  abstracts <- make_abstracts()
  abstracts$final_published[1:5] <- NA
  abstracts$n_authors[6:8] <- NA
  expect_message(
    estimate_publication_chances(abstracts, model_terms, verbose = TRUE),
    "472 of 480")
})

test_that("bad input stops with a clear message", {
  expect_error(estimate_publication_chances("not a table", model_terms),
               "data frame")
  expect_error(fit_congress_year_model(select(make_abstracts(), -congress_year),
                                       model_terms), "congress_year")
  expect_error(estimate_author_curve(make_abstracts(), "is_rct"), "n_authors")
  expect_error(estimate_publication_chances(make_abstracts(), "no_such_column"),
               "no_such_column")
})

test_that("the saved tables describe the committed cohort", {
  chances_path <- here::here("output", "publication_chances.csv")
  year_path <- here::here("output", "congress_year_model.csv")
  curve_path <- here::here("output", "author_count_curve.csv")
  expect_true(all(file.exists(chances_path, year_path, curve_path)))
  chances <- readr::read_csv(chances_path, show_col_types = FALSE)
  year_model <- readr::read_csv(year_path, show_col_types = FALSE)
  author_curve <- readr::read_csv(curve_path, show_col_types = FALSE)
  logistic_n <- readr::read_csv(here::here("output", "aim3_logistic_regression.csv"),
                                show_col_types = FALSE)$n_obs[1]
  expect_true(all(chances$n_abstracts == logistic_n))
  expect_true(all(year_model$n_abstracts == logistic_n))
  expect_true(all(author_curve$n_abstracts == logistic_n))

  # The trial design holds up when the congress year is allowed for.
  trial <- filter(year_model, term == "is_rctTRUE")
  expect_gt(trial$conf_low, 1)
})
