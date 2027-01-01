# utils_publication_models.R - three more views of the logistic model.
#
# The logistic model of 06 gives odds ratios, leaves the congress year out and
# draws a straight line for the number of authors. These functions give chances
# in percent, allow for the congress year, and allow a curve.

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_publication_models <- function(verbose, template, ...) {
  if (verbose) message("[publication models] ", sprintf(template, ...))
  invisible(NULL)
}

#' Check the input, keep the complete rows and build the formula
#' @param abstract_table Data frame with one row per abstract.
#' @param predictors Names of the model's predictors.
#' @param needed Further columns that must be there and filled.
#' @param verbose TRUE to print the row counts.
#' @return A list with the complete rows and the right-hand side of the formula.
#' @noRd
prepare_model_rows <- function(abstract_table, predictors, needed, verbose) {
  assertthat::assert_that(is.data.frame(abstract_table))
  assertthat::assert_that(is.character(predictors), length(predictors) > 0)
  assertthat::assert_that(assertthat::is.flag(verbose))
  used_columns <- unique(c("final_published", predictors, needed))
  missing_columns <- setdiff(used_columns, names(abstract_table))
  if (length(missing_columns) > 0) {
    stop("The abstract table lacks: ", paste(missing_columns, collapse = ", "),
         call. = FALSE)
  }
  complete_rows <- tidyr::drop_na(abstract_table,
                                  dplyr::all_of(used_columns))
  say_publication_models(verbose, "input: %d of %d abstracts are complete",
                         nrow(complete_rows), nrow(abstract_table))
  list(rows = dplyr::mutate(complete_rows,
                            final_published = as.integer(final_published)),
       right_side = paste(predictors, collapse = " + "))
}

#' @title Estimate the Chance of Publication in Each Group
#'
#' @description
#' Fits the logistic model and turns it into chances. For each predictor with
#' groups, every abstract is given each value in turn while its other values stay
#' as they are, and the predicted chances are averaged.
#'
#' @param abstract_table Data frame with one row per abstract, the logical column
#'   \code{final_published} and the columns named in \code{predictors}. Rows with
#'   a missing value are left out.
#' @param predictors Character vector. The predictors of the logistic model.
#'   Logical and text columns get a chance per group. Numbers stay in the model
#'   and get no row.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble with one row per predictor and group: \code{predictor},
#'   \code{group}, \code{chance_pct}, \code{conf_low_pct}, \code{conf_high_pct},
#'   the difference from the first group with its 95\% interval and p value (NA
#'   for the first group), and \code{n_abstracts}. All in percent or percentage
#'   points.
#'
#' @importFrom assertthat assert_that is.flag
#' @importFrom dplyr all_of arrange bind_rows left_join mutate
#' @importFrom marginaleffects avg_comparisons avg_predictions
#' @importFrom purrr keep map
#' @importFrom stats as.formula binomial glm
#' @importFrom tibble tibble
#' @importFrom tidyr drop_na
#'
#' @examples
#' # Half of the trials and a quarter of the others are published.
#' abstracts <- data.frame(
#'   is_rct = rep(c(TRUE, FALSE), each = 40),
#'   gender_unified = rep(c("female", "male"), 40),
#'   n_authors = rep(1:8, 10),
#'   final_published = c(rep(c(TRUE, TRUE, FALSE, FALSE), 10),
#'                       rep(c(TRUE, FALSE, FALSE, FALSE), 10)))
#'
#' # 1. One predictor. The chances are the plain percentages.
#' trials <- estimate_publication_chances(
#'   abstract_table = abstracts, predictors = "is_rct", verbose = FALSE)
#' round(trials$chance_pct)
#' #> [1] 25 50
#' # The gap between the two groups, in percentage points.
#' round(trials$difference_pct)
#' #> [1] NA 25
#'
#' # 2. Several predictors. The number of authors gets no row.
#' several <- estimate_publication_chances(
#'   abstract_table = abstracts,
#'   predictors = c("is_rct", "gender_unified", "n_authors"), verbose = FALSE)
#' unique(several$predictor)
#' #> [1] "is_rct"         "gender_unified"
#'
#' # 3. A row without an outcome is left out.
#' abstracts$final_published[1] <- NA
#' fewer <- estimate_publication_chances(
#'   abstract_table = abstracts, predictors = "is_rct", verbose = FALSE)
#' unique(fewer$n_abstracts)
#' #> [1] 79
#' @export
estimate_publication_chances <- function(abstract_table, predictors,
                                         verbose = TRUE) {
  prepared <- prepare_model_rows(abstract_table, predictors, character(0),
                                 verbose)
  # The formula is written into the call, so that the model can be read again.
  chance_model <- do.call(stats::glm, list(
    formula = stats::as.formula(paste("final_published ~", prepared$right_side)),
    data = prepared$rows, family = stats::binomial()))
  grouped_predictors <- purrr::keep(
    predictors, function(one) !is.numeric(prepared$rows[[one]]))
  say_publication_models(verbose, "chances for: %s",
                         paste(grouped_predictors, collapse = ", "))

  chances <- dplyr::bind_rows(purrr::map(grouped_predictors, function(one) {
    group_chances <- marginaleffects::avg_predictions(
      chance_model, variables = one, type = "response")
    group_gap <- marginaleffects::avg_comparisons(
      chance_model, variables = one, type = "response")
    one_predictor <- tibble::tibble(
      predictor = one,
      group = as.character(group_chances[[one]]),
      chance_pct = 100 * group_chances$estimate,
      conf_low_pct = 100 * group_chances$conf.low,
      conf_high_pct = 100 * group_chances$conf.high)
    gaps <- tibble::tibble(
      group = sub(" - .*$", "", as.character(group_gap$contrast)),
      difference_pct = 100 * group_gap$estimate,
      difference_low_pct = 100 * group_gap$conf.low,
      difference_high_pct = 100 * group_gap$conf.high,
      p_value = group_gap$p.value)
    dplyr::left_join(dplyr::arrange(one_predictor, group), gaps, by = "group")
  }))
  chances <- dplyr::mutate(chances, n_abstracts = nrow(prepared$rows))
  say_publication_models(verbose, "output: %d rows", nrow(chances))
  chances
}

#' @title Refit the Logistic Model With the Congress Year
#'
#' @description
#' The publication rate differs between congresses. This model gives each
#' congress its own starting level (a random intercept) and compares the odds
#' ratios with those of the model without the year.
#'
#' @param abstract_table Data frame with one row per abstract, the columns
#'   \code{final_published} and \code{congress_year}, and the columns named in
#'   \code{predictors}. Rows with a missing value are left out.
#' @param predictors Character vector. The predictors of the logistic model.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble with one row per term, without the intercept: \code{term},
#'   \code{odds_ratio} with its 95\% Wald interval and \code{p_value},
#'   \code{odds_ratio_without_year}, \code{congress_year_sd} (spread of the
#'   congresses on the log-odds scale), \code{congress_year_p_value},
#'   \code{n_congresses} and \code{n_abstracts}.
#'
#' @importFrom assertthat assert_that is.flag
#' @importFrom dplyr all_of mutate
#' @importFrom lme4 VarCorr fixef glmer glmerControl
#' @importFrom stats as.formula binomial coef glm logLik pchisq pnorm qnorm vcov
#' @importFrom tibble tibble
#' @importFrom tidyr drop_na
#'
#' @examples
#' # Four congresses. Later ones publish more, and trials publish more.
#' abstracts <- data.frame(
#'   congress_year = rep(2012:2015, each = 60),
#'   is_rct = rep(c(TRUE, FALSE, FALSE), 80),
#'   n_authors = rep(1:6, 40),
#'   final_published = rep(1:60, 4) %% rep(c(8, 5, 4, 2), each = 60) == 0 |
#'     rep(c(TRUE, rep(FALSE, 5)), 40))
#'
#' # 1. The terms of the model.
#' with_year <- fit_congress_year_model(
#'   abstract_table = abstracts, predictors = c("is_rct", "n_authors"),
#'   verbose = FALSE)
#' with_year$term
#' #> [1] "is_rctTRUE" "n_authors"
#' # Do the congresses differ more than chance would allow?
#' with_year$congress_year_p_value[1] < 0.05
#' #> [1] TRUE
#'
#' # 2. One predictor, with the number of congresses used.
#' trials_only <- fit_congress_year_model(
#'   abstract_table = abstracts, predictors = "is_rct", verbose = FALSE)
#' trials_only$n_congresses
#' #> [1] 4
#'
#' # 3. Without the last congress.
#' earlier <- fit_congress_year_model(
#'   abstract_table = subset(abstracts, congress_year < 2015),
#'   predictors = "is_rct", verbose = FALSE)
#' earlier$n_abstracts
#' #> [1] 180
#' @export
fit_congress_year_model <- function(abstract_table, predictors,
                                    verbose = TRUE) {
  prepared <- prepare_model_rows(abstract_table, predictors, "congress_year",
                                 verbose)
  without_year <- stats::glm(
    stats::as.formula(paste("final_published ~", prepared$right_side)),
    data = prepared$rows, family = stats::binomial())
  with_year <- lme4::glmer(
    stats::as.formula(paste("final_published ~", prepared$right_side,
                            "+ (1 | congress_year)")),
    data = prepared$rows, family = stats::binomial(),
    # Older versions of lme4 stop too early with their own settings: 2.7727
    # where newer ones, and the likelihood worked out by hand, give 2.7730.
    control = lme4::glmerControl(optimizer = "bobyqa", tolPwrss = 1e-12,
                                 optCtrl = list(rhoend = 1e-8)))

  log_odds <- lme4::fixef(with_year)
  standard_errors <- sqrt(diag(as.matrix(stats::vcov(with_year))))
  half_width <- stats::qnorm(0.975) * standard_errors
  # The spread cannot be negative, so the p value of the test is halved.
  likelihood_gain <- max(0, 2 * (as.numeric(stats::logLik(with_year)) -
                                   as.numeric(stats::logLik(without_year))))
  year_terms <- tibble::tibble(
    term = names(log_odds),
    odds_ratio = exp(log_odds),
    conf_low = exp(log_odds - half_width),
    conf_high = exp(log_odds + half_width),
    p_value = 2 * stats::pnorm(-abs(log_odds / standard_errors)),
    odds_ratio_without_year = exp(stats::coef(without_year)[names(log_odds)]),
    congress_year_sd = attr(lme4::VarCorr(with_year)$congress_year, "stddev")[[1]],
    congress_year_p_value =
      stats::pchisq(likelihood_gain, df = 1, lower.tail = FALSE) / 2,
    n_congresses = length(unique(prepared$rows$congress_year)),
    n_abstracts = nrow(prepared$rows))
  say_publication_models(
    verbose, "output: %d congresses, spread %.2f on the log-odds scale, p = %.2g",
    year_terms$n_congresses[1], year_terms$congress_year_sd[1],
    year_terms$congress_year_p_value[1])
  year_terms[year_terms$term != "(Intercept)", ]
}

#' @title Estimate the Chance of Publication by Number of Authors
#'
#' @description
#' Fits the logistic model with a curve (a restricted cubic spline) for the
#' number of authors, so that the chance may rise and then level off. For each
#' count, every abstract is given that count and the predictions are averaged.
#'
#' @param abstract_table Data frame with one row per abstract, the columns
#'   \code{final_published} and \code{n_authors}, and the columns named in
#'   \code{predictors}. Rows with a missing value are left out.
#' @param predictors Character vector. The predictors of the logistic model. It
#'   must hold \code{"n_authors"}.
#' @param author_values Numeric vector. The author counts to give a chance for.
#'   Defaults to \code{1:10}.
#' @param knots Integer scalar. Number of knots of the curve, 3 to 7. Defaults to
#'   \code{4}.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble with one row per value: \code{n_authors}, \code{chance_pct}
#'   with its 95\% interval, \code{abstracts_with_count} (how many abstracts have
#'   that count), \code{p_any_effect} (is there any association),
#'   \code{p_curved} (is it more than a straight line) and \code{n_abstracts}.
#'
#' @importFrom assertthat assert_that is.count is.flag
#' @importFrom dplyr all_of bind_rows mutate
#' @importFrom purrr map
#' @importFrom rms lrm rcs
#' @importFrom stats anova as.formula model.matrix plogis predict qlogis qnorm
#' @importFrom stats vcov
#' @importFrom tibble as_tibble tibble
#' @importFrom tidyr drop_na
#'
#' @examples
#' # The share published rises up to four authors and then stays at one half.
#' abstracts <- data.frame(
#'   n_authors = rep(1:8, each = 20),
#'   is_rct = rep(c(TRUE, FALSE), 80),
#'   final_published = rep(1:20, 8) <= rep(c(2, 4, 7, 10, 10, 10, 10, 10),
#'                                         each = 20))
#'
#' # 1. The chance with one and with four authors.
#' curve <- estimate_author_curve(
#'   abstract_table = abstracts, predictors = c("n_authors", "is_rct"),
#'   author_values = c(1, 4), knots = 4, verbose = FALSE)
#' curve$chance_pct[2] > 3 * curve$chance_pct[1]
#' #> [1] TRUE
#' # How many abstracts stand behind each point.
#' curve$abstracts_with_count
#' #> [1] 20 20
#'
#' # 2. A simpler curve, for a count that no abstract has.
#' simple <- estimate_author_curve(
#'   abstract_table = abstracts, predictors = "n_authors",
#'   author_values = 12, knots = 3, verbose = FALSE)
#' simple$abstracts_with_count
#' #> [1] 0
#'
#' # 3. Is there any association, and is it more than a straight line?
#' tested <- estimate_author_curve(
#'   abstract_table = abstracts, predictors = c("is_rct", "n_authors"),
#'   author_values = 1:8, knots = 4, verbose = FALSE)
#' tested$p_any_effect[1] < 0.05
#' #> [1] TRUE
#' @export
estimate_author_curve <- function(abstract_table, predictors,
                                  author_values = 1:10, knots = 4,
                                  verbose = TRUE) {
  assertthat::assert_that("n_authors" %in% predictors,
                          msg = "predictors must hold n_authors")
  assertthat::assert_that(is.numeric(author_values), length(author_values) > 0)
  assertthat::assert_that(assertthat::is.count(knots), knots >= 3, knots <= 7)
  prepared <- prepare_model_rows(abstract_table, predictors, "n_authors",
                                 verbose)
  rcs <- rms::rcs
  # rms cannot always predict from text columns, so the groups become 0 and 1.
  model_columns <- tibble::as_tibble(stats::model.matrix(
    stats::as.formula(paste("~", prepared$right_side)), data = prepared$rows)[
      , -1, drop = FALSE], .name_repair = make.names)
  curve_terms <- sub("^n_authors$", sprintf("rcs(n_authors, %d)", knots),
                     names(model_columns))
  model_columns$final_published <- prepared$rows$final_published
  curve_formula <- stats::as.formula(
    paste("final_published ~", paste(curve_terms, collapse = " + ")))
  curve_model <- rms::lrm(curve_formula, data = model_columns)
  curve_tests <- stats::anova(curve_model)
  author_row <- which(trimws(rownames(curve_tests)) == "n_authors")[1]
  say_publication_models(verbose, "curve with %d knots: any effect p = %.3f",
                         knots, curve_tests[author_row, "P"])

  covariance <- stats::vcov(curve_model)
  author_curve <- dplyr::bind_rows(purrr::map(author_values, function(count) {
    design <- stats::predict(curve_model,
                             dplyr::mutate(model_columns, n_authors = count),
                             type = "x")
    design <- cbind(1, design)
    chances <- stats::plogis(as.vector(design %*% curve_model$coefficients))
    average_chance <- mean(chances)
    # Delta method, on the log-odds scale so that the limits stay in 0 to 1.
    gradient <- colMeans(chances * (1 - chances) * design)
    standard_error <- sqrt(as.numeric(t(gradient) %*% covariance %*% gradient)) /
      (average_chance * (1 - average_chance))
    half_width <- stats::qnorm(0.975) * standard_error
    tibble::tibble(
      n_authors = count,
      chance_pct = 100 * average_chance,
      conf_low_pct =
        100 * stats::plogis(stats::qlogis(average_chance) - half_width),
      conf_high_pct =
        100 * stats::plogis(stats::qlogis(average_chance) + half_width),
      abstracts_with_count = sum(prepared$rows$n_authors == count))
  }))
  author_curve <- dplyr::mutate(
    author_curve,
    p_any_effect = curve_tests[author_row, "P"],
    p_curved = curve_tests[author_row + 1, "P"],
    n_abstracts = nrow(prepared$rows))
  say_publication_models(verbose, "output: %d author counts", nrow(author_curve))
  author_curve
}
