# utils_ph.R - check and repair the proportional hazards assumption
#
# The previous implementation carried a singleton assumption in the place that
# mattered least visibly. It built two sensitivity fits -- strata on every
# violator, and tt() on the numeric ones -- then reported the global p of the
# FIRST while labelling the remediation with a description of the SECOND. The
# committed artifact therefore said
#     remediation = "time_varying:n_authors;strata:is_us_based"
#     remediated_global_p = 0.607
# where 0.607 came from a model that stratified on both, including on a numeric
# covariate. The label and the number described different models, and nothing
# checked that they agreed.
#
# A constraint drives the design and is worth stating plainly: survival::cox.zph
# REFUSES to run on a model containing tt() terms ("function not defined for
# models with tt() terms"). So a tt()-remediated model cannot yield a
# post-remediation global PH p at all. Any implementation that reports one for a
# tt() model is reporting a number from a different fit. The production model is
# therefore the one whose PH is re-testable, and tt() fits are retained as
# sensitivity analyses carrying their own evidence -- the tt term's p-value,
# which is a direct test of non-proportionality -- plus AIC against the original.

PH_REMEDIATION_RULES <- list(
  numeric = list(
    production = "strata_binned",
    sensitivity = "time_varying",
    rationale = paste(
      "A numeric violator is stratified on its distinct values for the",
      "production fit so the PH assumption can be re-tested, and additionally",
      "fitted with a log-time interaction as a sensitivity analysis, which",
      "keeps the effect estimable but makes cox.zph undefined.")),
  logical = list(
    production = "strata", sensitivity = NA_character_,
    rationale = "A binary violator moves into strata(), absorbing its baseline hazard."),
  factor = list(
    production = "strata", sensitivity = NA_character_,
    rationale = "A categorical violator moves into strata(), absorbing its baseline hazard."),
  character = list(
    production = "strata", sensitivity = NA_character_,
    rationale = "A categorical violator moves into strata(), absorbing its baseline hazard.")
)

#' Classify a covariate for remediation purposes.
#'
#' @param x Vector. One column of the model data.
#' @return Character scalar. `"numeric"`, `"logical"`, `"factor"` or
#'   `"character"`, the names of `PH_REMEDIATION_RULES`, or `"unsupported"`.
#'
#' @examples
#' # 1. A count and a yes/no column.
#' ph_variable_type(x = c(3, 5, 8))
#' #> [1] "numeric"
#' ph_variable_type(x = c(TRUE, FALSE))
#' #> [1] "logical"
#'
#' # 2. Categories, stored either way.
#' ph_variable_type(x = factor(c("oral", "video")))
#' #> [1] "factor"
#' ph_variable_type(x = c("academic", "community"))
#' #> [1] "character"
#'
#' # 3. A type with no rule, which ph_plan_remediation() refuses.
#' ph_variable_type(x = as.POSIXlt("2023-11-07"))
#' #> [1] "unsupported"
#'
#' @export
ph_variable_type <- function(x) {
  if (is.logical(x)) return("logical")
  if (is.factor(x)) return("factor")
  if (is.character(x)) return("character")
  if (is.numeric(x)) return("numeric")
  "unsupported"
}

#' Identify every PH-violating covariate.
#'
#' @param zph A `survival::cox.zph()` result, or `NULL` when the test could not
#'   be run.
#' @param candidates Character vector. Model terms that may count as violators.
#'   Other rows of the test are ignored.
#' @param alpha Numeric scalar. A term violates when its p-value is below this.
#'   Defaults to `0.05`.
#' @return A list of three: `global_p`, the p-value of the whole model;
#'   `violators`, a character vector; and `table`, the test for each term.
#'   `violators` is `character(0)` when nothing violates, and the caller must
#'   distinguish that from `zph` missing, which returns `global_p = NA`.
#'
#' @examples
#' # 1. Two covariates fail the test at 5%.
#' schoenfeld_test <- list(table = cbind(
#'   chisq = c(9.2, 4.6, 0.3, 14.1), df = c(1, 1, 1, 3),
#'   p = c(0.002, 0.03, 0.58, 0.003)))
#' rownames(schoenfeld_test$table) <- c("n_authors", "is_us", "is_rct",
#'                                      "GLOBAL")
#' ph_identify_violators(zph = schoenfeld_test,
#'                       candidates = c("n_authors", "is_us", "is_rct"),
#'                       alpha = 0.05)[c("global_p", "violators")]
#' #> $global_p
#' #> [1] 0.003
#' #>
#' #> $violators
#' #> [1] "n_authors" "is_us"
#' #>
#'
#' # 2. A stricter level leaves one.
#' ph_identify_violators(zph = schoenfeld_test,
#'                       candidates = c("n_authors", "is_us", "is_rct"),
#'                       alpha = 0.01)$violators
#' #> [1] "n_authors"
#'
#' # 3. The test could not be run. global_p is NA, which is how this differs
#' #    from a test that found nothing.
#' ph_identify_violators(zph = NULL, candidates = "n_authors",
#'                       alpha = 0.05)[c("global_p", "violators")]
#' #> $global_p
#' #> [1] NA
#' #>
#' #> $violators
#' #> character(0)
#' #>
#'
#' @export
ph_identify_violators <- function(zph, candidates, alpha = 0.05) {
  if (is.null(zph)) {
    return(list(global_p = NA_real_, violators = character(0),
                table = data.frame(term = character(0), chisq = numeric(0),
                                   df = numeric(0), p = numeric(0),
                                   stringsAsFactors = FALSE)))
  }
  tab <- as.data.frame(zph$table)
  tab$term <- rownames(tab)
  gp <- suppressWarnings(as.numeric(tab$p[tab$term == "GLOBAL"]))
  if (!length(gp)) gp <- NA_real_
  v <- tab$term[tab$term != "GLOBAL" & !is.na(tab$p) & tab$p < alpha]
  list(global_p = gp,
       violators = intersect(v, candidates),
       table = tab[, c("term", "chisq", "df", "p")])
}

#' Plan remediation for every violator, or refuse.
#'
#' Fails closed: a violator whose type has no registered rule stops the run
#' rather than being dropped, because a silently unremediated violator is
#' indistinguishable in the output from one that never violated.
#'
#' @param violators Character vector. Terms from [ph_identify_violators()].
#' @param data Data frame. The model data, used to see each violator's type.
#' @param rules Named list. One rule per variable type. Defaults to
#'   `PH_REMEDIATION_RULES`.
#' @return A data frame with one row per violator: `variable`, `variable_type`,
#'   `remediation` (used in the production model), `sensitivity` (used in the
#'   sensitivity model, or `NA`) and `rationale`.
#'
#' @examples
#' # 1. A number and a yes/no covariate get different plans.
#' model_frame <- data.frame(n_authors = c(3, 5, 8),
#'                           is_us = c(TRUE, FALSE, TRUE))
#' ph_plan_remediation(violators = c("n_authors", "is_us"),
#'                     data = model_frame, rules = PH_REMEDIATION_RULES)[
#'   c("variable", "variable_type", "remediation", "sensitivity")]
#' #>    variable variable_type   remediation  sensitivity
#' #> 1 n_authors       numeric strata_binned time_varying
#' #> 2     is_us       logical        strata         <NA>
#'
#' # 2. No violators, so nothing to plan.
#' nrow(ph_plan_remediation(violators = character(0), data = model_frame,
#'                          rules = PH_REMEDIATION_RULES))
#' #> [1] 0
#'
#' # 3. A covariate that is not in the data stops the run.
#' refusal <- tryCatch(
#'   ph_plan_remediation(violators = "congress", data = model_frame,
#'                       rules = PH_REMEDIATION_RULES),
#'   error = function(condition) conditionMessage(condition))
#' substr(refusal, 1, 62)
#' #> [1] "No registered PH remediation rule for: congress (unsupported)."
#'
#' @export
ph_plan_remediation <- function(violators, data, rules = PH_REMEDIATION_RULES) {
  if (!length(violators))
    return(data.frame(variable = character(0), variable_type = character(0),
                      remediation = character(0), sensitivity = character(0),
                      rationale = character(0), stringsAsFactors = FALSE))

  types <- vapply(violators, function(v) {
    if (!v %in% names(data)) return("unsupported")
    ph_variable_type(data[[v]])
  }, character(1))

  unknown <- violators[!types %in% names(rules)]
  if (length(unknown))
    stop("No registered PH remediation rule for: ",
         paste(sprintf("%s (%s)", unknown, types[violators %in% unknown]),
               collapse = ", "),
         ". Register a rule in PH_REMEDIATION_RULES or remove the term; a ",
         "violator with no rule must not pass silently.", call. = FALSE)

  data.frame(
    variable = unname(violators),
    variable_type = unname(types),
    remediation = vapply(types, function(t) rules[[t]]$production, character(1),
                         USE.NAMES = FALSE),
    sensitivity = vapply(types, function(t) rules[[t]]$sensitivity %||% NA_character_,
                         character(1), USE.NAMES = FALSE),
    rationale = vapply(types, function(t) rules[[t]]$rationale, character(1),
                       USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
}

#' Build the production remediated formula.
#'
#' Every violator is remediated according to its plan; non-violating terms are
#' carried through unchanged. Works for zero, one or many violators.
#'
#' @param all_terms Character vector. Every term of the original model.
#' @param plan Data frame from [ph_plan_remediation()].
#' @param surv_lhs Character scalar. Left-hand side of the formula. Defaults to
#'   `"Surv(time, event)"`.
#' @return A formula. Stops when no unstratified term would be left.
#'
#' @importFrom stats as.formula
#'
#' @examples
#' # 1. One violator moves into strata(). The others stay as they are.
#' one_violator <- data.frame(variable = "is_us", remediation = "strata",
#'                            sensitivity = NA)
#' format(ph_production_formula(
#'   all_terms = c("n_authors", "is_us", "is_rct"), plan = one_violator,
#'   surv_lhs = "Surv(time, event)"))
#' #> [1] "Surv(time, event) ~ n_authors + is_rct + strata(is_us)"
#'
#' # 2. Two violators, with the study's own column names on the left.
#' two_violators <- data.frame(variable = c("is_us", "n_authors"),
#'                             remediation = c("strata", "strata_binned"),
#'                             sensitivity = c(NA, "time_varying"))
#' format(ph_production_formula(
#'   all_terms = c("n_authors", "is_us", "is_rct"), plan = two_violators,
#'   surv_lhs = "Surv(months, published)"))
#' #> [1] "Surv(months, published) ~ is_rct + strata(is_us) + strata(n_authors)"
#'
#' # 3. A model with every covariate stratified estimates nothing.
#' refusal <- tryCatch(
#'   ph_production_formula(all_terms = "is_us", plan = one_violator,
#'                         surv_lhs = "Surv(time, event)"),
#'   error = function(condition) conditionMessage(condition))
#' substr(refusal, 1, 48)
#' #> [1] "Remediation removed every covariate from the mod"
#'
#' @export
ph_production_formula <- function(all_terms, plan, surv_lhs = "Surv(time, event)") {
  strat <- plan$variable[plan$remediation %in% c("strata", "strata_binned")]
  keep  <- setdiff(all_terms, strat)
  # A right-hand side of nothing but strata() terms is degenerate: strata
  # absorbs baseline hazard and estimates no coefficient, so such a fit has no
  # covariates at all. That is a different failure from an empty formula and
  # would otherwise produce a model with nothing to report.
  if (!length(keep))
    stop("Remediation removed every covariate from the model: ",
         "all of (", paste(all_terms, collapse = ", "), ") would be stratified. ",
         "A fit of only strata() terms estimates nothing.", call. = FALSE)
  rhs <- c(keep, sprintf("strata(%s)", strat))
  stats::as.formula(paste(surv_lhs, "~", paste(rhs, collapse = " + ")))
}

#' Build the time-varying sensitivity formula for numeric violators.
#'
#' Keeps every term and adds a `tt()` term for each numeric violator, so that
#' its effect can change with time.
#'
#' @param all_terms Character vector. Every term of the original model.
#' @param plan Data frame from [ph_plan_remediation()].
#' @param surv_lhs Character scalar. Left-hand side of the formula. Defaults to
#'   `"Surv(time, event)"`.
#' @return A formula, or `NULL` when no violator takes a time-varying rule.
#'
#' @importFrom stats as.formula
#'
#' @examples
#' # 1. A tt() term is added for the numeric violator, and nothing is removed.
#' numeric_plan <- data.frame(variable = c("is_us", "n_authors"),
#'                            remediation = c("strata", "strata_binned"),
#'                            sensitivity = c(NA, "time_varying"))
#' format(ph_timevarying_formula(
#'   all_terms = c("n_authors", "is_us"), plan = numeric_plan,
#'   surv_lhs = "Surv(time, event)"))
#' #> [1] "Surv(time, event) ~ n_authors + is_us + tt(n_authors)"
#'
#' # 2. The study's own column names on the left.
#' format(ph_timevarying_formula(
#'   all_terms = "n_authors", plan = numeric_plan[2, ],
#'   surv_lhs = "Surv(months, published)"))
#' #> [1] "Surv(months, published) ~ n_authors + tt(n_authors)"
#'
#' # 3. No numeric violator, so there is no such model.
#' ph_timevarying_formula(all_terms = "is_us", plan = numeric_plan[1, ],
#'                        surv_lhs = "Surv(time, event)")
#' #> NULL
#'
#' @export
ph_timevarying_formula <- function(all_terms, plan, surv_lhs = "Surv(time, event)") {
  tv <- plan$variable[!is.na(plan$sensitivity) & plan$sensitivity == "time_varying"]
  if (!length(tv)) return(NULL)
  stats::as.formula(paste(surv_lhs, "~", paste(all_terms, collapse = " + "), "+",
                          paste(sprintf("tt(%s)", tv), collapse = " + ")))
}

#' Post-remediation PH test, where one is defined.
#'
#' `cox.zph` is undefined for models containing `tt()` terms. Returning `NA`
#' without saying so is how a missing diagnostic becomes indistinguishable from
#' a passing one, so the reason is returned alongside.
#'
#' @param fit A `survival::coxph()` fit, or `NULL`.
#' @return A list of two: `global_p`, numeric or `NA`, and `status`, one of
#'   `"ok"`, `"undefined_for_tt_models"`, `"model_not_fitted"` and
#'   `"cox_zph_failed"`.
#'
#' @importFrom stats terms
#' @importFrom survival cox.zph
#'
#' @examples
#' # 1. A fitted model: the global p-value of its Schoenfeld test.
#' plain_fit <- survival::coxph(
#'   survival::Surv(time, status) ~ age + sex, data = survival::lung)
#' retested <- ph_retest(fit = plain_fit)
#' retested$status
#' #> [1] "ok"
#' round(retested$global_p, 2)
#' #> [1] 0.25
#'
#' # 2. A model with a tt() term cannot be tested, and says so.
#' tt_fit <- survival::coxph(
#'   survival::Surv(time, status) ~ age + tt(age), data = survival::lung,
#'   tt = function(x, t, ...) x * log(t))
#' ph_retest(fit = tt_fit)
#' #> $global_p
#' #> [1] NA
#' #>
#' #> $status
#' #> [1] "undefined_for_tt_models"
#' #>
#'
#' # 3. A model that was never fitted.
#' ph_retest(fit = NULL)$status
#' #> [1] "model_not_fitted"
#'
#' @export
ph_retest <- function(fit) {
  if (is.null(fit)) return(list(global_p = NA_real_, status = "model_not_fitted"))
  has_tt <- any(grepl("tt\\(", attr(stats::terms(fit), "term.labels")))
  if (has_tt)
    return(list(global_p = NA_real_,
                status = "undefined_for_tt_models"))
  z <- tryCatch(survival::cox.zph(fit), error = function(e) NULL)
  if (is.null(z)) return(list(global_p = NA_real_, status = "cox_zph_failed"))
  list(global_p = unname(z$table["GLOBAL", "p"]), status = "ok")
}

#' Model comparison that does not disappear when there are many violators.
#'
#' @param fits Named list of `survival::coxph()` fits. A `NULL` entry is a model
#'   that could not be fitted, and is left out. Name the unremediated model
#'   `original` to get differences from it.
#' @return A data frame with one row per model: `model`, `aic`, `n_terms` and
#'   `delta_aic_vs_original`, which is `NA` without an `original` fit.
#'
#' @importFrom stats AIC terms
#'
#' @examples
#' # 1. The remediated model against the original. Lower AIC is better.
#' original <- survival::coxph(
#'   survival::Surv(time, status) ~ age + sex, data = survival::lung)
#' smaller <- survival::coxph(
#'   survival::Surv(time, status) ~ age, data = survival::lung)
#' ph_model_comparison(fits = list(original = original, age_only = smaller))
#' #>      model     aic n_terms delta_aic_vs_original
#' #> 1 original 1489.70       2                  0.00
#' #> 2 age_only 1497.58       1                  7.88
#'
#' # 2. A model that could not be fitted is left out.
#' ph_model_comparison(fits = list(original = original, failed = NULL))$model
#' #> [1] "original"
#'
#' # 3. Without a model named "original" there is no difference to report.
#' ph_model_comparison(fits = list(age_only = smaller))$delta_aic_vs_original
#' #> [1] NA
#'
#' @export
ph_model_comparison <- function(fits) {
  keep <- fits[!vapply(fits, is.null, logical(1))]
  if (!length(keep))
    return(data.frame(model = character(0), aic = numeric(0),
                      n_terms = integer(0), delta_aic_vs_original = numeric(0),
                      stringsAsFactors = FALSE))
  aic <- vapply(keep, function(f) tryCatch(as.numeric(stats::AIC(f)),
                                           error = function(e) NA_real_), numeric(1))
  nt <- vapply(keep, function(f) length(attr(stats::terms(f), "term.labels")),
               integer(1))
  base <- if ("original" %in% names(keep)) aic[["original"]] else NA_real_
  data.frame(model = names(keep), aic = round(unname(aic), 2),
             n_terms = unname(nt),
             delta_aic_vs_original = round(unname(aic) - base, 2),
             stringsAsFactors = FALSE)
}

#' Use `b` when `a` is NULL
#' @param a Value to use when there is one.
#' @param b Value to use otherwise.
#' @return `a` or `b`.
#' @noRd
`%||%` <- function(a, b) if (is.null(a)) b else a
