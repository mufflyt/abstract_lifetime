# utils_senior_author.R - does the senior author's experience matter?
#
# A study of four societies, AAGL's 2018 talks among them, found more papers when
# the last author had a higher h-index (Arch Gynecol Obstet 2025;311:723). An
# h-index of today includes what came after the congress, even the paper itself.
# So this counts the papers that the last author had before the congress year.

source(here::here("R", "utils_author_counts.R"))
source(here::here("R", "utils_publication_models.R"))
source(here::here("R", "utils_chance_report.R"))

#' Print one line to the console
#' @param verbose TRUE to print.
#' @param template Text for `sprintf()`.
#' @param ... Values for the template.
#' @return NULL, invisibly.
#' @noRd
say_senior_author <- function(verbose, template, ...) {
  if (verbose) message("[senior author] ", sprintf(template, ...))
  invisible(NULL)
}

#' Count the earlier papers of one author, by year, in OpenAlex
#' @param author_id OpenAlex id without its address, such as `"A5026957798"`.
#' @param fetch_works Function that queries OpenAlex.
#' @return A tibble with `paper_year` and `paper_count`. No rows when the author
#'   has no paper in PubMed.
#' @noRd
count_papers_by_year <- function(author_id, fetch_works) {
  yearly <- fetch_or_stop(
    fetch_works, entity = "works", author.id = author_id, has_pmid = TRUE,
    type = c("article", "review"), group_by = "publication_year",
    verbose = FALSE)
  if (is.null(yearly) || NROW(yearly) == 0) {
    return(tibble::tibble(paper_year = integer(), paper_count = integer()))
  }
  tibble::tibble(paper_year = as.integer(yearly$key),
                 paper_count = as.integer(yearly$count))
}

#' @title Count the Senior Author's Papers From Before the Congress
#'
#' @description
#' Looks up each abstract in OpenAlex by its DOI, takes the last author, and
#' counts that person's articles and reviews in PubMed from the years before the
#' congress. Papers of the congress year are left out, because they may have come
#' after it.
#'
#' @param congress_abstracts Data frame with one row per abstract and the columns
#'   \code{abstract_id}, \code{doi} and \code{congress_year}.
#' @param batch_size Integer scalar. DOIs per request, 50 at most. Defaults to
#'   \code{50}.
#' @param fetch_works Function that queries OpenAlex. Defaults to
#'   \code{openalexR::oa_fetch}. Tests pass a stand-in.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble in the order of \code{congress_abstracts}:
#'   \code{abstract_id}, \code{openalex_author_id} and
#'   \code{papers_before_congress}. Both are \code{NA} where OpenAlex cannot tell
#'   who the last author is. Stops with class \code{openalex_search_failed} when
#'   OpenAlex does not answer.
#'
#' @importFrom assertthat assert_that has_name is.count is.flag
#' @importFrom purrr map map2_int map_chr
#' @importFrom stats median setNames
#' @importFrom stringr str_remove
#' @importFrom tibble tibble
#'
#' @examples
#' # A stand-in for OpenAlex, so the examples need no network. One abstract with
#' # two authors. The last one, A5, has 3 papers of 2014 and 10 of 2015.
#' stand_in <- function(..., doi = NULL) {
#'   if (is.null(doi)) return(data.frame(key = c("2014", "2015"),
#'                                       count = c(3, 10)))
#'   list(list(doi = "https://doi.org/10.1/a", authorships = list(
#'     list(author = list(id = "https://openalex.org/A9")),
#'     list(author = list(id = "https://openalex.org/A5")))))
#' }
#' talk <- data.frame(abstract_id = "A1", doi = "10.1/a", congress_year = 2015)
#'
#' # 1. At the congress of 2015 only the papers of 2014 count.
#' fetch_senior_author_papers(
#'   congress_abstracts = talk, batch_size = 50, fetch_works = stand_in,
#'   verbose = FALSE) |>
#'   as.data.frame()
#' #>   abstract_id openalex_author_id papers_before_congress
#' #> 1          A1                 A5                      3
#'
#' # 2. A year later the papers of 2015 count too.
#' fetch_senior_author_papers(
#'   congress_abstracts = transform(talk, congress_year = 2016),
#'   batch_size = 1, fetch_works = stand_in,
#'   verbose = FALSE)$papers_before_congress
#' #> [1] 13
#'
#' # 3. With the log printed.
#' fetch_senior_author_papers(
#'   congress_abstracts = talk, batch_size = 50, fetch_works = stand_in,
#'   verbose = TRUE)$papers_before_congress
#' #> [senior author] asking OpenAlex about the last authors of 1 abstracts
#' #> [senior author] asking for the papers of 1 authors
#' #> [senior author] 1 counted, 0 unknown, median 3 earlier papers
#' #> [1] 3
#' @export
fetch_senior_author_papers <- function(congress_abstracts, batch_size = 50,
                                       fetch_works = openalexR::oa_fetch,
                                       verbose = TRUE) {
  assertthat::assert_that(is.data.frame(congress_abstracts),
                          nrow(congress_abstracts) > 0)
  assertthat::assert_that(assertthat::has_name(
    congress_abstracts, c("abstract_id", "doi", "congress_year")))
  assertthat::assert_that(!anyNA(congress_abstracts$doi),
                          !anyNA(congress_abstracts$congress_year))
  assertthat::assert_that(assertthat::is.count(batch_size), batch_size <= 50,
                          is.function(fetch_works),
                          assertthat::is.flag(verbose))
  dois <- plain_doi(congress_abstracts$doi)
  say_senior_author(verbose, "asking OpenAlex about the last authors of %d abstracts",
                    length(dois))
  batches <- unname(split(dois, ceiling(seq_along(dois) / batch_size)))
  works <- unlist(purrr::map(batches, function(batch_dois) {
    batch_works <- fetch_or_stop(
      fetch_works, entity = "works", doi = batch_dois,
      options = list(select = c("id", "doi", "authorships")),
      output = "list", verbose = FALSE)
    if (!is.null(batch_works$doi)) list(batch_works) else batch_works
  }), recursive = FALSE)
  last_ids <- purrr::map_chr(works, function(work) {
    author_list <- work$authorships
    if (length(author_list) == 0) return(NA_character_)
    text_or_na(author_list[[length(author_list)]]$author$id)
  })
  found_dois <- plain_doi(purrr::map_chr(works, \(work) text_or_na(work$doi)))
  senior_ids <- stringr::str_remove(last_ids[match(dois, found_dois)],
                                    "^https://openalex.org/")

  asked_ids <- unique(senior_ids[!is.na(senior_ids)])
  say_senior_author(verbose, "asking for the papers of %d authors",
                    length(asked_ids))
  yearly_papers <- stats::setNames(
    purrr::map(asked_ids, count_papers_by_year, fetch_works = fetch_works),
    asked_ids)
  earlier_papers <- purrr::map2_int(
    senior_ids, congress_abstracts$congress_year, function(one_id, one_year) {
      if (is.na(one_id)) return(NA_integer_)
      papers <- yearly_papers[[one_id]]
      sum(papers$paper_count[papers$paper_year < one_year])
    })
  say_senior_author(verbose,
                    "%d counted, %d unknown, median %.0f earlier papers",
                    sum(!is.na(earlier_papers)), sum(is.na(earlier_papers)),
                    stats::median(earlier_papers, na.rm = TRUE))
  tibble::tibble(abstract_id = congress_abstracts$abstract_id,
                 openalex_author_id = senior_ids,
                 papers_before_congress = earlier_papers)
}

#' Sort the number of earlier papers into five groups
#' @param earlier_papers Whole numbers, NA where unknown.
#' @return An ordered set of groups as a factor.
#' @noRd
group_senior_experience <- function(earlier_papers) {
  cut(earlier_papers, breaks = c(-1, 0, 5, 20, 60, Inf),
      labels = c("None", "1 to 5", "6 to 20", "21 to 60", "More than 60"))
}

#' Odds ratio for twice as many earlier papers, with its interval
#' @param model_rows Talks with a known `log2_papers`.
#' @param predictors The other predictors.
#' @param check_name What this fit checks.
#' @return One row: the check, the odds ratio, its interval and p value, and the
#'   number of abstracts.
#' @noRd
check_senior_effect <- function(model_rows, predictors, check_name) {
  prepared <- prepare_model_rows(model_rows, c(predictors, "log2_papers"),
                                 character(0), verbose = FALSE)
  fitted_model <- stats::glm(
    stats::as.formula(paste("final_published ~", prepared$right_side)),
    data = prepared$rows, family = stats::binomial())
  paper_term <- summary(fitted_model)$coefficients["log2_papers", ]
  half_width <- stats::qnorm(0.975) * paper_term[["Std. Error"]]
  tibble::tibble(
    check = check_name, odds_ratio = exp(paper_term[["Estimate"]]),
    conf_low = exp(paper_term[["Estimate"]] - half_width),
    conf_high = exp(paper_term[["Estimate"]] + half_width),
    p_value = paper_term[["Pr(>|z|)"]], n_abstracts = nrow(prepared$rows))
}

#' @title Estimate What the Senior Author's Experience Goes With
#'
#' @description
#' Adds the senior author's earlier papers to the logistic model. Returns the
#' chance of a full paper for five groups of experience, the odds ratio for twice
#' as many papers in five settings, and the other predictors with and without the
#' new one.
#'
#' @param abstract_table Data frame with one row per abstract, the columns
#'   \code{final_published}, \code{congress_year} and
#'   \code{papers_before_congress}, and those named in \code{predictors}. Rows
#'   with a missing value are left out.
#' @param predictors Character vector. The other predictors of the model.
#' @param verbose Logical scalar. Print the progress to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A list of three tibbles. \code{chances}: one row per group, in percent,
#'   with how many abstracts were left out because the senior author's papers
#'   (\code{n_senior_unknown}) or only another value (\code{n_other_missing}) are
#'   unknown.
#'   \code{checks}: one row per setting. \code{model}: one row per term, with
#'   \code{odds_ratio_without} from the same abstracts.
#'
#' @importFrom assertthat assert_that has_name is.flag
#' @importFrom dplyr across arrange bind_rows count filter left_join mutate transmute
#' @importFrom purrr map
#' @importFrom stats as.formula binomial coef glm qnorm
#' @importFrom tibble tibble
#'
#' @examples
#' # 800 made-up talks. More experience, more papers.
#' set.seed(4)
#' talks <- data.frame(
#'   congress_year = rep(2012:2023, length.out = 800),
#'   is_rct = rep(c(TRUE, FALSE, FALSE, FALSE), 200),
#'   papers_before_congress = rep(c(0, 3, 12, 40, 150), each = 160))
#' talks$final_published <- stats::runif(800) <
#'   rep(c(0.1, 0.2, 0.3, 0.4, 0.5), each = 160) +
#'   ifelse(talks$congress_year > 2017, 0.2, 0)
#'
#' # 1. Three tables.
#' effect <- estimate_senior_author_effect(
#'   abstract_table = talks, predictors = "is_rct", verbose = FALSE)
#' names(effect)
#' #> [1] "chances" "checks"  "model"
#'
#' # 2. The groups, from no earlier paper to more than 60.
#' estimate_senior_author_effect(
#'   abstract_table = talks, predictors = "is_rct",
#'   verbose = FALSE)$chances$abstracts_in_group
#' #> [1] 160 160 160 160 160
#'
#' # 3. Talks whose senior author is unknown are left out.
#' talks$papers_before_congress[1:100] <- NA
#' estimate_senior_author_effect(
#'   abstract_table = talks, predictors = "is_rct",
#'   verbose = FALSE)$checks$n_abstracts[1]
#' #> [1] 700
#' @export
estimate_senior_author_effect <- function(abstract_table, predictors,
                                          verbose = TRUE) {
  assertthat::assert_that(is.data.frame(abstract_table))
  assertthat::assert_that(assertthat::has_name(
    abstract_table, c("congress_year", "papers_before_congress")))
  assertthat::assert_that(is.character(predictors), length(predictors) > 0)
  assertthat::assert_that(assertthat::is.flag(verbose))
  known <- prepare_model_rows(abstract_table, predictors,
                              c("congress_year", "papers_before_congress"),
                              verbose = FALSE)$rows |>
    dplyr::mutate(experience = group_senior_experience(papers_before_congress),
                  log2_papers = log2(1 + papers_before_congress))
  say_senior_author(verbose, "input: %d abstracts, %d of them complete",
                    nrow(abstract_table), nrow(known))

  chances <- estimate_publication_chances(
    known, c(predictors, "experience"), verbose = FALSE) |>
    dplyr::filter(predictor == "experience") |>
    dplyr::transmute(experience = factor(group, levels(known$experience)),
                     dplyr::across(c(chance_pct, conf_low_pct, conf_high_pct))) |>
    dplyr::arrange(experience) |>
    dplyr::left_join(
      dplyr::count(known, experience, name = "abstracts_in_group"),
      by = "experience") |>
    dplyr::mutate(
      n_abstracts = nrow(known), n_evaluated = nrow(abstract_table),
      n_senior_unknown = sum(is.na(abstract_table$papers_before_congress)),
      n_other_missing = n_evaluated - n_abstracts - n_senior_unknown)

  by_congress <- fit_congress_year_model(
    known, c(predictors, "log2_papers"), verbose = FALSE) |>
    dplyr::filter(term == "log2_papers") |>
    dplyr::transmute(check = "A level for each congress", odds_ratio, conf_low,
                     conf_high, p_value, n_abstracts)
  checks <- dplyr::bind_rows(
    check_senior_effect(known, predictors, "All talks"),
    by_congress,
    check_senior_effect(dplyr::filter(known, papers_before_congress > 0),
                        predictors, "Only senior authors with earlier papers"),
    check_senior_effect(dplyr::filter(known, congress_year < 2018),
                        predictors, "Congresses of 2012 to 2017"),
    check_senior_effect(dplyr::filter(known, congress_year >= 2018),
                        predictors, "Congresses of 2018 to 2023"))

  fit_terms <- function(model_predictors) {
    stats::glm(stats::as.formula(paste(
      "final_published ~", paste(model_predictors, collapse = " + "))),
      data = known, family = stats::binomial())
  }
  with_senior <- summary(fit_terms(c(predictors, "log2_papers")))$coefficients
  half_widths <- stats::qnorm(0.975) * with_senior[, "Std. Error"]
  model_terms <- tibble::tibble(
    term = rownames(with_senior),
    odds_ratio = exp(with_senior[, "Estimate"]),
    conf_low = exp(with_senior[, "Estimate"] - half_widths),
    conf_high = exp(with_senior[, "Estimate"] + half_widths),
    p_value = with_senior[, "Pr(>|z|)"],
    odds_ratio_without = unname(
      exp(stats::coef(fit_terms(predictors)))[rownames(with_senior)]),
    n_abstracts = nrow(known)) |>
    dplyr::filter(term != "(Intercept)")
  say_senior_author(
    verbose, "output: %.1f%% to %.1f%%, odds ratio %.2f for twice the papers",
    chances$chance_pct[1], chances$chance_pct[nrow(chances)],
    checks$odds_ratio[1])
  list(chances = chances, checks = checks, model = model_terms)
}

#' @title Write the Results Sentence on the Senior Author
#'
#' @description
#' Says what the chance was without and with experience. When a check does not
#' support it, a second sentence names that check.
#'
#' @param chances Data frame from \code{estimate_senior_author_effect()$chances}.
#' @param checks Data frame from \code{estimate_senior_author_effect()$checks}.
#' @param alpha Numeric scalar. A p value below it is called clear. Defaults to
#'   \code{0.05}.
#' @param verbose Logical scalar. Print the sentence to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return Character scalar.
#'
#' @importFrom assertthat assert_that has_name is.flag is.number
#' @importFrom dplyr filter
#'
#' @examples
#' groups <- data.frame(
#'   experience = c("None", "1 to 5", "More than 60"),
#'   chance_pct = c(12, 14, 23))
#' settings <- data.frame(check = c("All talks", "Congresses of 2018 to 2023"),
#'                        p_value = c(0.013, 0.35))
#'
#' # 1. A finding that one check does not support.
#' write_senior_author_sentence(
#'   chances = groups, checks = settings, alpha = 0.05, verbose = FALSE) |>
#'   strwrap(70)
#' #> [1] "Abstracts were published more often when the senior author had more"
#' #> [2] "earlier papers: 12.0% when there were none and 23.0% with more than"
#' #> [3] "60 (p = 0.013). This was not clear in one check: congresses of 2018"
#' #> [4] "to 2023."
#'
#' # 2. A stricter limit: nothing is clear.
#' write_senior_author_sentence(
#'   chances = groups, checks = settings, alpha = 0.01, verbose = FALSE) |>
#'   strwrap(70)
#' #> [1] "We found no clear link between the senior author's earlier papers and"
#' #> [2] "publication (p = 0.013)."
#'
#' # 3. Every check supports it.
#' write_senior_author_sentence(
#'   chances = groups, checks = settings[1, ], alpha = 0.05,
#'   verbose = FALSE) |>
#'   nchar()
#' #> [1] 151
#' @export
write_senior_author_sentence <- function(chances, checks, alpha = 0.05,
                                         verbose = TRUE) {
  assertthat::assert_that(assertthat::has_name(
    chances, c("experience", "chance_pct")))
  assertthat::assert_that(assertthat::has_name(checks, c("check", "p_value")))
  assertthat::assert_that(assertthat::is.number(alpha), alpha > 0, alpha < 1)
  assertthat::assert_that(assertthat::is.flag(verbose))
  p_words <- write_p_value(checks$p_value[1])
  if (checks$p_value[1] >= alpha) {
    sentence <- sprintf(paste("We found no clear link between the senior",
                              "author's earlier papers and publication (%s)."),
                        p_words)
  } else {
    sentence <- sprintf(
      paste("Abstracts were published more often when the senior author had",
            "more earlier papers: %.1f%% when there were none and %.1f%% with",
            "%s (%s)."),
      chances$chance_pct[1], chances$chance_pct[nrow(chances)],
      tolower(chances$experience[nrow(chances)]), p_words)
    unsupported <- dplyr::filter(checks, p_value >= alpha)$check
    if (length(unsupported) > 0) {
      unsupported <- sub("^([A-Z])", "\\L\\1", unsupported, perl = TRUE)
      sentence <- paste0(
        sentence, " This was not clear in ", count_in_words(length(unsupported)),
        " check", if (length(unsupported) > 1) "s", ": ",
        paste(unsupported, collapse = ", and "), ".")
    }
  }
  say_senior_author(verbose, "%s", sentence)
  sentence
}

#' @title Draw the Chance of Publication by the Senior Author's Experience
#'
#' @description
#' The chance of a full paper for five groups of senior authors, by the number of
#' papers they had before the congress, with the number of abstracts in each. The
#' note says how many abstracts are left out, and why.
#'
#' @param chances Data frame from \code{estimate_senior_author_effect()$chances}.
#' @param missing_traits Character scalar. In words, the other characteristics
#'   that are unknown for the abstracts in \code{n_other_missing}. Defaults to
#'   those of the AAGL study.
#' @param verbose Logical scalar. Print what is drawn to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A ggplot object.
#'
#' @importFrom assertthat assert_that has_name is.flag is.string
#' @importFrom dplyr mutate
#' @importFrom ggplot2 aes element_blank element_line geom_linerange geom_point
#' @importFrom ggplot2 geom_text ggplot labs scale_y_continuous theme
#'
#' @examples
#' groups <- data.frame(
#'   experience = c("None", "1 to 5", "6 to 20"), chance_pct = c(12, 14, 23),
#'   conf_low_pct = c(8, 9, 18), conf_high_pct = c(17, 20, 29),
#'   abstracts_in_group = c(179, 157, 221), n_abstracts = 557,
#'   n_evaluated = 600, n_senior_unknown = 30, n_other_missing = 13)
#'
#' # 1. An ordinary ggplot object.
#' figure <- draw_senior_author_figure(
#'   chances = groups, missing_traits = "first author's gender",
#'   verbose = FALSE)
#' inherits(figure, "ggplot")
#' #> [1] TRUE
#'
#' # 2. The groups stay in their order, with their size below.
#' levels(draw_senior_author_figure(
#'   chances = groups, missing_traits = "first author's gender",
#'   verbose = FALSE)$data$axis_label)
#' #> [1] "None\n(179)"    "1 to 5\n(157)"  "6 to 20\n(221)"
#'
#' # 3. The note under the figure says who is left out.
#' draw_senior_author_figure(
#'   chances = groups, missing_traits = "first author's gender",
#'   verbose = FALSE)$labels$caption |>
#'   substr(106, 160)
#' #> [1] "unknown, and 13 whose first author's gender is unknown."
#' @export
draw_senior_author_figure <- function(
    chances, missing_traits = "first author's gender or affiliation",
    verbose = TRUE) {
  assertthat::assert_that(is.data.frame(chances))
  assertthat::assert_that(assertthat::has_name(
    chances, c("experience", "chance_pct", "conf_low_pct", "conf_high_pct",
               "abstracts_in_group", "n_abstracts", "n_evaluated",
               "n_senior_unknown", "n_other_missing")))
  assertthat::assert_that(assertthat::is.string(missing_traits),
                          assertthat::is.flag(verbose))
  say_senior_author(verbose, "drawing %d groups", nrow(chances))
  labels_in_order <- sprintf("%s\n(%d)", chances$experience,
                             as.integer(chances$abstracts_in_group))
  drawn_chances <- dplyr::mutate(
    chances, axis_label = factor(labels_in_order, labels_in_order))
  ggplot2::ggplot(drawn_chances, ggplot2::aes(axis_label, chance_pct)) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = conf_low_pct, ymax = conf_high_pct),
      colour = "#0072B2", linewidth = 0.8) +
    ggplot2::geom_point(colour = "#0072B2", size = 3) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", chance_pct)),
                       hjust = -0.45, size = 3.5) +
    ggplot2::scale_y_continuous(
      limits = c(0, max(chances$conf_high_pct) + 2),
      labels = function(percent) paste0(percent, "%")) +
    ggplot2::labs(
      title = paste("Chance that an abstract became a full paper, by the",
                    "senior\nauthor's experience"),
      subtitle = paste0(
        "Each dot is the chance for that group, with the other characteristics ",
        "held equal.\nThe line is the 95% confidence interval. The senior ",
        "author is the last one named."),
      x = paste0("Papers the senior author had in PubMed before the congress\n",
                 "(number of abstracts in brackets)"),
      y = "Chance of becoming a full paper",
      caption = sprintf(
        paste0("%s of %s talks at the AAGL congress, 2012 to 2023. Left out: %d ",
               "whose senior author's earlier papers are\nunknown, and %d whose ",
               "%s is unknown."),
        format(chances$n_abstracts[1], big.mark = ","),
        format(chances$n_evaluated[1], big.mark = ","),
        as.integer(chances$n_senior_unknown[1]),
        as.integer(chances$n_other_missing[1]), missing_traits)) +
    journal_look() +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "grey92",
                                                 linewidth = 0.3),
      axis.line.y = ggplot2::element_line(colour = "black", linewidth = 0.4))
}
