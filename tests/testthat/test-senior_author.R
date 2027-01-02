# test-senior_author.R - does the senior author's experience go with publication?
#
# Experience is counted before the congress. A count of today would hold the
# very paper that the study looks for, and would be higher for that reason alone.

suppressPackageStartupMessages({
  library(testthat); library(here)
})

source(here("R", "utils_senior_author.R"))

# OpenAlex, answering from memory. `author_lists` is keyed by DOI, `papers` by
# author and then by year.
openalex_from <- function(author_lists, papers) {
  function(entity, doi = NULL, author.id = NULL, ...) {
    if (!is.null(doi)) {
      return(lapply(intersect(doi, names(author_lists)), function(one_doi) {
        list(doi = paste0("https://doi.org/", one_doi),
             authorships = lapply(author_lists[[one_doi]], function(one_id) {
               list(author = list(
                 id = if (is.na(one_id)) NULL else
                   paste0("https://openalex.org/", one_id)))
             }))
      }))
    }
    by_year <- papers[[author.id]]
    if (is.null(by_year)) return(NULL)
    data.frame(key = names(by_year), count = unname(by_year))
  }
}

talks <- data.frame(
  abstract_id = c("A1", "A2", "A3", "A4"),
  doi = c("10.1/a", "https://doi.org/10.1/B", "10.1/c", "10.1/d"),
  congress_year = c(2015, 2020, 2015, 2018))
made_up <- openalex_from(
  author_lists = list("10.1/a" = c("A9", "A5"), "10.1/b" = c("A8", "A5"),
                      "10.1/c" = "A7", "10.1/d" = c("A8", NA)),
  papers = list(A5 = c("2014" = 3, "2015" = 10, "2016" = 1, "2021" = 99)))

test_that("only papers from before the year of the congress count", {
  experience <- fetch_senior_author_papers(talks, fetch_works = made_up,
                                           verbose = FALSE)
  expect_equal(experience$abstract_id, talks$abstract_id)
  # The same person, at two congresses. Nothing of the congress year or later.
  expect_equal(experience$papers_before_congress[1:2], c(3L, 14L))
})

test_that("the last author is used, and an author without papers has 0", {
  experience <- fetch_senior_author_papers(talks, fetch_works = made_up,
                                           verbose = FALSE)
  expect_equal(experience$openalex_author_id, c("A5", "A5", "A7", NA))
  expect_equal(experience$papers_before_congress[3], 0L)
})

test_that("an author OpenAlex cannot name is unknown, and not inexperienced", {
  experience <- fetch_senior_author_papers(talks, fetch_works = made_up,
                                           verbose = FALSE)
  expect_true(is.na(experience$papers_before_congress[4]))
})

test_that("each author is asked about once", {
  asked <- character()
  counting <- function(...) {
    asked <<- c(asked, list(...)$author.id)
    made_up(...)
  }
  fetch_senior_author_papers(talks, fetch_works = counting, verbose = FALSE)
  expect_setequal(asked, c("A5", "A7"))
  expect_equal(anyDuplicated(asked), 0L)
})

test_that("a refused request stops, and is not read as no papers", {
  refuse <- function(..., doi = NULL) {
    if (is.null(doi)) stop("HTTP 429") else made_up(..., doi = doi)
  }
  expect_error(fetch_senior_author_papers(talks, fetch_works = refuse,
                                          verbose = FALSE),
               class = "openalex_search_failed")
})

test_that("the groups have no gap and no overlap", {
  groups <- group_senior_experience(c(0, 1, 5, 6, 20, 21, 60, 61, 900, NA))
  expect_equal(as.character(groups),
               c("None", rep(c("1 to 5", "6 to 20", "21 to 60"), each = 2),
                 "More than 60", "More than 60", NA))
})

# 800 made-up talks: the chance rises with experience, and trials do better.
set.seed(4)
study <- data.frame(
  congress_year = rep(2012:2023, length.out = 800),
  is_rct = rep(c(TRUE, FALSE, FALSE, FALSE), 200),
  papers_before_congress = rep(c(0, 3, 12, 40, 150), each = 160))
study$final_published <- stats::runif(800) < stats::plogis(
  -2.5 + 0.35 * log2(1 + study$papers_before_congress) + 0.8 * study$is_rct)

test_that("the effect is found, per group and in every check", {
  effect <- estimate_senior_author_effect(study, "is_rct", verbose = FALSE)
  expect_named(effect, c("chances", "checks", "model"))
  expect_equal(as.character(effect$chances$experience),
               levels(group_senior_experience(0)))
  expect_true(effect$chances$chance_pct[5] > effect$chances$chance_pct[1])
  expect_equal(sum(effect$chances$abstracts_in_group), 800)
  expect_equal(effect$checks$check,
               c("All talks", "A level for each congress",
                 "Only senior authors with earlier papers",
                 "Congresses of 2012 to 2017", "Congresses of 2018 to 2023"))
  expect_true(all(effect$checks$odds_ratio > 1))
  expect_lt(effect$checks$p_value[1], 0.001)
  expect_equal(effect$checks$n_abstracts[4:5], c(402, 398))
})

test_that("unknown experience leaves the model, and is not counted as none", {
  with_gaps <- study
  with_gaps$papers_before_congress[1:50] <- NA
  effect <- estimate_senior_author_effect(with_gaps, "is_rct", verbose = FALSE)
  expect_equal(effect$checks$n_abstracts[1], 750)
  expect_equal(effect$chances$abstracts_in_group[1], 110)
})

test_that("every talk that is left out has its reason in the note", {
  # 2027-01-02: the note blamed the senior author for talks that were left out
  # because the first author's gender or affiliation was missing.
  with_gaps <- study
  with_gaps$papers_before_congress[1:50] <- NA
  with_gaps$is_rct[41:70] <- NA
  chances <- estimate_senior_author_effect(with_gaps, "is_rct",
                                           verbose = FALSE)$chances
  expect_equal(chances$n_evaluated[1], 800)
  expect_equal(chances$n_senior_unknown[1], 50)
  expect_equal(chances$n_other_missing[1], 20)
  expect_equal(chances$n_abstracts[1] + 50 + 20, 800)
  note <- draw_senior_author_figure(
    chances, missing_traits = "study design", verbose = FALSE)$labels$caption
  expect_match(note, "730 of 800 talks", fixed = TRUE)
  expect_match(note, "50 whose senior author's earlier papers are", fixed = TRUE)
  expect_match(note, "20 whose study design is unknown", fixed = TRUE)
})

test_that("the sentence says when the finding is not firm", {
  effect <- estimate_senior_author_effect(study, "is_rct", verbose = FALSE)
  firm <- write_senior_author_sentence(effect$chances, effect$checks,
                                       verbose = FALSE)
  expect_match(firm, "published more often when the senior author had more")
  shaky <- effect$checks
  shaky$p_value[c(3, 5)] <- 0.3
  expect_match(write_senior_author_sentence(effect$chances, shaky,
                                            verbose = FALSE),
               "not clear .*only senior authors with earlier papers")
  shaky$p_value[1] <- 0.4
  expect_match(write_senior_author_sentence(effect$chances, shaky,
                                            verbose = FALSE),
               "^We found no clear link")
})

test_that("the figure shows every group with its size", {
  effect <- estimate_senior_author_effect(study, "is_rct", verbose = FALSE)
  figure <- draw_senior_author_figure(effect$chances, verbose = FALSE)
  expect_s3_class(figure, "ggplot")
  expect_equal(nrow(figure$data), 5)
  expect_match(figure$labels$x, "before the congress")
})

test_that("the saved counts cover the study and hold no names", {
  saved <- readr::read_csv(
    here("data", "saved_inputs", "senior_author_papers.csv"),
    show_col_types = FALSE)
  cohort <- readr::read_csv(here("output", "final_analytical_dataset.csv"),
                            show_col_types = FALSE)
  expect_setequal(saved$abstract_id, cohort$abstract_id)
  expect_named(saved, c("abstract_id", "openalex_author_id",
                        "papers_before_congress"))
  expect_equal(is.na(saved$openalex_author_id),
               is.na(saved$papers_before_congress))
  expect_gt(mean(!is.na(saved$papers_before_congress)), 0.9)
})
