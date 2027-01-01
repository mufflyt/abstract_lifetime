# Which searches found the published papers, and the UpSet chart of it.

library(testthat)

source(here::here("R", "utils_source_chart.R"))
source(here::here("R", "utils_saved_inputs.R"))

test_that("a paper counts only for its own abstract, by number or by DOI", {
  papers <- data.frame(abstract_id = c("A1", "A2", "A3"),
                       pmid = c("101", "102", "103"),
                       doi = c("10.1/a", NA, "10.1/c"))
  found <- find_paper_sources(papers, list(
    "By number" = data.frame(abstract_id = c("A1", "A1", "A2", "A3"),
                             pmid = c("101", "101", "101", "103")),
    "By DOI" = data.frame(abstract_id = c("A1", "A2", "A3"),
                          doi = c("https://doi.org/10.1/A", NA, "10.1/a")),
    "By both" = data.frame(abstract_id = "A2", pmid = "102", doi = NA)),
    verbose = FALSE)
  # A2 was offered the paper of A1, and a missing DOI matches nothing.
  expect_identical(found$`By number`, c(TRUE, FALSE, TRUE))
  expect_identical(found$`By DOI`, c(TRUE, FALSE, FALSE))
  expect_identical(found$`By both`, c(FALSE, TRUE, FALSE))
  expect_identical(nrow(found), 3L)
})

test_that("a paper that no search explains stops the chart", {
  papers <- data.frame(abstract_id = "A1", pmid = "101", doi = NA)
  expect_error(find_paper_sources(papers, list(
    PubMed = data.frame(abstract_id = "A1", pmid = "7")), verbose = FALSE), "A1")
})

test_that("every paper is in exactly one combination", {
  set.seed(1)
  found <- as.data.frame(matrix(stats::runif(400) > 0.4, ncol = 4))
  found <- found[rowSums(found) > 0, ]
  combinations <- count_source_combinations(found, names(found))
  expect_identical(sum(combinations$n_papers), nrow(found))
  expect_false(anyDuplicated(combinations$combination) > 0)
  expect_false(is.unsorted(rev(combinations$n_papers)))
  # The totals per search follow from the combinations.
  total_v1 <- sum(combinations$n_papers[grepl("V1", combinations$combination)])
  expect_identical(total_v1, sum(found$V1))
})

test_that("the chart is drawn for one search, and for one combination", {
  found <- data.frame(PubMed = c(TRUE, TRUE), CrossRef = c(FALSE, FALSE))
  chart <- draw_source_chart(
    found, c(PubMed = "all", CrossRef = "some"), "PubMed", verbose = FALSE)
  expect_silent(ggplot2::ggplot_build(chart))
  expect_match(chart$labels$subtitle, "The other sources added 0", fixed = TRUE)
})

test_that("a search that gets no answer is not saved as 'not found'", {
  papers <- data.frame(abstract_id = "A1", pmid = "101")
  searches <- data.frame(abstract_id = "A1", strategy = "title", query = "x")
  expect_error(repeat_saved_searches(papers, searches, verbose = FALSE,
                                     ask_pubmed = function(query) stop("down")),
               "down")
})

test_that("the saved chart table agrees with the cohort", {
  cohort <- readr::read_csv(
    here::here("output", "final_analytical_dataset.csv"), show_col_types = FALSE)
  paper_sources <- readr::read_csv(
    here::here("output", "publication_sources.csv"), show_col_types = FALSE)
  combinations <- readr::read_csv(
    here::here("output", "publication_source_combinations.csv"),
    show_col_types = FALSE)
  published <- dplyr::filter(cohort, final_published)
  expect_setequal(paste(paper_sources$abstract_id, paper_sources$pmid),
                  paste(published$abstract_id, published$final_pmid))
  expect_identical(sum(combinations$n_papers), as.numeric(nrow(published)))

  # Aim 4 counts the same searches one by one, so none can exceed PubMed's total.
  yields <- readr::read_csv(
    here::here("output", "aim4_strategy_performance.csv"), show_col_types = FALSE)
  pubmed_yields <- yields$n_found_correct[yields$source == "PubMed"]
  expect_lte(max(pubmed_yields), sum(paper_sources$PubMed))
})
