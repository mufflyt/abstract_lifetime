# test-docs_drift.R — Documentation drift detection.
#
# The documentation in docs/ states numbers, dimensions and vocabularies that
# are derived from the analytical outputs. These tests fail when the data moves
# and the documentation does not, or vice versa.
#
# One assertion below (per-congress capture, F1) pins a KNOWN DEFECT at its
# current magnitude rather than asserting the correct invariant. That is
# deliberate: an assertion of the correct invariant would fail today and be
# muted, whereas a pinned value keeps the defect visible and forces
# docs/FAILURE_MODES.md to be updated when it is fixed. See docs/VALIDATION.md
# section 4.
#
# The candidate-pool assertion was pinned the same way until 2026-09-03, when
# scripts/rebuild_candidate_pool.R fixed F2; it now asserts the true invariant.

suppressPackageStartupMessages({
  library(testthat)
  library(readr)
  library(dplyr)
})

skip_if_no_file <- function(path) {
  skip_if_not(file.exists(path), paste("missing:", path))
}

docs_dir <- here::here("docs")
fad_path <- here::here("output", "final_analytical_dataset.csv")

# --- Documented paths resolve ------------------------------------------------

test_that("every script path in the pipeline manifest exists", {
  manifest_path <- file.path(docs_dir, "pipeline_manifest.yml")
  skip_if_no_file(manifest_path)
  skip_if_not_installed("yaml")

  manifest <- yaml::yaml.load_file(manifest_path)
  scripts <- vapply(manifest$stages, function(s) s$script %||% NA_character_,
                    character(1))
  scripts <- scripts[!is.na(scripts)]

  missing <- scripts[!file.exists(here::here(scripts))]
  expect_equal(missing, character(0),
               info = "pipeline_manifest.yml names scripts that do not exist")
})

test_that("every file marked authoritative in the inventory exists", {
  inv_path <- file.path(docs_dir, "data_inventory.csv")
  skip_if_no_file(inv_path)

  inv <- read_csv(inv_path, show_col_types = FALSE)
  auth <- inv |> dplyr::filter(authoritative == "yes")

  # Gitignored artefacts are absent from a fresh checkout, so only require the
  # files the inventory itself records as git-tracked.
  auth_tracked <- auth |> dplyr::filter(tracked == "yes")
  missing <- auth_tracked$path[!file.exists(here::here(auth_tracked$path))]

  expect_equal(missing, character(0),
               info = "docs/data_inventory.csv marks missing files authoritative")
})

# --- Dataset shape and vocabulary --------------------------------------------

test_that("the final analytical dataset has the documented dimensions", {
  skip_if_no_file(fad_path)
  fad <- read_csv(fad_path, show_col_types = FALSE)

  # Documented in docs/DATA_DICTIONARY.md and docs/COHORT_ASSEMBLY.md.
  expect_equal(nrow(fad), 957L)
  expect_equal(ncol(fad), 93L)
  expect_equal(dplyr::n_distinct(fad$abstract_id), nrow(fad))
})

test_that("classification levels match the documented vocabulary", {
  skip_if_no_file(fad_path)
  fad <- read_csv(fad_path, show_col_types = FALSE)

  documented <- c("definite", "probable", "possible", "no_match",
                  "no_candidates", "excluded")
  expect_setequal(unique(fad$classification), documented)
})

test_that("manual_decision levels match the documented vocabulary", {
  skip_if_no_file(fad_path)
  fad <- read_csv(fad_path, show_col_types = FALSE)

  expect_setequal(unique(na.omit(fad$manual_decision)),
                  c("match", "no_match", "skip"))
})

# --- Data dictionary completeness --------------------------------------------

test_that("no undocumented column appears in the final analytical dataset", {
  skip_if_no_file(fad_path)
  dict_path <- file.path(docs_dir, "data_dictionary.csv")
  skip_if_no_file(dict_path)

  fad <- read_csv(fad_path, show_col_types = FALSE)
  dict <- read_csv(dict_path, show_col_types = FALSE)

  undocumented <- setdiff(names(fad), dict$variable)
  expect_equal(undocumented, character(0),
               info = "add these columns to docs/data_dictionary.csv")
})

test_that("no documented column has disappeared from the dataset", {
  skip_if_no_file(fad_path)
  dict_path <- file.path(docs_dir, "data_dictionary.csv")
  skip_if_no_file(dict_path)

  fad <- read_csv(fad_path, show_col_types = FALSE)
  dict <- read_csv(dict_path, show_col_types = FALSE)

  vanished <- setdiff(dict$variable, names(fad))
  expect_equal(vanished, character(0),
               info = "remove these from docs/data_dictionary.csv or restore them")
})

test_that("every fitted model term is documented in the data dictionary", {
  dict_path <- file.path(docs_dir, "data_dictionary.csv")
  cox_path <- here::here("data", "processed", "cox_model.rds")
  logit_path <- here::here("data", "processed", "logistic_model.rds")
  skip_if_no_file(dict_path)
  skip_if_no_file(cox_path)
  skip_if_no_file(logit_path)

  dict <- read_csv(dict_path, show_col_types = FALSE)

  model_vars <- unique(c(
    all.vars(formula(readRDS(cox_path))),
    all.vars(formula(readRDS(logit_path)))
  ))
  # Derived-in-model terms have no column of their own.
  model_vars <- setdiff(model_vars, c("Surv", "time", "event",
                                      "published_int", "log_sample_size"))

  undocumented <- setdiff(model_vars, dict$variable)
  expect_equal(undocumented, character(0),
               info = "an analysis variable is missing from the data dictionary")
})

# --- Headline numbers ---------------------------------------------------------

test_that("the documented numerator and denominator agree with the dataset", {
  skip_if_no_file(fad_path)
  fad <- read_csv(fad_path, show_col_types = FALSE)

  n_cohort    <- nrow(fad)
  n_pending   <- sum(is.na(fad$final_published))
  n_evaluated <- n_cohort - n_pending
  n_published <- sum(fad$final_published, na.rm = TRUE)

  # Documented across docs/COHORT_ASSEMBLY.md, RESULTS_PROVENANCE.md and README.
  expect_equal(n_cohort, 957L)
  expect_equal(n_pending, 24L)
  expect_equal(n_evaluated, 933L)
  expect_equal(n_published, 179L)
  expect_equal(round(n_published / n_evaluated * 100, 1), 19.2)
})

test_that("aim1_publication_rate.csv agrees with the dataset it summarises", {
  skip_if_no_file(fad_path)
  aim1_path <- here::here("output", "aim1_publication_rate.csv")
  skip_if_no_file(aim1_path)

  fad  <- read_csv(fad_path, show_col_types = FALSE)
  aim1 <- read_csv(aim1_path, show_col_types = FALSE)
  val  <- function(m) aim1$value[aim1$metric == m]

  expect_equal(val("total_abstracts"), nrow(fad))
  expect_equal(val("pending_review"), sum(is.na(fad$final_published)))
  expect_equal(val("n_evaluated"), nrow(fad) - sum(is.na(fad$final_published)))
  expect_equal(val("published"), sum(fad$final_published, na.rm = TRUE))
  expect_equal(val("publication_rate"),
               round(val("published") / val("n_evaluated") * 100, 1))
})

test_that("the README headline agrees with the generated result", {
  readme_path <- here::here("README.md")
  skip_if_no_file(readme_path)
  skip_if_no_file(fad_path)

  fad <- read_csv(fad_path, show_col_types = FALSE)
  n_pending   <- sum(is.na(fad$final_published))
  n_evaluated <- nrow(fad) - n_pending
  n_published <- sum(fad$final_published, na.rm = TRUE)
  rate <- round(n_published / n_evaluated * 100, 1)

  readme <- paste(readLines(readme_path, warn = FALSE), collapse = "\n")

  expect_true(grepl(sprintf("\\*\\*%s%%\\*\\*", format(rate, nsmall = 1)),
                    readme),
              info = "README headline rate does not match the generated rate")
  expect_true(grepl(format(n_published, big.mark = ","), readme, fixed = TRUE),
              info = "README does not state the current numerator")
  expect_true(grepl(format(n_evaluated, big.mark = ","), readme, fixed = TRUE),
              info = "README does not state the current denominator")
  expect_true(grepl(format(nrow(fad), big.mark = ","), readme, fixed = TRUE),
              info = "README does not state the current cohort size")
  expect_true(grepl(paste0("\\b", n_pending, "\\b"), readme),
              info = "README does not state the current unresolved count")
})

# --- Duplicated logic must not diverge ---------------------------------------

test_that("the inline decision logic in 07 and 08 still agrees with utils_decisions", {
  awm_path <- here::here("output", "abstracts_with_matches.csv")
  dec_path <- here::here("output", "manual_review_decisions.csv")
  skip_if_no_file(awm_path)
  skip_if_no_file(dec_path)

  source(here::here("R", "utils_decisions.R"), local = TRUE)

  res <- read_csv(awm_path, show_col_types = FALSE)
  dec <- read_csv(dec_path, show_col_types = FALSE)

  canonical <- assign_final_published(res, dedup_decisions_for_analysis(dec))

  # The dedup that R/07_make_tables.R and R/08_make_figures.R inline: latest
  # timestamp per abstract, with no human-over-AUTO precedence rule.
  inline_dedup <- dec |>
    dplyr::filter(!is.na(reviewer)) |>
    dplyr::group_by(abstract_id) |>
    dplyr::arrange(dplyr::desc(review_timestamp), .by_group = TRUE) |>
    dplyr::slice(1) |>
    dplyr::ungroup()

  inline <- res |>
    dplyr::left_join(dplyr::select(inline_dedup, abstract_id, manual_decision,
                                   reviewer),
                     by = "abstract_id") |>
    dplyr::mutate(final_published = dplyr::case_when(
      # Both PI decisions of 2026-09-05 are branches here. A reference
      # implementation without them would assert the absence of the rules.
      !is.na(months_to_pub) & months_to_pub < 0 ~ FALSE,
      manual_decision == "no_match" & !is.na(reviewer) & reviewer != "AUTO" ~ FALSE,
      classification == "definite" ~ TRUE,
      manual_decision == "match" ~ TRUE,
      manual_decision == "no_match" ~ FALSE,
      classification %in% c("no_match", "no_candidates", "excluded") ~ FALSE,
      TRUE ~ NA
    ))

  expect_identical(canonical$final_published, inline$final_published,
                   info = paste("R/07_make_tables.R and R/08_make_figures.R have",
                                "diverged from R/utils_decisions.R; see",
                                "docs/FAILURE_MODES.md F9"))
})

test_that("07 and 08 adopt the outcome the analysis settled", {
  # Recomputing the cascade is no longer sufficient for them to agree with 06.
  # 06 refreshes months_to_pub against the credited PMID before applying the
  # pre-congress exclusion; 07 and 08 do not, so two abstracts would be
  # unpublished in the analysis and published in the tables. Both must adopt
  # the settled outcome. See appendix A19.3.
  for (f in c("R/07_make_tables.R", "R/08_make_figures.R")) {
    p <- here::here(f)
    skip_if_not(file.exists(p))
    txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
    expect_true(
      grepl("adopt_analysis_outcome(", txt, fixed = TRUE),
      label = paste(f, "does not call adopt_analysis_outcome(), so it can",
                    "disagree with R/06_analyze_results.R about which abstracts",
                    "are published"))
  }
})

# --- Pinned known defects (see docs/FAILURE_MODES.md) -------------------------

test_that("F2 (FIXED 2026-09-03): the candidate pool covers every scored pair", {
  sc_path <- here::here("data", "processed", "match_scores.csv")
  skip_if_no_file(sc_path)
  cand <- candidate_pool()
  skip_if(is.null(cand), "neither the candidate pool nor its committed index is available")

  sc <- read_csv(sc_path, show_col_types = FALSE) |>
    dplyr::mutate(best_pmid = as.character(best_pmid))

  unresolvable <- sc |>
    dplyr::filter(!is.na(best_pmid)) |>
    dplyr::anti_join(dplyr::distinct(dplyr::select(cand, abstract_id, pmid)),
                     by = c("abstract_id", "best_pmid" = "pmid"))

  # Was 283. scripts/rebuild_candidate_pool.R refetched the metadata that
  # R/03b_search_crossref.R had overwritten, and the pool now covers every
  # scored pair plus every reviewer-supplied PMID. The invariant is asserted
  # directly rather than pinned, because it is now true.
  expect_equal(nrow(unresolvable), 0L,
               info = paste("R/03b rewrote the pool after 04 scored it.",
                            "Run scripts/rebuild_candidate_pool.R"))
})

test_that("PINNED DEFECT F1: per-congress capture is still ceilinged near 100", {
  parsed_path <- here::here("data", "processed", "abstracts_parsed_web.csv")
  skip_if_no_file(parsed_path)

  parsed <- read_csv(parsed_path, show_col_types = FALSE)
  per_year <- parsed |> dplyr::count(congress_year, name = "n")

  # Every congress captured 93-100 listing items against 392-852 supplement
  # items deposited in Crossref. See docs/COHORT_ASSEMBLY.md section 5.
  expect_true(all(per_year$n <= 100L),
              info = "a congress now exceeds the 100-item listing ceiling")
  expect_equal(nrow(parsed), 1154L,
               info = paste("the parsed row count changed. If the supplement",
                            "listing has been re-ingested, update",
                            "docs/COHORT_ASSEMBLY.md and docs/FAILURE_MODES.md F1."))
})

# --- The documents agree with each other --------------------------------------
#
# Added 2027-01-01. Reading every document in one go found the README naming
# sections A1 to A31 when there were 32, a table still calling the dataset 90
# columns wide, and line numbers that pointed at blank lines.

doc_files <- list.files(docs_dir, pattern = "\\.md$", full.names = TRUE)
read_lines_of <- function(path) readLines(path, warn = FALSE, encoding = "UTF-8")
text_of <- function(path) paste(read_lines_of(path), collapse = "\n")
without_code <- function(text) gsub("(?s)```.*?```", "", text, perl = TRUE)

# GitHub's rule for the link of a heading.
heading_link <- function(heading) {
  heading |>
    stringr::str_remove_all("<!--.*?-->") |>
    stringr::str_replace_all("\\[([^\\]]*)\\]\\([^)]*\\)", "\\1") |>
    stringr::str_trim() |>
    stringr::str_to_lower() |>
    stringr::str_remove_all("[^\\p{L}\\p{N} _-]") |>
    stringr::str_replace_all(" ", "-")
}

test_that("the ranges of appendix sections and failure modes are complete", {
  last_section <- max(as.integer(stringr::str_match(
    read_lines_of(file.path(docs_dir, "technical_appendix.Rmd")),
    "^## A(\\d+)\\.")[, 2]), na.rm = TRUE)
  last_failure <- max(as.integer(stringr::str_match(
    read_lines_of(file.path(docs_dir, "FAILURE_MODES.md")),
    "^## F(\\d+) ")[, 2]), na.rm = TRUE)

  for (doc in c(here::here("README.md"), file.path(docs_dir, "LIMITATIONS.md"))) {
    ranges <- stringr::str_match_all(text_of(doc), "([AF])\\d+\\s+to\\s+\\1(\\d+)")[[1]]
    expect_setequal(ranges[, 2], c("A", "F"))
    for (i in seq_len(nrow(ranges))) {
      expect_equal(as.integer(ranges[i, 3]),
                   if (ranges[i, 2] == "A") last_section else last_failure,
                   info = paste(basename(doc), ranges[i, 1]))
    }
  }
})

test_that("the README leads to every document", {
  readme <- text_of(here::here("README.md"))
  listed <- vapply(basename(doc_files), \(name) grepl(
    paste0("docs/", name), readme, fixed = TRUE), logical(1))
  expect_equal(names(listed)[!listed], character(0),
               info = "add these documents to the tables in README.md")
})

test_that("every link between documents leads somewhere", {
  sources <- c(here::here("README.md"), here::here("CONTRIBUTING.md"), doc_files)
  broken <- character(0)
  for (doc in sources) {
    links <- stringr::str_match_all(
      without_code(text_of(doc)), "\\]\\(([^)\\s]+)\\)")[[1]][, 2]
    for (link in grep("^(https?:|mailto:)", links, value = TRUE, invert = TRUE)) {
      path <- sub("#.*$", "", link)
      target <- if (nzchar(path)) file.path(dirname(doc), path) else doc
      if (!file.exists(target)) {
        broken <- c(broken, paste(basename(doc), link))
      } else if (grepl("#", link) && grepl("\\.md$", target)) {
        headings <- stringr::str_match(
          strsplit(without_code(text_of(target)), "\n")[[1]], "^#{1,6}\\s+(.*)$")[, 2]
        if (!sub("^.*#", "", link) %in% heading_link(na.omit(headings))) {
          broken <- c(broken, paste(basename(doc), link))
        }
      }
    }
  }
  expect_equal(unique(broken), character(0))
})

test_that("no document points at a line number", {
  # The code moves and the number does not. Name the function or the test.
  found <- unlist(lapply(c(here::here("README.md"), doc_files), \(doc) {
    hits <- stringr::str_extract_all(
      text_of(doc), "[\\w./-]+\\.(?:R|yml|yaml|Rmd):\\d+")[[1]]
    if (length(hits)) paste(basename(doc), hits)
  }))
  expect_equal(as.character(found), character(0))
})

test_that("the size of the two main tables is the same in every document", {
  sizes <- c("final_analytical_dataset.csv", "abstracts_with_matches.csv")
  for (table_name in sizes) {
    path <- here::here("output", table_name)
    skip_if_no_file(path)
    n_columns <- ncol(read_csv(path, show_col_types = FALSE, n_max = 1))
    for (doc in c("PIPELINE.md", "DATA_INVENTORY.md")) {
      stated <- stringr::str_match_all(
        text_of(file.path(docs_dir, doc)),
        paste0(stringr::str_replace_all(table_name, "\\.", "\\\\."),
               "[^\\n]{0,70}?957 [x\u00d7] (\\d+)"))[[1]][, 2]
      expect_gt(length(stated), 0)
      expect_equal(unique(as.integer(stated)), n_columns,
                   info = paste(doc, table_name))
    }
  }
})

test_that("RESULTS.md shows every figure that git holds", {
  shown <- text_of(file.path(docs_dir, "RESULTS.md"))
  figures <- system2("git", c("-C", shQuote(here::here()), "ls-files",
                              "output/figures"), stdout = TRUE)
  figures <- basename(grep("\\.png$", figures, value = TRUE))
  skip_if(length(figures) == 0, "not a git checkout")
  missing <- figures[!vapply(figures, grepl, logical(1), x = shown, fixed = TRUE)]
  expect_equal(missing, character(0))
})

test_that("every pipeline step is in the diagram or the steps of PIPELINE.md", {
  manifest <- yaml::yaml.load_file(file.path(docs_dir, "pipeline_manifest.yml"))
  scripts <- basename(vapply(manifest$stages, \(stage) stage$script, character(1)))
  pipeline <- text_of(file.path(docs_dir, "PIPELINE.md"))
  missing <- scripts[!vapply(scripts, grepl, logical(1), x = pipeline, fixed = TRUE)]
  expect_equal(unique(missing), character(0))
})

test_that("the numbers of the gold standard finding are still what the documents say", {
  # F26: papers the gold standard misses. It waits for a person. When it is settled,
  # this fails and the documents have to follow.
  fad <- read_csv(fad_path, show_col_types = FALSE)
  missed <- read_csv(here::here("data", "validation", "gold_standard.csv"),
                     show_col_types = FALSE) |>
    filter(!verified_published) |>
    inner_join(filter(fad, classification == "definite", final_published),
               by = "abstract_id")
  failures <- text_of(file.path(docs_dir, "FAILURE_MODES.md"))
  expect_match(failures, paste("for", nrow(missed), "abstracts of the study with the class"),
               fixed = TRUE)
})

test_that("what the videos changed is told with the saved numbers (F27)", {
  flow <- read_csv(here::here("output", "flow_counts.csv"), show_col_types = FALSE)
  fad <- read_csv(fad_path, show_col_types = FALSE)
  # FAILURE_MODES.md tells it as it was that day, the README as it is now.
  that_day <- read_csv(here::here("docs", "results_before_rulings",
                                  "aim1_publication_rate.csv"),
                       show_col_types = FALSE)
  that_day <- stats::setNames(that_day$value, that_day$metric)
  rates <- c(
    paste(that_day[["n_published"]], "of", that_day[["n_evaluated"]]),
    paste(sum(fad$final_published, na.rm = TRUE), "of",
          sum(!is.na(fad$final_published))))
  expect_equal(nrow(read_csv(here::here("data", "saved_inputs",
                                        "video_presentations.csv"),
                             show_col_types = FALSE)), 149L)
  pages <- c(file.path(docs_dir, "FAILURE_MODES.md"), here::here("README.md"))
  for (page in seq_along(pages)) {
    expect_match(text_of(pages[page]), rates[page], fixed = TRUE)
    expect_match(text_of(pages[page]), "149", fixed = TRUE)
  }
})

test_that("RESULTS.md gives the resampling result of every predictor as it is saved", {
  # 2027-01-01: these were typed by hand and were missed when the cohort changed.
  stability <- read_csv(here::here("output", "model_predictor_stability.csv"),
                        show_col_types = FALSE)
  described <- stringr::str_extract(text_of(file.path(docs_dir, "RESULTS.md")),
                                    "!\\[[^\\]]*\\]\\([^)]*figure7_[^)]*\\)")
  for (share in unique(stability$retention_frequency)) {
    expect_match(described, paste(format(share, nsmall = 1), "percent"), fixed = TRUE)
  }
})
