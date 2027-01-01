# generate_decisions_pending.R - write the list of open decisions
#
# Some tests in this repository fail on purpose. Each marks a question that
# belongs to the author rather than a defect in the code, and every one already
# carries a reason and the decision it waits on. The problem was distribution:
# that information existed only inside a YAML file read by CI, so the person who
# actually has to make the calls had no single page to work from.
#
# The document is GENERATED rather than written, because a hand-written copy
# would drift the moment an entry was added or resolved, and a stale list of
# open decisions is worse than none: it invites someone to answer a question
# that has already been settled.
# tests/testthat/test-decisions_pending_current.R fails if the committed file
# and the manifest disagree.
#
# Reads:  tests/expected_failures.yaml
# Writes: docs/DECISIONS_PENDING.md
# Needs:  nothing else
# Run:    Rscript R/generate_decisions_pending.R

suppressPackageStartupMessages({
  library(yaml)
  library(here)
})

# Folded YAML scalars arrive with hard newlines from the source wrapping. Those
# are an artifact of how the file is typed, not of the sentence, so reflow to
# single-spaced prose and let Markdown wrap it.
#' Put a wrapped YAML text on one line. NULL and NA become ""
#' @param x One text, NULL or NA.
#' @return One string, with every run of spaces and line breaks as one space.
#' @noRd
unwrap <- function(x) {
  if (is.null(x) || is.na(x)) return("")
  trimws(gsub("\\s+", " ", x))
}

#' Link that GitHub gives to a heading
#' @param heading Text of the heading, without the number signs.
#' @return The link, without the leading number sign.
#' @noRd
heading_link <- function(heading) {
  gsub(" ", "-", gsub("[^[:alnum:] _-]", "", tolower(heading)))
}

#' Lines of docs/DECISIONS_PENDING.md, built from the failure manifest
#'
#' Kept apart from writing the file, so a test can compare the two.
#' @param manifest_path Path of `tests/expected_failures.yaml`.
#' @return The whole page as one string that ends in a line break.
#' @noRd
build_decisions_markdown <- function(manifest_path = here::here("tests", "expected_failures.yaml")) {
  entries <- yaml::yaml.load_file(manifest_path)$expected_failures

  # Questions for the author first, then by the file the test lives in.
  waits_on_order <- c("a ruling", "a new search", "a repair")
  waits_on <- vapply(entries, \(e) unwrap(e$waits_on), character(1))
  entries <- entries[order(match(waits_on, waits_on_order),
                           vapply(entries, \(e) e$file, character(1)))]
  waits_on <- vapply(entries, \(e) unwrap(e$waits_on), character(1))
  n_ruling <- sum(waits_on == "a ruling")

  overview <- vapply(seq_along(entries), \(i) sprintf(
    "| [%d](#%s) | %s | %s |", i,
    heading_link(sprintf("%d. %s", i, unwrap(entries[[i]]$question))),
    unwrap(entries[[i]]$question), waits_on[i]), character(1))

  out <- c(
    "<!-- GENERATED FILE. Do not edit by hand.",
    "     Source: tests/expected_failures.yaml",
    "     Regenerate: Rscript R/generate_decisions_pending.R -->",
    "",
    "# Decisions pending",
    "",
    sprintf(paste("**%d questions are open, and %d of them wait for a ruling by the",
                  "author.** None of them is hidden: this repository keeps %d tests",
                  "failing on purpose, one for each question, so that it cannot be",
                  "forgotten."),
            length(entries), n_ruling, length(entries)),
    "",
    "| | Question | Waits on |",
    "|---|---|---|",
    overview,
    "",
    paste("**A ruling** is a decision about the study.",
          "**A new search** would bring new candidate papers, which then have to be",
          "scored and reviewed.",
          "**A repair** is work on the code or the data that changes no result."),
    "",
    paste("Not on this list, because no test stands for them: a look through",
          "2012 to 2017 for videos that nobody has marked ([F27](FAILURE_MODES.md)), a check by hand",
          "of the gold standard ([F26](FAILURE_MODES.md)), and the matches that wait for a",
          "reviewer ([F20](FAILURE_MODES.md),",
          "[pending_adjudications.csv](pending_adjudications.csv))."),
    "",
    "## How to settle one",
    "",
    paste("1. Decide the question, and make the change or write down why things stay",
          "as they are."),
    "2. Take the entry out of `tests/expected_failures.yaml`, and adapt the test if needed.",
    "3. Run `Rscript R/generate_decisions_pending.R`, which makes this page again.",
    "",
    paste("The checks stay green while exactly these tests fail. When one starts to",
          "pass, they turn red until its entry is gone."),
    ""
  )

  for (i in seq_along(entries)) {
    e <- entries[[i]]
    out <- c(out,
      sprintf("## %d. %s", i, unwrap(e$question)),
      "",
      sprintf("**What is known.** %s", unwrap(e$reason)),
      "",
      sprintf("**To decide.** %s", unwrap(e$decision_needed)),
      "",
      sprintf("**The test.** \"%s\" in `tests/testthat/%s`. More in %s.",
              unwrap(e$test), e$file, unwrap(e$documented_in)),
      ""
    )
  }
  paste0(paste(out, collapse = "\n"), "\n")
}

if (identical(environment(), globalenv()) && !interactive()) {
  p <- here::here("docs", "DECISIONS_PENDING.md")
  # cat(), not writeLines(): the string already ends in a newline, and
  # writeLines would append a second one, so the file would never match what
  # the currency test regenerates.
  cat(build_decisions_markdown(), file = p)
  cat("wrote", p, "\n")
}
