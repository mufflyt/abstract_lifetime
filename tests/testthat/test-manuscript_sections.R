# The manuscript has every section a journal asks for, its references are real
# entries, and claims that turned out to be wrong do not come back.
manuscript_lines <- readLines(here::here("docs", "abstract_results_section.Rmd"),
                              warn = FALSE)
manuscript_text <- paste(manuscript_lines, collapse = "\n")
reference_text <- paste(readLines(here::here("docs", "references.bib"),
                                  warn = FALSE), collapse = "\n")
all_matches <- function(text, pattern) {
  unique(stringr::str_match_all(text, pattern)[[1]][, 2])
}

test_that("the manuscript has all its sections, in the usual order", {
  headings <- sub("^## ", "", grep("^## ", manuscript_lines, value = TRUE))
  expect_equal(headings, c("Abstract", "Introduction", "Materials and Methods",
                           "Results", "Discussion", "Limitations", "Conclusion",
                           "References"))
})

test_that("every citation has an entry, and every entry is cited", {
  cited <- all_matches(manuscript_text, "@([a-z]+[0-9]{4})")
  listed <- all_matches(reference_text, "@article\\{([a-z]+[0-9]{4}),")
  expect_gt(length(listed), 5)
  expect_setequal(cited, listed)
})

test_that("every reference can be looked up", {
  entries <- strsplit(reference_text, "@article", fixed = TRUE)[[1]][-1]
  expect_true(all(grepl("doi = \\{10\\.", entries)))
  expect_true(all(grepl("PMID: [0-9]{8}", entries)))
})

test_that("claims that did not hold stay out of the manuscript", {
  # 2027-01-01. An earlier study had counted AAGL's 2018 talks; a computer made
  # the list of 50; the data name the first authors.
  for (claim in c("no prior study", "gold standard", "manually curated",
                  "novel strategy", "deidentified", "validated regex")) {
    expect_false(grepl(claim, manuscript_text, ignore.case = TRUE), label = claim)
  }
})
