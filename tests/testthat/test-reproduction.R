# The comparison that says whether a rerun gave the saved results.

library(testthat)

source(here::here("R", "utils_reproduction.R"))
saved_rates <- data.frame(year = c("2012", "2013"), rate = c("16.2", "18.5"),
                          note = c(NA, "x"))

test_that("rounding passes, and every real change is caught", {
  expect_identical(compare_saved_table(saved_rates, saved_rates)$verdict, "same")
  rounding <- transform(saved_rates, rate = c("16.2000000001", "18.50"))
  expect_identical(compare_saved_table(saved_rates, rounding)$verdict, "same")

  changes <- list(
    number = transform(saved_rates, rate = c("16.4", "18.5")),
    text = transform(saved_rates, note = c(NA, "y")),
    gained_value = transform(saved_rates, note = c("z", "x")),
    lost_value = transform(saved_rates, note = c(NA, NA_character_)),
    row_order = saved_rates[2:1, ],
    fewer_rows = saved_rates[1, ],
    column_order = saved_rates[, c("rate", "year", "note")])
  for (change in names(changes)) {
    expect_identical(compare_saved_table(saved_rates, changes[[change]])$verdict,
                     "different", info = change)
  }
})

test_that("172 in place of 170 is reported with its place", {
  comparison <- compare_saved_table(
    data.frame(metric = "published", value = "170"),
    data.frame(metric = "published", value = "172"))
  expect_identical(comparison$first_difference,
                   "row 1, column value: saved 170, now 172")
  expect_identical(comparison$n_cells_different, 1L)
})

test_that("a file that the rerun did not write is not called the same", {
  folders <- file.path(tempdir(), c("saved_results", "rebuilt_results"))
  purrr::walk(folders, dir.create, showWarnings = FALSE)
  writeLines("same words", file.path(folders[1], "note.txt"))
  writeLines("same words", file.path(folders[2], "note.txt"))
  writeLines("a\n1", file.path(folders[1], "only_saved.csv"))
  comparison <- compare_result_folders(c("note.txt", "only_saved.csv"),
                                       folders[1], folders[2], verbose = FALSE)
  expect_identical(comparison$verdict, c("same", "missing"))
  expect_match(comparison$first_difference[2], "the rerun")
  unlink(folders, recursive = TRUE)
})

test_that("a wider tolerance applies to its own file only", {
  folders <- file.path(tempdir(), c("saved_models", "rebuilt_models"))
  purrr::walk(folders, dir.create, showWarnings = FALSE)
  for (file_name in c("iterative.csv", "exact.csv")) {
    writeLines("odds_ratio\n2.77267", file.path(folders[1], file_name))
    writeLines("odds_ratio\n2.77295", file.path(folders[2], file_name))
  }
  comparison <- compare_result_folders(
    c("iterative.csv", "exact.csv"), folders[1], folders[2],
    tolerance = c(1e-3, 1e-6), verbose = FALSE)
  expect_identical(comparison$verdict, c("same", "different"))
  # A change that matters is still caught in the iterative model.
  writeLines("odds_ratio\n2.78", file.path(folders[2], "iterative.csv"))
  expect_identical(
    compare_result_folders("iterative.csv", folders[1], folders[2],
                           tolerance = 1e-3, verbose = FALSE)$verdict,
    "different")
  unlink(folders, recursive = TRUE)
})

test_that("reproduce.R compares every table that it rebuilds", {
  reproduce_code <- readLines(here::here("reproduce.R"), warn = FALSE)
  manifest <- yaml::yaml.load_file(here::here("docs", "pipeline_manifest.yml"))
  rebuilt_scripts <- stringr::str_match(
    reproduce_code, '"((R|scripts)/[^"]+\\.R)"')[, 2]
  rebuilt_scripts <- rebuilt_scripts[!is.na(rebuilt_scripts)]
  rebuilt_stages <- purrr::keep(manifest$stages,
                                \(one) one$script %in% rebuilt_scripts)
  expect_gt(length(rebuilt_stages), 9)
  # The step that writes nothing to compare would be a silent gap.
  expect_true(all(lengths(purrr::map(rebuilt_stages, "outputs")) > 0))
})
