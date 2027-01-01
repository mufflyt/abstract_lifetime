# utils_reproduction.R - does a rerun give the saved results?

#' Is this the same value, up to a small relative difference?
#' @param saved_value,rebuilt_value Character vectors of equal length, as read
#'   from the files.
#' @param tolerance Largest relative difference that counts as equal.
#' @return A logical vector.
#' @noRd
same_value <- function(saved_value, rebuilt_value, tolerance) {
  same_text <- (is.na(saved_value) & is.na(rebuilt_value)) |
    (!is.na(saved_value) & !is.na(rebuilt_value) & saved_value == rebuilt_value)
  saved_number <- suppressWarnings(as.numeric(saved_value))
  rebuilt_number <- suppressWarnings(as.numeric(rebuilt_value))
  both_numbers <- !is.na(saved_number) & !is.na(rebuilt_number)
  close_number <- both_numbers &
    abs(saved_number - rebuilt_number) <=
      tolerance * pmax(1, abs(saved_number), na.rm = TRUE)
  same_text | close_number
}

#' @title Compare a Saved Table With a Rebuilt One
#'
#' @description
#' Compares two tables cell by cell, in order. Numbers may differ by a small
#' relative amount, because computers round differently. Everything else has to
#' be identical.
#'
#' @param saved_table Data frame. The result that is in the repository.
#' @param rebuilt_table Data frame. The result of the rerun.
#' @param tolerance Numeric scalar. Largest difference between two numbers that
#'   counts as equal, relative to the saved number, or absolute for numbers
#'   below 1. Defaults to \code{1e-6}.
#'
#' @return A tibble with one row: \code{verdict} (\code{"same"} or
#'   \code{"different"}), \code{n_cells_different} and
#'   \code{first_difference}, a sentence that says where the first difference is.
#'
#' @importFrom assertthat assert_that is.number
#' @importFrom purrr map2
#' @importFrom tibble tibble
#'
#' @examples
#' saved <- data.frame(term = c("trial", "authors"), ratio = c(2.09, 1.044))
#'
#' # 1. The same table.
#' compare_saved_table(saved_table = saved, rebuilt_table = saved,
#'                     tolerance = 1e-6)$verdict
#' #> [1] "same"
#'
#' # 2. A difference in the ninth digit is rounding, one in the second is not.
#' rounding <- transform(saved, ratio = ratio + 1e-9)
#' compare_saved_table(saved_table = saved, rebuilt_table = rounding,
#'                     tolerance = 1e-6)$verdict
#' #> [1] "same"
#'
#' # 3. What a real difference looks like.
#' changed <- transform(saved, ratio = c(1.99, 1.044))
#' compare_saved_table(saved_table = saved, rebuilt_table = changed,
#'                     tolerance = 1e-6)$first_difference
#' #> [1] "row 1, column ratio: saved 2.09, now 1.99"
#' @export
compare_saved_table <- function(saved_table, rebuilt_table, tolerance = 1e-6) {
  assertthat::assert_that(is.data.frame(saved_table))
  assertthat::assert_that(is.data.frame(rebuilt_table))
  assertthat::assert_that(assertthat::is.number(tolerance), tolerance >= 0)
  one_verdict <- function(verdict, n_cells_different, first_difference) {
    tibble::tibble(verdict = verdict, n_cells_different = n_cells_different,
                   first_difference = first_difference)
  }
  if (!identical(names(saved_table), names(rebuilt_table))) {
    return(one_verdict("different", NA_integer_, "the columns differ"))
  }
  if (nrow(saved_table) != nrow(rebuilt_table)) {
    return(one_verdict("different", NA_integer_, sprintf(
      "%d rows saved, %d now", nrow(saved_table), nrow(rebuilt_table))))
  }
  equal_cells <- purrr::map2(
    saved_table, rebuilt_table,
    function(saved_column, rebuilt_column) {
      same_value(as.character(saved_column), as.character(rebuilt_column),
                 tolerance)
    })
  n_different <- sum(!unlist(equal_cells))
  if (n_different == 0) return(one_verdict("same", 0L, NA_character_))
  column <- which(!vapply(equal_cells, all, logical(1)))[1]
  row <- which(!equal_cells[[column]])[1]
  one_verdict("different", n_different, sprintf(
    "row %d, column %s: saved %s, now %s", row, names(saved_table)[column],
    saved_table[[column]][row], rebuilt_table[[column]][row]))
}

#' Read a CSV or text file as a table of text
#' @param file_path Path of the file.
#' @return A tibble. A text file gives one column, `line`.
#' @noRd
read_as_text <- function(file_path) {
  if (grepl("\\.csv$", file_path)) {
    return(readr::read_csv(file_path, show_col_types = FALSE, progress = FALSE,
                           col_types = readr::cols(
                             .default = readr::col_character())))
  }
  tibble::tibble(line = readLines(file_path, warn = FALSE))
}

#' @title Compare a Folder of Rebuilt Results With the Saved Ones
#'
#' @description
#' Reads each file from two folders, compares them with
#' \code{compare_saved_table()} and prints one line per file.
#'
#' @param file_names Character vector. Paths of the CSV and text files to
#'   compare, relative to both folders.
#' @param saved_folder Character scalar. Folder with the saved results.
#' @param rebuilt_folder Character scalar. Folder with the results of the rerun.
#' @param tolerance Numeric vector, one value for all files or one per file. See
#'   \code{compare_saved_table()}. Defaults to \code{1e-6}.
#' @param verbose Logical scalar. Print each verdict to the console. Defaults to
#'   \code{TRUE}.
#'
#' @return A tibble with one row per file: \code{file_name}, \code{verdict}
#'   (\code{"same"}, \code{"different"} or \code{"missing"}),
#'   \code{n_cells_different} and \code{first_difference}.
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @importFrom dplyr bind_cols bind_rows
#' @importFrom purrr map2
#' @importFrom readr col_character cols read_csv
#' @importFrom tibble tibble
#'
#' @examples
#' saved_folder <- file.path(tempdir(), "saved")
#' rebuilt_folder <- file.path(tempdir(), "rebuilt")
#' dir.create(saved_folder, showWarnings = FALSE)
#' dir.create(rebuilt_folder, showWarnings = FALSE)
#' write.csv(data.frame(rate = 16.2), file.path(saved_folder, "rate.csv"),
#'           row.names = FALSE)
#' write.csv(data.frame(rate = 16.2), file.path(rebuilt_folder, "rate.csv"),
#'           row.names = FALSE)
#'
#' # 1. The rerun gave the same table.
#' compare_result_folders(
#'   file_names = "rate.csv", saved_folder = saved_folder,
#'   rebuilt_folder = rebuilt_folder, tolerance = 1e-6,
#'   verbose = FALSE)$verdict
#' #> [1] "same"
#'
#' # 2. The rerun gave 16.4 instead.
#' write.csv(data.frame(rate = 16.4), file.path(rebuilt_folder, "rate.csv"),
#'           row.names = FALSE)
#' compare_result_folders(
#'   file_names = "rate.csv", saved_folder = saved_folder,
#'   rebuilt_folder = rebuilt_folder, tolerance = 1e-6,
#'   verbose = FALSE)$first_difference
#' #> [1] "row 1, column rate: saved 16.2, now 16.4"
#'
#' # 3. The rerun did not write the file.
#' compare_result_folders(
#'   file_names = "other.csv", saved_folder = saved_folder,
#'   rebuilt_folder = rebuilt_folder, tolerance = 1e-6,
#'   verbose = FALSE)$verdict
#' #> [1] "missing"
#' @export
compare_result_folders <- function(file_names, saved_folder, rebuilt_folder,
                                   tolerance = 1e-6, verbose = TRUE) {
  assertthat::assert_that(is.character(file_names), length(file_names) > 0)
  assertthat::assert_that(assertthat::is.string(saved_folder))
  assertthat::assert_that(assertthat::is.string(rebuilt_folder))
  assertthat::assert_that(is.numeric(tolerance),
                          length(tolerance) %in% c(1L, length(file_names)))
  assertthat::assert_that(assertthat::is.flag(verbose))
  dplyr::bind_rows(purrr::map2(file_names, tolerance, function(one_file,
                                                              one_tolerance) {
    both_paths <- file.path(c(saved_folder, rebuilt_folder), one_file)
    comparison <- if (!all(file.exists(both_paths))) {
      tibble::tibble(verdict = "missing", n_cells_different = NA_integer_,
                     first_difference = paste("not found in", paste(
                       c("the saved results", "the rerun")[
                         !file.exists(both_paths)], collapse = " and ")))
    } else {
      compare_saved_table(read_as_text(both_paths[1]),
                          read_as_text(both_paths[2]), one_tolerance)
    }
    if (verbose) {
      message(sprintf("[reproduction] %-9s %s%s", comparison$verdict, one_file,
                      ifelse(is.na(comparison$first_difference), "",
                             paste0(" (", comparison$first_difference, ")"))))
    }
    dplyr::bind_cols(tibble::tibble(file_name = one_file), comparison)
  }))
}
