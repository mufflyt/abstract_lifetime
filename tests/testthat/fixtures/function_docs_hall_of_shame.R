# function_docs_hall_of_shame.R - documentation defects this repository had.
#
# Never sourced by the pipeline. test-function_docs.R reads it as if it were
# R/utils_function_docs_hall_of_shame.R and requires each defect to be reported.

no_comment_at_all <- function(x) x

#' Similarity of two titles, with the output that was wrong until 2026-12-31
#'
#' The example said 0.44, "4 shared tokens / 9 union tokens". There are 8.
#' @param a,b Character scalars.
#' @return Numeric scalar.
#' @examples
#' # 1. The published example.
#' wrong_output(a = c("w", "x", "y", "z", "v"),
#'              b = c("w", "x", "y", "z", "s", "t", "u"))
#' #> [1] 0.44
#'
#' # 2. Nothing in common.
#' wrong_output(a = "w", b = "x")
#' #> [1] 0
#'
#' # 3. The same words.
#' wrong_output(a = "w", b = "w")
#' #> [1] 1
wrong_output <- function(a, b) length(intersect(a, b)) / length(union(a, b))

#' An argument that was renamed, and one never described
#' @param old_name Character scalar.
#' @examples
#' # 1. Leaves out an argument.
#' stale_argument(new_name = "a")
#' #> [1] "a"
stale_argument <- function(new_name, verbose = FALSE) {
  stringr::str_squish(new_name)
}

#' A line too long to read in a help page
#' @param x Numeric scalar.
#' @return Numeric scalar.
#' @examples
#' # 1. Too long.
#' long_example(x = 1) # this comment runs on until the line no longer fits in the page
#' #> [1] 1
#'
#' # 2. No output shown.
#' long_example(x = 2)
#'
#' # 3. Fine.
#' long_example(x = 3)
#' #> [1] 3
long_example <- function(x) x

#' A helper that says what it is for and nothing else
#' @noRd
half_described_helper <- function(path, verbose) path
