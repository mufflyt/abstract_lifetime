# utils_acquisition.R — is this file actually the supplement it claims to be?
#
# The boundary recovery turns twelve PDFs into twelve numbers that nobody can
# eyeball. That makes the identity of the inputs part of the evidence: a
# boundary is only as trustworthy as the certainty that it came from the 2015
# supplement rather than from a login page saved with a .pdf extension.
#
# These checks are deliberately separate from parsing. A file can be perfectly
# parseable and still be the wrong file, and that failure is silent.

#' SHA-256 of a file.
#'
#' Two files with the same hash hold the same bytes, whatever their names.
#'
#' @param path Character scalar. File path.
#' @return Character scalar. The 64-character hash, or `NA_character_` if the
#'   file is missing or unreadable.
#'
#' @importFrom digest digest
#'
#' @examples
#' # 1. The hash of a small file.
#' supplement <- file.path(tempdir(), "JMIG_2015.pdf")
#' writeLines("%PDF-1.4 sample", supplement)
#' file_sha256(path = supplement)
#' #> [1] "00e38cfb8a98ef92d1c24ff227eb5e288c272dbbbad25d73987c578536f8ceff"
#'
#' # 2. The same bytes under another name give the same hash. This is how
#' #    check_acquisition() finds one download saved as two years.
#' second_copy <- file.path(tempdir(), "JMIG_2016.pdf")
#' invisible(file.copy(supplement, second_copy, overwrite = TRUE))
#' file_sha256(path = second_copy) == file_sha256(path = supplement)
#' #> [1] TRUE
#'
#' # 3. A file that is not there gives NA rather than an error.
#' file_sha256(path = "no_such_file.pdf")
#' #> [1] NA
#'
#' @export
file_sha256 <- function(path) {
  if (!length(path) || !file.exists(path)) return(NA_character_)
  tryCatch(as.character(digest::digest(file = path, algo = "sha256")),
           error = function(e) NA_character_)
}

#' Does this file begin with a PDF magic number?
#'
#' A publisher paywall or login redirect saved by a browser is HTML with a .pdf
#' name. It has a plausible size and a plausible filename and parses to nothing.
#'
#' @param path Character scalar. File path.
#' @return Logical scalar. `TRUE` if the first bytes are `%PDF-`. `FALSE` for
#'   any other content and for a file that does not exist.
#'
#' @examples
#' # 1. A file that starts with the PDF marker.
#' real_file <- file.path(tempdir(), "JMIG_2014.pdf")
#' writeLines("%PDF-1.4 sample", real_file)
#' is_real_pdf(path = real_file)
#' #> [1] TRUE
#'
#' # 2. A login page saved with a .pdf name.
#' login_page <- file.path(tempdir(), "JMIG_2013.pdf")
#' writeLines("<!DOCTYPE html><title>Sign in</title>", login_page)
#' is_real_pdf(path = login_page)
#' #> [1] FALSE
#'
#' # 3. A file that does not exist.
#' is_real_pdf(path = "no_such_file.pdf")
#' #> [1] FALSE
#'
#' @export
is_real_pdf <- function(path) {
  if (!length(path) || !file.exists(path)) return(FALSE)
  con <- file(path, "rb"); on.exit(close(con), add = TRUE)
  identical(rawToChar(readBin(con, "raw", 5L)), "%PDF-")
}

#' Congress year implied by a filename.
#'
#' @param path Character vector of paths. Folders are ignored.
#' @return Integer vector as long as `path`: the first year from 1900 to 2099 in
#'   each file name, or `NA` where there is none.
#'
#' @examples
#' # 1. One file.
#' year_from_filename(path = "JMIG_2015_supplement.pdf")
#' #> [1] 2015
#'
#' # 2. Several files. Only the file name is read, not the folder.
#' year_from_filename(path = c("downloads/2020/JMIG_2012.pdf",
#'                             "downloads/2020/AAGL-2023-abstracts.pdf"))
#' #> [1] 2012 2023
#'
#' # 3. No year in the name.
#' year_from_filename(path = "supplement.pdf")
#' #> [1] NA
#'
#' @export
year_from_filename <- function(path) {
  b <- basename(path)
  m <- regexpr("(19|20)[0-9]{2}", b)
  y <- rep(NA_integer_, length(b))
  hit <- m > 0
  if (any(hit)) y[hit] <- as.integer(regmatches(b, m))
  y
}

#' Check a set of raw supplement files for identity problems.
#'
#' Reports every problem rather than stopping at the first, because the useful
#' output is "these four files are wrong", not "something is wrong".
#'
#' @param paths Character vector. The candidate PDF files. Each name must hold
#'   its congress year.
#' @param expected_years Integer vector. Congress years that must be present.
#'   Defaults to 2012 to 2023.
#' @return A data frame with one row per problem: `severity` (`"blocker"` or
#'   `"warning"`), `year`, `file` and `problem`. Zero rows means the set is
#'   usable.
#'
#' @examples
#' # 1. Two good files for the two years asked for: nothing to report.
#' folder <- file.path(tempdir(), "supplements")
#' dir.create(folder, showWarnings = FALSE)
#' file_2022 <- file.path(folder, "JMIG_2022.pdf")
#' file_2023 <- file.path(folder, "JMIG_2023.pdf")
#' writeLines("%PDF-1.4 abstracts of 2022", file_2022)
#' writeLines("%PDF-1.4 abstracts of 2023", file_2023)
#' nrow(check_acquisition(paths = c(file_2022, file_2023),
#'                        expected_years = 2022:2023))
#' #> [1] 0
#'
#' # 2. A saved login page, and a year with no file.
#' file_2021 <- file.path(folder, "JMIG_2021.pdf")
#' writeLines("<html>Sign in</html>", file_2021)
#' found_problems <- check_acquisition(paths = c(file_2021, file_2022),
#'                                     expected_years = 2021:2023)
#' found_problems[c("severity", "year")]
#' #>   severity year
#' #> 1  blocker 2021
#' #> 2  blocker   NA
#' #> 3  blocker 2023
#' found_problems$problem[2]
#' #> [1] "no file for congress year(s): 2023"
#'
#' # 3. One download saved under two years.
#' invisible(file.copy(file_2022, file_2021, overwrite = TRUE))
#' check_acquisition(paths = c(file_2021, file_2022),
#'                   expected_years = 2021:2022)$problem
#' #> [1] "identical file bytes assigned to more than one congress year"
#'
#' # 4. No files at all.
#' check_acquisition(paths = character(0), expected_years = 2012:2023)$problem
#' #> [1] "no candidate files supplied"
#'
#' @export
check_acquisition <- function(paths, expected_years = 2012:2023) {
  p <- function(sev, yr, f, msg) data.frame(severity = sev, year = yr, file = f,
                                            problem = msg, stringsAsFactors = FALSE)
  out <- list()

  if (!length(paths)) {
    return(p("blocker", NA_integer_, NA_character_,
             "no candidate files supplied"))
  }

  yr  <- year_from_filename(paths)
  sz  <- file.info(paths)$size
  sha <- vapply(paths, file_sha256, character(1), USE.NAMES = FALSE)

  for (i in seq_along(paths)) {
    f <- basename(paths[i])
    if (is.na(yr[i]))
      out[[length(out) + 1L]] <- p("blocker", NA_integer_, f,
        "no four-digit year in the filename, so the file cannot be assigned to a congress")
    if (isTRUE(sz[i] == 0))
      out[[length(out) + 1L]] <- p("blocker", yr[i], f, "zero bytes")
    else if (!is_real_pdf(paths[i]))
      out[[length(out) + 1L]] <- p("blocker", yr[i], f,
        "does not begin with %PDF-; a saved login or paywall page is the usual cause")
    if (is.na(sha[i]))
      out[[length(out) + 1L]] <- p("blocker", yr[i], f, "unreadable, could not be hashed")
  }

  # The same download saved twice under two years is the failure that would
  # otherwise produce two identical boundaries and look like agreement.
  dup <- sha[!is.na(sha)]
  for (h in unique(dup[duplicated(dup)])) {
    k <- which(sha == h)
    out[[length(out) + 1L]] <- p("blocker", NA_integer_,
      paste(basename(paths[k]), collapse = ", "),
      "identical file bytes assigned to more than one congress year")
  }

  seen <- sort(unique(yr[!is.na(yr)]))
  missing <- setdiff(expected_years, seen)
  if (length(missing))
    out[[length(out) + 1L]] <- p("blocker", NA_integer_, NA_character_,
      paste("no file for congress year(s):", paste(missing, collapse = ", ")))

  # The controls are what make every other year believable.
  for (ctrl in intersect(c(2022L, 2023L), expected_years))
    if (!ctrl %in% seen)
      out[[length(out) + 1L]] <- p("blocker", ctrl, NA_character_,
        "validation control missing; without it the parser cannot be checked against a known boundary")

  extra <- setdiff(seen, expected_years)
  if (length(extra))
    out[[length(out) + 1L]] <- p("warning", NA_integer_, NA_character_,
      paste("file(s) for unexpected year(s):", paste(extra, collapse = ", ")))

  if (!length(out))
    return(data.frame(severity = character(0), year = integer(0),
                      file = character(0), problem = character(0),
                      stringsAsFactors = FALSE))
  do.call(rbind, out)
}
