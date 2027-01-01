# utils_reviewer_ids.R — stable pseudonyms for study staff.
#
# The adjudication log records who made each decision. Those are study staff,
# not published authors, and their initials do not belong in a public
# repository. Published AUTHOR names in the abstract and PubMed data are the
# public scientific record and are deliberately NOT touched here: removing them
# would destroy the dataset.
#
# The mapping is deterministic and structure-preserving. Every analysis that
# groups by reviewer (interrater agreement, per-reviewer counts, the human/AUTO
# precedence rule) behaves identically before and after, because only the label
# changes. "AUTO" is NOT pseudonymised: R/06_analyze_results.R,
# R/10_interrater.R and the Shiny app all branch on
# that literal string.

#' Pseudonymise a study-staff reviewer identifier
#'
#' @param reviewer Character vector of reviewer identifiers.
#' @return Character vector with human identifiers replaced by stable
#'   pseudonyms and the algorithmic marker preserved.
#' @details Unrecognised human identifiers are hashed to a stable `R##` rather
#'   than passed through, so a new reviewer joining the study cannot leak an
#'   identity by simply not being on the list.
#'
#' @examples
#' # 1. The algorithm's marker and existing pseudonyms are kept.
#' pseudonymise_reviewer(reviewer = c("AUTO", "R01", "R03"))
#' #> [1] "AUTO" "R01"  "R03"
#'
#' # 2. An identifier that is not on the list still never passes through.
#' pseudonymise_reviewer(reviewer = "someone_new")
#' #> [1] "R30"
#'
#' # 3. The result is stable, so counts per reviewer do not change.
#' pseudonymise_reviewer(reviewer = c("someone_new", NA, "someone_new"))
#' #> [1] "R30" NA    "R30"
#'
#' @export
pseudonymise_reviewer <- function(reviewer) {
  out <- as.character(reviewer)
  keep <- is.na(out) | out %in% c("AUTO", "")
  known <- c(GW = "R01", JM = "R02", TMM = "R03")
  hit <- !keep & out %in% names(known)
  out[hit] <- unname(known[out[hit]])
  # Anything else that is not already a pseudonym gets a deterministic one.
  stray <- !keep & !hit & !grepl("^R[0-9]{2}$", out)
  if (any(stray)) {
    n <- vapply(out[stray], function(s) {
      as.integer(sum(utf8ToInt(s)) %% 89L) + 4L  # 04..92, disjoint from the assigned block
    }, integer(1))
    out[stray] <- sprintf("R%02d", n)
  }
  out
}

#' Identifiers that must never appear in a tracked file
#'
#' `tests/testthat/test-deidentification_guard.R` searches the committed files
#' for them.
#'
#' @return Character vector of regular expressions, one per identifier.
#'
#' @examples
#' # 1. How many patterns are guarded.
#' length(reviewer_identity_patterns())
#' #> [1] 10
#'
#' # 2. Search one line of a file. A pseudonym is not a hit.
#' any(vapply(reviewer_identity_patterns(), grepl, logical(1),
#'            x = "reviewer,R01,match"))
#' #> [1] FALSE
#'
#' # 3. Join the patterns into one, to search a whole file at once.
#' decision_lines <- c("AAGL2019_004,R02,match", "AAGL2019_005,AUTO,no_match")
#' grepl(paste(reviewer_identity_patterns(), collapse = "|"), decision_lines)
#' #> [1] FALSE FALSE
#'
#' @export
reviewer_identity_patterns <- function() {
  c("\\bGW\\b", "\\bJM\\b", "\\bTMM\\b",
    "Whitmore", "McQuaid", "Batlle", "Rosenberg", "Mandell", "Fertel", "Archer")
}
