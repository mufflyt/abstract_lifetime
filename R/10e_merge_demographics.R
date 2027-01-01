# 10e_merge_demographics.R - join the author demographics onto the abstracts
#
# The one place where the gender, NPI, ORCID and triangulation tables meet.
# Steps 09b, 09d and 09e add their own columns to
# output/abstracts_with_matches.csv directly.
#
# When sources disagree on gender, the first of these that has a value wins:
#    1. NPPES registry (09k)
#    2. ABOG certification, from the NPI match (10_npi)
#    3. OpenAlex full name, from the abstract's DOI (10b)
#    4. PubMed full-name search (09f)
#    5. OB/GYN journal search (09h)
#    6. OpenAlex author search (09i)
#    7. ORCID (09g)
#    8. Open Payments (09j)
#    9. last author triangulation (10f)
#   10. second author triangulation (10g)
#   11. the name in the program, often one initial (09c)
#
# docs/AUTHOR_ENRICHMENT.md explains the order.
#
# Reads:  output/abstracts_with_matches.csv,
#         data/validation/international_gender_lookup.csv, and in
#         data/processed/: author_characteristics.csv,
#         openalex_author_names.csv, npi_matches.csv, orcid_demographics.csv,
#         senior_triangulation.csv, second_author_triangulation.csv,
#         gender_from_nppes.csv, gender_from_pubmed.csv,
#         gender_from_orcid.csv, gender_from_obgyn_pubs.csv,
#         gender_from_openalex.csv, gender_from_open_payments.csv
# Writes: output/abstracts_with_matches.csv,
#         data/processed/gender_resolution_policy.csv,
#         data/processed/gender_conflicts.csv
# Needs:  the gender package. The mysterycall package is optional
# Run:    Rscript R/10e_merge_demographics.R

suppressPackageStartupMessages({
  library(here); library(cli); library(dplyr); library(readr)
  library(stringr); library(tibble)
})

cli_h1("Merging all demographic sources (sole merge point)")

#' Read a sidecar CSV with graceful fallback
#'
#' @param path Character. File path to the sidecar CSV.
#' @param label Character. Human-readable label for CLI messages.
#' @return A tibble (empty if file not found).
#' @noRd
read_sidecar <- function(path, label) {
  if (file.exists(path)) {
    d <- read_csv(path, show_col_types = FALSE)
    cli_alert_success("{label}: {nrow(d)} rows")
    d
  } else {
    cli_alert_warning("{label}: not found ({path})")
    tibble()
  }
}

#' Assert that a sidecar has no duplicate abstract_id keys
#'
#' Stops with an error if duplicates are found, preventing silent data loss
#' from \code{distinct()}. If duplicates exist, they indicate an upstream bug.
#'
#' @param tbl Tibble with an \code{abstract_id} column.
#' @param source_label Character. Name of the sidecar for the error message.
#' @return The input tibble (invisible), for pipe chaining.
#' @noRd
assert_unique_keys <- function(tbl, source_label) {
  if (nrow(tbl) == 0) return(invisible(tbl))
  dupes <- sum(duplicated(tbl$abstract_id))
  if (dupes > 0) {
    dup_ids <- tbl$abstract_id[duplicated(tbl$abstract_id)] |> unique() |> head(5)
    stop(sprintf("Duplicate abstract_id in %s: %d duplicates (e.g., %s)",
                 source_label, dupes, paste(dup_ids, collapse = ", ")))
  }
  invisible(tbl)
}

#' Left join that refuses to change the left table's row count
#'
#' Every join in this script is one-to-one on \code{abstract_id}: a sidecar
#' must contribute at most one row per abstract. A sidecar carrying a duplicate
#' key silently multiplies rows and inflates every downstream count. That is not
#' hypothetical - the same defect reached \code{assign_final_published()} and
#' was only found by a test.
#'
#' \code{assert_rows()} below catches the symptom after the fact.
#' \code{mysterycall::mysterycall_safe_left_join()} catches the cause: it
#' validates key uniqueness on the right table BEFORE joining and names the
#' offending keys. It is used when available; otherwise this falls back to a
#' plain join plus the local uniqueness check, so a machine without the package
#' is guarded, just less informatively.
#'
#' @param left,right Tibbles to join.
#' @param by Character. Join key. Defaults to \code{"abstract_id"}.
#' @param label Character. Name of the right table, for error messages.
#' @return \code{left} with \code{right}'s columns, same row count.
#' @noRd
safe_join <- function(left, right, by = "abstract_id", label = "sidecar") {
  # A right table with no columns carries nothing to join. A right table with
  # columns but zero rows still must be joined: it contributes the columns as
  # all-NA, which downstream coalesce() calls rely on. 10g second-author
  # triangulation is exactly that case - it has never returned a row.
  if (length(names(right)) == 0) return(left)
  n_before <- nrow(left)
  if (nrow(right) == 0) return(dplyr::left_join(left, right, by = by))

  out <- if (requireNamespace("mysterycall", quietly = TRUE)) {
    mysterycall::mysterycall_safe_left_join(
      left, right, by = by,
      expect_unique_right = TRUE,
      # Low coverage is the norm here, not a fault: a sidecar such as the NPPES
      # registry only covers abstracts with a resolved NPI (24%). The guard we
      # want is key uniqueness on the right, not a coverage floor, so the
      # package default of 98% is switched off deliberately.
      min_coverage = 0,
      label_left = "abstracts_with_matches", label_right = label
    )
  } else {
    assert_unique_keys(right, label)
    dplyr::left_join(left, right, by = by)
  }

  if (nrow(out) != n_before) {
    stop(sprintf("Join with %s changed the row count: %d -> %d",
                 label, n_before, nrow(out)), call. = FALSE)
  }
  out
}


#' Assert that a tibble has exactly the expected number of rows
#'
#' Stops with an informative error if a left join introduced row
#' multiplication (duplicate keys in the sidecar).
#'
#' @param tbl Tibble. The table to check.
#' @param source_label Character. Name of the merge source for the error message.
#' @return The input tibble (invisible), for pipe chaining.
#' @noRd
assert_rows <- function(tbl, source_label) {
  if (nrow(tbl) != base_n) {
    stop(sprintf("Row count changed after merging %s: expected %d, got %d",
                 source_label, base_n, nrow(tbl)))
  }
  invisible(tbl)
}

# ── Load base: abstracts_with_matches (without demographics) ─────────────────
matches_path <- here("output", "abstracts_with_matches.csv")
matches <- read_csv(matches_path, show_col_types = FALSE)
base_n <- nrow(matches)
cli_alert_info("Base: {base_n} abstracts, {ncol(matches)} columns — row count locked")

# Strip all demographic columns — we rebuild them fresh each run
demo_cols_to_drop <- c(
  # Author characteristics (from 09c)
  "n_authors", "n_authors_aagl", "n_unique_affiliations",
  "first_author_last", "first_author_first",
  "first_author_state", "first_author_country",
  "first_author_acog_district",
  "first_author_gender", "first_author_gender_p",
  "practice_type", "subspecialty", "career_stage",
  # NPI
  "npi_number", "npi_gender", "npi_state", "npi_subspecialty",
  "npi_match_score", "npi_match_confidence", "npi_match_strategy",
  "npi_full_name", "npi_acog_district", "npi_n_candidates",
  "npi_years_in_practice",
  # ORCID
  "orcid_country", "orcid_institution",
  # Gender unified
  "oa_gender", "gender_unified", "gender_source", "gender_confidence",
  "npi_gender_norm",
  # Gender enrichment tracking columns
  "pubmed_full_first", "orcid_first_name", "obgyn_first_name",
  "openalex_first_name", "op_first_name",
  # Unified columns
  "state_unified", "subspecialty_unified",
  "demographics_from_matched_pub"
)
for (col in intersect(demo_cols_to_drop, names(matches))) matches[[col]] <- NULL
cli_alert_info("Stripped stale demographic columns → {ncol(matches)} columns")

# ── Load all sidecar CSVs ────────────────────────────────────────────────────
char    <- read_sidecar(here("data", "processed", "author_characteristics.csv"), "09c author_characteristics")
oa      <- read_sidecar(here("data", "processed", "openalex_author_names.csv"), "10b OpenAlex names")
npi     <- read_sidecar(here("data", "processed", "npi_matches.csv"), "10_npi matches")
orcid   <- read_sidecar(here("data", "processed", "orcid_demographics.csv"), "10d ORCID demographics")
tri_sr  <- read_sidecar(here("data", "processed", "senior_triangulation.csv"), "10f senior triangulation")
tri_2nd <- read_sidecar(here("data", "processed", "second_author_triangulation.csv"), "10g second author triangulation")
g_pub   <- read_sidecar(here("data", "processed", "gender_from_pubmed.csv"), "09f gender from PubMed")
g_orc   <- read_sidecar(here("data", "processed", "gender_from_orcid.csv"), "09g gender from ORCID")
g_obg   <- read_sidecar(here("data", "processed", "gender_from_obgyn_pubs.csv"), "09h gender from OB/GYN pubs")
g_oax   <- read_sidecar(here("data", "processed", "gender_from_openalex.csv"), "09i gender from OpenAlex search")
g_opm   <- read_sidecar(here("data", "processed", "gender_from_open_payments.csv"), "09j gender from Open Payments")
g_npp   <- read_sidecar(here("data", "processed", "gender_from_nppes.csv"), "09k gender from NPPES")

# ── 1. Merge author characteristics (09c) ────────────────────────────────────
cli_h2("1. Author characteristics from 09c")
if (nrow(char) > 0) {
  char_cols <- c("abstract_id", "n_authors", "n_authors_aagl", "n_unique_affiliations",
                 "first_author_last", "first_author_first",
                 "first_author_state", "first_author_country",
                 "first_author_acog_district",
                 "first_author_gender", "first_author_gender_p",
                 "practice_type", "subspecialty", "career_stage")
  char_slim <- char |> select(any_of(char_cols)) |> assert_unique_keys("09c author_characteristics")
  matches <- matches |>
    safe_join(char_slim, label = "09c author characteristics") |>
    assert_rows("09c author_characteristics")

  # Reversible blanking: flag rows where demographics came from wrong match
  matches <- matches |>
    mutate(
      demographics_from_matched_pub = classification %in% c("definite", "probable")
    )

  # Blank PubMed-derived fields for non-confirmed matches (reversible: re-run restores)
  pubmed_derived <- c("first_author_last", "first_author_first",
                      "first_author_country", "first_author_state",
                      "first_author_acog_district",
                      "practice_type", "subspecialty", "career_stage",
                      "n_unique_affiliations")
  wrong_match <- !matches$demographics_from_matched_pub
  n_blanked <- sum(wrong_match, na.rm = TRUE)
  for (col in intersect(pubmed_derived, names(matches))) {
    matches[[col]][wrong_match] <- NA
  }
  cli_alert_info("Blanked {n_blanked} rows of PubMed-derived demographics (non-confirmed matches)")
  # NOTE: first_author_gender is NOT blanked here — it's derived from the name,
  # not the matched publication. It serves as the base SSA gender (tier 11).
}

# ── 2. Build gender waterfall ────────────────────────────────────────────────
cli_h2("2. Gender waterfall (11 tiers)")

# Tier 1: NPPES registry sex, keyed on the NPI already resolved by 10_npi.
#
# This outranks the ABOG value below it for two reasons, neither of which is
# about accuracy - they agree on 251 of 252 shared abstracts. First, NPPES is
# regenerable from a public registry given an NPI, whereas the ABOG export's
# gender column has disappeared upstream, so tier 2 alone cannot be rebuilt on
# another machine (docs/FAILURE_MODES.md F16). Second, NPPES resolves 263 of the
# 265 high-confidence NPIs against ABOG's 252 over the same population, so
# putting it first gains 11 abstracts rather than losing any - tier 2 still
# covers the handful NPPES leaves blank.
nppes_gender_tbl <- if (nrow(g_npp) > 0 && "nppes_gender" %in% names(g_npp)) {
  g_npp |>
    filter(!is.na(nppes_gender)) |>
    transmute(abstract_id, gender_nppes = nppes_gender) |>
    distinct(abstract_id, .keep_all = TRUE)
} else tibble(abstract_id = character(), gender_nppes = character())

# Tier 2: ABOG board-certification gender, from the NPI match.
npi_gender_tbl <- if (nrow(npi) > 0) {
  npi |>
    filter(npi_match_confidence == "high") |>
    transmute(abstract_id,
              gender_npi = case_when(npi_gender == "F" ~ "female",
                                    npi_gender == "M" ~ "male",
                                    TRUE ~ NA_character_)) |>
    filter(!is.na(gender_npi)) |>
    distinct(abstract_id, .keep_all = TRUE)
} else tibble(abstract_id = character(), gender_npi = character())

#' Clean a first name for gender lookup
#'
#' Strips trailing middle initials, extracts the first token, and
#' title-cases the result (e.g., "Hsiang-Ying A" -> "Hsiang-ying").
#'
#' @param n Character scalar. Raw first name string.
#' @return Character scalar. Cleaned first name, or \code{NA_character_}
#'   if the name is too short or missing.
#' @noRd
clean_first_name <- function(n) {
  if (is.na(n) || nchar(n) < 2) return(NA_character_)
  n <- trimws(sub("\\s+[A-Z]\\.?$", "", n))
  n <- strsplit(n, "\\s+")[[1]][1]
  if (is.na(n) || nchar(n) < 2) return(NA_character_)
  paste0(toupper(substr(n, 1, 1)), tolower(substr(n, 2, nchar(n))))
}

oa_gender_tbl <- if (nrow(oa) > 0) {
  oa_names <- oa |>
    filter(name_agrees == TRUE, !is.na(oa_first_name), nchar(oa_first_name) > 1) |>
    mutate(name_clean = vapply(oa_first_name, clean_first_name, character(1))) |>
    filter(!is.na(name_clean))

  # SSA pass
  ssa <- tryCatch({
    gender::gender(unique(oa_names$name_clean), years = c(1930, 2012), method = "ssa") |>
      select(name_clean = name, gender_oa = gender)
  }, error = function(e) tibble())

  # International lookup
  intl_path <- here("data", "validation", "international_gender_lookup.csv")
  intl <- if (file.exists(intl_path)) {
    read_csv(intl_path, show_col_types = FALSE) |>
      mutate(name_clean = paste0(toupper(substr(name, 1, 1)),
                                  tolower(substr(name, 2, nchar(name))))) |>
      transmute(name_clean, gender_oa = gender) |>
      filter(!tolower(name_clean) %in% tolower(if (nrow(ssa) > 0) ssa$name_clean else character()))
  } else tibble()

  lkp <- bind_rows(ssa, intl) |> distinct(name_clean, .keep_all = TRUE)
  oa_names |>
    left_join(lkp, by = "name_clean") |>
    filter(!is.na(gender_oa)) |>
    select(abstract_id, gender_oa) |>
    distinct(abstract_id, .keep_all = TRUE)
} else tibble(abstract_id = character(), gender_oa = character())

#' Extract gender from a sidecar tibble into a standard format
#'
#' @param tbl Tibble. A sidecar CSV with \code{abstract_id} and a gender column.
#' @param gender_col Character. Name of the gender column in \code{tbl}.
#' @param new_name Character. Name for the output gender column.
#' @return Tibble with columns \code{abstract_id} and \code{new_name},
#'   one row per abstract (deduplicated), NAs removed.
#' @noRd
extract_gender <- function(tbl, gender_col, new_name) {
  if (nrow(tbl) == 0 || !gender_col %in% names(tbl)) {
    return(tibble(abstract_id = character(), !!new_name := character()))
  }
  tbl |>
    filter(!is.na(.data[[gender_col]])) |>
    transmute(abstract_id, !!new_name := .data[[gender_col]]) |>
    distinct(abstract_id, .keep_all = TRUE)
}

g3 <- extract_gender(g_pub, "first_author_gender", "gender_pubmed")
g4 <- extract_gender(g_obg, "obgyn_gender", "gender_obgyn")
g5 <- extract_gender(g_oax, "openalex_gender", "gender_oax")
g6 <- extract_gender(g_orc, "orcid_gender", "gender_orcid")
g7 <- extract_gender(g_opm, "op_gender", "gender_opm")
g8 <- extract_gender(tri_sr, "tri_gender", "gender_tri_sr")
g9 <- extract_gender(tri_2nd, "tri_gender", "gender_tri_2nd")

# Join all gender sources (extract_gender already deduplicates by abstract_id)
gender_tables <- list(
  "09k NPPES registry"          = nppes_gender_tbl,
  "10 NPI (ABOG)"               = npi_gender_tbl,
  "10b OpenAlex names"          = oa_gender_tbl,
  "09f PubMed full name"        = g3,
  "09h OB/GYN publications"     = g4,
  "09i OpenAlex works search"   = g5,
  "09g ORCID"                   = g6,
  "09j Open Payments"           = g7,
  "10f senior triangulation"    = g8,
  "10g second triangulation"    = g9
)
for (lbl in names(gender_tables)) {
  matches <- safe_join(matches, gender_tables[[lbl]], label = lbl)
}
matches <- matches |> assert_rows("gender waterfall joins")


#' Collapse the two subspecialty vocabularies onto one set of labels
#'
#' `npi_subspecialty` uses ABOG's spelled-out certification names and
#' `subspecialty` uses the short codes emitted by
#' \code{\link{classify_subspecialty}()}. Both feed `subspecialty_unified`.
#' This maps every known spelling to the short code.
#'
#' @param x Character vector of subspecialty labels from either vocabulary.
#' @return Character vector using the short-code vocabulary. Unrecognised values
#'   are returned unchanged so a new upstream label is visible rather than
#'   silently dropped.
#' @noRd
harmonise_subspecialty <- function(x) {
  map <- c(
    "Female Pelvic Medicine & Reconstructive Surgery" = "FPMRS",
    "Female Pelvic Medicine and Reconstructive Surgery" = "FPMRS",
    "Generalist"                                     = "general_OBGYN",
    "Gynecologic Oncology"                           = "GYN_ONC",
    "Maternal-Fetal Medicine"                        = "MFM",
    "Reproductive Endocrinology and Infertility"     = "REI",
    "MIG"                                            = "MIGS",
    "Critical Care Medicine"                         = "critical_care",
    "CRI"                                            = "critical_care"
  )
  out <- unname(map[x])
  ifelse(is.na(out), x, out)
}

# ── Gender resolution policy (explicit, not implicit) ────────────────────────
# Priority order for gender inference. Higher-ranked sources are preferred.
# Rationale: sources using full given names are more reliable than those
# using initials only. NPI is authoritative (board certification records).
# SSA (tier 11) uses initials only, which are low-resolution — a single
# initial maps to hundreds of names spanning both genders, leading to
# higher misclassification risk compared to full-name sources.
GENDER_PRIORITY <- tibble::tibble(
  tier = 1:11,
  source = c("nppes", "npi", "openalex", "pubmed_fullname", "obgyn_pubs",
             "openalex_search", "orcid", "open_payments",
             "senior_triangulation", "second_triangulation", "ssa"),
  column = c("gender_nppes", "gender_npi", "gender_oa", "gender_pubmed",
             "gender_obgyn", "gender_oax", "gender_orcid", "gender_opm",
             "gender_tri_sr", "gender_tri_2nd", "first_author_gender"),
  resolution = c("registry", "registry", "full_name", "full_name", "full_name",
                 "full_name", "full_name", "full_name",
                 "full_name", "full_name", "initial_only"),
  description = c(
    "NPPES registrant-reported sex, keyed on the resolved NPI (not inferred)",
    "ABOG board certification records (authoritative identity)",
    "Full name from abstract DOI via OpenAlex works API",
    "Full name from PubMed author+affiliation search",
    "Full name from OB/GYN journal author search",
    "Full name from OpenAlex works search (journal ISSN filter)",
    "Full name from ORCID person profile",
    "Full name from CMS Open Payments physician records",
    "Full name from PubMed senior coauthor co-publication",
    "Full name from PubMed second coauthor co-publication",
    "SSA baby names / genderize.io from first initial (low resolution)"
  )
)
cli_alert_info("Gender priority policy: {nrow(GENDER_PRIORITY)} tiers ({paste(GENDER_PRIORITY$source, collapse=' > ')})")

# Save policy for audit / manuscript appendix
write_csv(GENDER_PRIORITY, here("data", "processed", "gender_resolution_policy.csv"))

# ── Cross-source conflict detection ──────────────────────────────────────────
gender_cols_present <- intersect(GENDER_PRIORITY$column, names(matches))

conflict_tbl <- matches |>
  select(abstract_id, all_of(gender_cols_present)) |>
  rowwise() |>
  mutate(
    gender_values = list(unique(na.omit(c_across(all_of(gender_cols_present))))),
    n_distinct_gender = length(gender_values)
  ) |>
  ungroup()

conflicts <- conflict_tbl |> filter(n_distinct_gender > 1)

if (nrow(conflicts) > 0) {
  cli_alert_info("Gender cross-source disagreements: {nrow(conflicts)} abstracts")
  cli_alert_info("  (Typically: initial-based SSA corrected by full-name sources)")
  conflict_detail <- conflicts |>
    mutate(values = sapply(gender_values, paste, collapse = " vs ")) |>
    select(abstract_id, n_distinct_gender, values)
  write_csv(conflict_detail, here("data", "processed", "gender_conflicts.csv"))
  cli_alert_info("  Conflict log: data/processed/gender_conflicts.csv")
} else {
  cli_alert_success("No gender conflicts across sources")
}

# State conflicts (NPI state vs PubMed-derived state)
if ("first_author_state" %in% names(matches) && nrow(npi) > 0) {
  npi_state_tbl <- npi |>
    filter(npi_match_confidence == "high", !is.na(npi_state)) |>
    select(abstract_id, npi_state) |>
    assert_unique_keys("NPI state check")
  state_check <- matches |>
    select(abstract_id, first_author_state) |>
    inner_join(npi_state_tbl, by = "abstract_id") |>
    filter(!is.na(first_author_state), !is.na(npi_state),
           toupper(first_author_state) != toupper(npi_state))
  if (nrow(state_check) > 0) {
    cli_alert_warning("State conflicts: {nrow(state_check)} abstracts (PubMed vs NPI)")
  } else {
    cli_alert_success("No state conflicts (PubMed vs NPI)")
  }
}

# ── Resolve gender using explicit priority policy ────────────────────────────
# coalesce() applies the priority order defined in GENDER_PRIORITY.
# The first non-NA value wins. This is deterministic and auditable.
matches <- matches |>
  mutate(
    gender_unified = coalesce(
      gender_nppes, gender_npi, gender_oa, gender_pubmed, gender_obgyn,
      gender_oax, gender_orcid, gender_opm,
      gender_tri_sr, gender_tri_2nd, first_author_gender
    ),
    gender_source = case_when(
      !is.na(gender_nppes)   ~ "nppes",
      !is.na(gender_npi)     ~ "npi",
      !is.na(gender_oa)      ~ "openalex",
      !is.na(gender_pubmed)  ~ "pubmed_fullname",
      !is.na(gender_obgyn)   ~ "obgyn_pubs",
      !is.na(gender_oax)     ~ "openalex_search",
      !is.na(gender_orcid)   ~ "orcid",
      !is.na(gender_opm)     ~ "open_payments",
      !is.na(gender_tri_sr)  ~ "senior_triangulation",
      !is.na(gender_tri_2nd) ~ "second_triangulation",
      !is.na(first_author_gender) ~ "ssa",
      TRUE ~ NA_character_
    ),
    # Number of independent sources that contributed any gender value
    gender_n_sources = rowSums(!is.na(across(all_of(gender_cols_present)))),
    # TRUE if 2+ sources provided different gender values (n_distinct > 1)
    gender_conflict = abstract_id %in% conflicts$abstract_id
  ) |>
  # Drop intermediate columns — keep unified + source + conflict metadata
  select(-any_of(c("gender_nppes", "gender_npi", "gender_oa", "gender_pubmed", "gender_obgyn",
                    "gender_oax", "gender_orcid", "gender_opm",
                    "gender_tri_sr", "gender_tri_2nd",
                    "first_author_gender", "first_author_gender_p")))

n_gender <- sum(!is.na(matches$gender_unified))
n_conflict <- sum(matches$gender_conflict, na.rm = TRUE)
n_concordant <- n_gender - n_conflict
pct_concordant <- round(n_concordant / n_gender * 100, 1)
cli_alert_success("Unified gender: {n_gender} / {nrow(matches)} ({round(n_gender/nrow(matches)*100,1)}%)")
cli_alert_info("  Concordant (all sources agree): {n_concordant} ({pct_concordant}%)")
cli_alert_info("  Conflicts resolved by priority: {n_conflict} ({round(n_conflict/n_gender*100,1)}%)")
cat("By source:\n")
print(table(matches$gender_source, useNA = "ifany"))
cat("\nDistribution:\n")
print(table(matches$gender_unified, useNA = "ifany"))
cat("\nSources per abstract:\n")
print(table(matches$gender_n_sources, useNA = "ifany"))

# ── 3. Merge NPI columns ────────────────────────────────────────────────────
cli_h2("3. NPI columns")
if (nrow(npi) > 0) {
  npi_cols <- npi |>
    select(abstract_id, npi_number, npi_gender, npi_state, npi_subspecialty,
           npi_match_score, npi_match_confidence, npi_match_strategy,
           npi_full_name, npi_acog_district) |>
    assert_unique_keys("NPI sidecar")
  matches <- matches |>
    safe_join(npi_cols, label = "10 NPI columns") |>
    assert_rows("NPI columns")
  cli_alert_info("NPI by confidence:")
  print(table(matches$npi_match_confidence, useNA = "ifany"))
}

# ── 4. Merge ORCID columns ──────────────────────────────────────────────────
cli_h2("4. ORCID columns")
if (nrow(orcid) > 0 && "orcid_country" %in% names(orcid)) {
  orcid_slim <- orcid |>
    select(abstract_id, any_of(c("orcid_country", "orcid_institution"))) |>
    assert_unique_keys("ORCID sidecar")
  matches <- matches |>
    safe_join(orcid_slim, label = "10d ORCID demographics") |>
    assert_rows("ORCID columns")
  cli_alert_info("ORCID country: {sum(!is.na(matches$orcid_country))}")
}

# ── 5. Unified state and subspecialty ────────────────────────────────────────
cli_h2("5. Unified state & subspecialty")
matches <- matches |>
  mutate(
    state_unified = coalesce(npi_state, first_author_state),
    # Both inputs use two-letter USPS codes, so state needs no harmonisation.
    # Subspecialty does: npi_subspecialty carries ABOG's spelled-out labels and
    # `subspecialty` carries classify_subspecialty()'s short codes, so a plain
    # coalesce() produced 13 levels for 8 concepts (MIG vs MIGS, FPMRS vs the
    # spelled-out form, Generalist vs general_OBGYN, ...). Any subgroup analysis
    # on the unharmonised column split real categories in two.
    subspecialty_unified = harmonise_subspecialty(
      coalesce(npi_subspecialty, subspecialty)
    )
  )
cli_alert_info("State coverage: {sum(!is.na(matches$state_unified))} / {nrow(matches)}")
cli_alert_info("Subspecialty coverage: {sum(!is.na(matches$subspecialty_unified))} / {nrow(matches)}")

# ── 6. Write final output ───────────────────────────────────────────────────
cli_h2("6. Writing final output")
write_csv(matches, matches_path)
cli_alert_success("Saved abstracts_with_matches.csv: {nrow(matches)} rows × {ncol(matches)} columns")

# ── Summary ──────────────────────────────────────────────────────────────────
cli_h2("Demographics summary")
demo_summary <- tibble(
  column = c("gender_unified", "state_unified", "subspecialty_unified",
             "practice_type", "career_stage", "npi_match_confidence (high)"),
  coverage = c(
    sum(!is.na(matches$gender_unified)),
    sum(!is.na(matches$state_unified)),
    sum(!is.na(matches$subspecialty_unified)),
    sum(!is.na(matches$practice_type)),
    sum(!is.na(matches$career_stage)),
    sum(matches$npi_match_confidence == "high", na.rm = TRUE)
  ),
  pct = round(coverage / nrow(matches) * 100, 1)
)
print(demo_summary)
