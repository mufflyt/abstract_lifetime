#!/usr/bin/env Rscript
# backfill_affiliations_from_cache.R - affiliations from cached pages
#
# Extracts author given-names, surnames, and affiliations from the JSON blob
# embedded in cached ScienceDirect HTML files. Populates affiliation_raw in
# abstracts_cleaned.csv and writes a full per-author affiliation table to
# data/processed/abstract_author_affiliations.csv.
#
# The ScienceDirect HTML contains a JSON data island with structure:
#   "affiliations": { "aff1": { "$$": [{"#name":"textfn","_":"University of..."}] } }
#   "authors": [ { "given-name": "R.S.", "surname": "Guido", cross-refs to aff ids } ]
#
# Reads:  data/processed/abstracts_cleaned.csv, data/cache/sd_html/<PII>.html
# Writes: data/processed/abstracts_cleaned.csv (`affiliation_raw`),
#         data/processed/abstract_author_affiliations.csv,
#         data/processed/abstract_affiliations.csv
# Needs:  the ScienceDirect cache, which is not in git and cannot be
#         downloaded again
# Run:    Rscript scripts/backfill_affiliations_from_cache.R

suppressPackageStartupMessages({
  library(here); library(readr); library(dplyr); library(stringr); library(purrr); library(cli)
})

cache_dir      <- here("data", "cache", "sd_html")
abstracts_path <- here("data", "processed", "abstracts_cleaned.csv")
out_path       <- here("data", "processed", "abstract_author_affiliations.csv")

abstracts <- read_csv(abstracts_path, show_col_types = FALSE)

html_files <- list.files(cache_dir, pattern = "\\.html$", full.names = TRUE)
cli_alert_info("Parsing {length(html_files)} cached HTML files")

# ── Extract affiliations JSON block ────────────────────────────────────────────
#' Affiliations of one ScienceDirect page, as a list named by affiliation ID
#' @param html_txt Page source, as one string.
#' @return A named list of affiliations. Empty when the page has none that can
#'   be read.
#' @noRd
parse_affiliations <- function(html_txt) {
  # The affiliations block spans multiple nested braces — extract via fixed markers
  start <- regexpr('"affiliations":\\{', html_txt, fixed = FALSE)
  if (start < 0) return(list())
  # Take a generous window (5000 chars) after the opening brace
  chunk <- substr(html_txt, start, start + 6000)

  # Handle both formats:
  #   old: "textfn","_":"University..."
  #   new: "textfn","$":{...},"_":"Mayo Clinic..."
  textfn <- regmatches(chunk, gregexpr('"textfn"[^_]{0,120}"_":"([^"]+)"', chunk, perl = TRUE))[[1]]
  ids    <- regmatches(chunk, gregexpr('"id":"(aff[0-9]+)"', chunk, perl = TRUE))[[1]]

  aff_id  <- str_match(ids,    '"id":"(aff[0-9]+)"')[, 2]

  # The gregexpr above already tolerates both shapes; this second pattern used
  # to require '"textfn","_"' adjacency, which is the pre-2017 shape only.
  # ScienceDirect began emitting an attribute block inside textfn around 2017:
  #
  #   2015  {"#name":"textfn","_":"Cleveland Clinic, Cleveland, Ohio"}
  #   2021  {"#name":"textfn","$":{"id":"cetextfn0001"},"_":"McGill University"}
  #
  # so every affiliation from 2017 onward was located and then dropped as NA.
  # 661 of 1,154 cached files were affected.
  aff_txt <- str_match(textfn, '"textfn"(?:[^_]{0,120})?"_":"([^"]+)"')[, 2]

  if (length(aff_id) == 0 || length(aff_txt) == 0) return(list())
  n <- min(length(aff_id), length(aff_txt))
  aff_id  <- aff_id[seq_len(n)]
  aff_txt <- aff_txt[seq_len(n)]

  # Never carry an unresolved affiliation into the map. Doing so let NA reach
  # the paste() below and be written to disk as the STRING "NA | NA", which is
  # how this failure hid for months: the column looked populated, so a coverage
  # check counting is.na() saw nothing wrong.
  keep <- !is.na(aff_id) & !is.na(aff_txt) & nzchar(aff_txt)
  if (!any(keep)) return(list())
  setNames(as.list(aff_txt[keep]), aff_id[keep])
}

# ── Abstract-level affiliations ────────────────────────────────────────────────
#
# The per-author table needs each author linked to an affiliation id via
# "refid". Three ScienceDirect formats appear across 2012-2023, and the
# 2017-2018 one carries no refid at all: its affiliation ids are "tx0010"
# rather than "aff0010" and author blocks do not reference them. Per-author
# linkage therefore fails for 192 abstracts whose affiliations are present and
# parse cleanly.
#
# Abstract-level covariates do not need that linkage. "Is any author at an
# academic institution" and "how many distinct institutions appear" are
# properties of the record, so the UNION of affiliation strings answers them
# without knowing which author belongs to which. That reaches 98.7% of the
# cohort against 55% for the linked table.
#
# Both tables are written. The per-author one remains the source for
# author-level work; this one is the source for covariates.
#' Every distinct affiliation on one page, in printed order
#' @param html_txt Page source, as one string.
#' @return Character vector of affiliations, each once. Empty when there are
#'   none.
#' @noRd
parse_affiliations_union <- function(html_txt) {
  start <- regexpr('"affiliations":\\{', html_txt, fixed = FALSE)
  if (start < 0) return(character(0))
  chunk <- substr(html_txt, start, start + 8000)
  tf <- regmatches(chunk, gregexpr('"textfn"(?:[^_]{0,150})?"_":"([^"]+)"',
                                   chunk, perl = TRUE))[[1]]
  if (!length(tf)) return(character(0))
  v <- str_match(tf, '"textfn"(?:[^_]{0,150})?"_":"([^"]+)"')[, 2]
  v <- v[!is.na(v) & nzchar(v)]
  # Distinct institutions, order preserved. A multi-author paper repeats the
  # same affiliation once per author, so duplicates are the norm.
  unique(trimws(v))
}

# ── Extract authors with name + affiliation ref ────────────────────────────────
#' Authors of one ScienceDirect page, each with an affiliation
#'
#' @param html_txt Page source, as one string.
#' @param aff_map Result of `parse_affiliations()` for the same page.
#' @return A tibble, one row per author: `position`, `given_name`, `surname`
#'   and `affiliation` (several joined with " | ", or NA).
#' @noRd
parse_authors_json <- function(html_txt, aff_map) {
  # Strategy: find the ordered author list block. ScienceDirect places all authors
  # inside an "authors" array that begins after "normalized-first-auth-surname".
  # We locate each author by finding surname occurrences WITHIN that block only,
  # skipping the earlier "last-author" / "first-author" singleton blocks.

  # Find start of the main authors array (after the singleton blocks)
  main_start <- regexpr('"normalized-first-auth-surname"', html_txt, fixed = TRUE)
  if (main_start < 0) main_start <- 1L

  # Extract a generous chunk covering all authors (up to 30 KB)
  chunk <- substr(html_txt, main_start, main_start + 30000L)

  # Find every given-name occurrence in this chunk
  given_pos <- gregexpr('"#name":"given-name","_":"', chunk, fixed = TRUE)[[1]]
  if (length(given_pos) == 0 || given_pos[1] < 0) return(tibble())

  rows <- vector("list", length(given_pos))
  for (i in seq_along(given_pos)) {
    blk_start <- max(1L, given_pos[i] - 50L)
    blk       <- substr(chunk, blk_start, blk_start + 600L)

    given   <- str_match(blk, '"#name":"given-name","_":"([^"]+)"')[, 2]
    surname <- str_match(blk, '"#name":"surname","_":"([^"]+)"')[, 2]
    if (is.na(surname)) next

    aff_ids <- str_match_all(blk, '"refid":"(aff[0-9]+)"')[[1]][, 2]
    aff_txt <- if (length(aff_ids) > 0 && length(aff_map) > 0) {
      valid <- aff_ids[aff_ids %in% names(aff_map)]
      txt <- unlist(aff_map[valid])
      txt <- txt[!is.na(txt) & nzchar(txt)]
      # An author with no resolvable affiliation is NA, not the string "NA".
      if (length(txt) > 0) paste(txt, collapse = " | ") else NA_character_
    } else NA_character_

    rows[[i]] <- tibble(position = i, given_name = given %||% NA_character_,
                        surname = surname, affiliation = aff_txt)
  }
  bind_rows(rows)
}

#' Use `b` when `a` is NULL or empty
#' @param a Value to use when there is one.
#' @param b Value to use otherwise.
#' @return `a` or `b`.
#' @noRd
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
#' Is a value NULL, empty or a single NA?
#' @param x Any value.
#' @return TRUE or FALSE.
#' @noRd
null_or_na <- function(x) is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))

# ── Main loop ─────────────────────────────────────────────────────────────────
all_rows  <- vector("list", length(html_files))
first_aff <- vector("character", length(html_files))  # first-author affiliation per file

cli_progress_bar("Parsing HTML cache", total = length(html_files))
for (i in seq_along(html_files)) {
  f   <- html_files[[i]]
  pii <- str_remove(basename(f), "\\.html$")

  html_txt <- tryCatch(read_file(f), error = function(e) NA_character_)
  if (is.na(html_txt)) { cli_progress_update(); next }

  aff_map  <- parse_affiliations(html_txt)
  auth_tbl <- parse_authors_json(html_txt, aff_map)

  if (nrow(auth_tbl) > 0) {
    auth_tbl$pii <- pii
    all_rows[[i]] <- auth_tbl
    first_aff[i]  <- auth_tbl$affiliation[1] %||% NA_character_
  }
  cli_progress_update()
}
cli_progress_done()

author_aff <- bind_rows(all_rows)
cli_alert_success("Parsed {nrow(author_aff)} author-affiliation rows from {length(html_files)} files")
cli_alert_info("Authors with affiliation: {sum(!is.na(author_aff$affiliation))} / {nrow(author_aff)}")

# ── Map PII → abstract_id ─────────────────────────────────────────────────────
# DOI contains the PII: 10.1016/j.jmig.2012.08.010 → pii S1553465012003433
#' Read the ScienceDirect article number (PII) from a link
#'
#' Needs a link that contains `pii/`. A plain DOI gives NA.
#' @param doi Link to the article.
#' @return The article number, or NA.
#' @noRd
pii_from_doi <- function(doi) {
  m <- str_match(doi, "pii/([A-Za-z0-9]+)")
  if (!is.na(m[1, 2])) return(m[1, 2])
  NA_character_
}

pii_map <- abstracts |>
  mutate(
    pii_from_url = str_match(coalesce(article_url, ""), "pii/([A-Za-z0-9]+)")[, 2],
    pii_from_doi = str_match(coalesce(doi, ""), "pii/([A-Za-z0-9]+)")[, 2],
    pii = coalesce(pii_from_url, pii_from_doi)
  ) |>
  filter(!is.na(pii)) |>
  distinct(pii, .keep_all = TRUE) |>
  select(abstract_id, pii)

author_aff_mapped <- author_aff |>
  left_join(pii_map, by = "pii") |>
  relocate(abstract_id, pii)

write_csv(author_aff_mapped, out_path)
cli_alert_success("Wrote {out_path} ({nrow(author_aff_mapped)} rows)")

# ── Abstract-level affiliation table ──────────────────────────────────────────
union_out <- here("data", "processed", "abstract_affiliations.csv")

union_rows <- lapply(seq_len(nrow(pii_map)), function(i) {
  f <- file.path(cache_dir, paste0(pii_map$pii[i], ".html"))
  if (!file.exists(f)) return(NULL)
  txt <- paste(readLines(f, warn = FALSE), collapse = "")
  v <- parse_affiliations_union(txt)
  if (!length(v)) return(NULL)
  tibble(abstract_id = pii_map$abstract_id[i],
         n_affiliations = length(v),
         affiliations = paste(v, collapse = " | "))
})
abstract_aff <- bind_rows(union_rows)
write_csv(abstract_aff, union_out)
cli_alert_success(
  "Wrote {union_out} ({nrow(abstract_aff)} of {nrow(pii_map)} abstracts, \
   {round(100 * nrow(abstract_aff) / nrow(pii_map), 1)}%)")

# ── Backfill affiliation_raw in abstracts_cleaned.csv ─────────────────────────
first_author_aff <- author_aff_mapped |>
  filter(position == 1, !is.na(abstract_id), !is.na(affiliation)) |>
  distinct(abstract_id, .keep_all = TRUE) |>
  select(abstract_id, affiliation_raw_new = affiliation)

n_before <- sum(!is.na(abstracts$affiliation_raw) & nchar(abstracts$affiliation_raw) > 2)

abstracts_updated <- abstracts |>
  left_join(first_author_aff, by = "abstract_id") |>
  mutate(
    affiliation_raw = if_else(
      !is.na(affiliation_raw_new) & (is.na(affiliation_raw) | nchar(affiliation_raw) < 3),
      affiliation_raw_new, affiliation_raw
    )
  ) |>
  select(-affiliation_raw_new)

n_after <- sum(!is.na(abstracts_updated$affiliation_raw) & nchar(abstracts_updated$affiliation_raw) > 2)
cli_alert_success("affiliation_raw: {n_before} → {n_after} / {nrow(abstracts)} ({round(n_after/nrow(abstracts)*100,1)}%)")

write_csv(abstracts_updated, abstracts_path)
cli_alert_success("Updated abstracts_cleaned.csv")

# ── Coverage by year ───────────────────────────────────────────────────────────
abstracts_updated |>
  group_by(congress_year) |>
  summarise(
    n = n(),
    has_aff = sum(!is.na(affiliation_raw) & nchar(affiliation_raw) > 2),
    pct = round(has_aff / n * 100, 1),
    .groups = "drop"
  ) |> print()
