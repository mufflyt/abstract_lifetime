# 02_clean_abstracts.R - define the cohort and clean titles and authors
#
# The only step that removes abstracts from the study: 48 videos, which takes
# 1,154 presentations to the cohort of 1,106. It then
#   1. removes session numbers from titles and normalizes them for comparison
#   2. splits the author list, and leaves the last author empty when ScienceDirect cut the list short
#   3. builds `abstract_text` and picks ten keywords from it
#   4. derives the study characteristics used as covariates.
#
# For 2012 to 2018 the text arrives later, in steps 2b and 2c, so
# R/02d_rederive_predictors.R repeats part 4 once it is there.
#
# Reads:  config.yml, data/processed/abstracts_parsed.csv
# Writes: data/processed/abstracts_cleaned.csv
# Needs:  nothing else
# Run:    Rscript R/02_clean_abstracts.R

library(here)
library(readr)
library(dplyr)
library(stringr)
library(purrr)
library(cli)
library(digest)

source(here("R", "utils_text.R"))

cfg <- config::get(file = here("config.yml"))
#' Use `b` when `a` is NULL or empty
#' @param a Value to use when there is one.
#' @param b Value to use otherwise.
#' @return `a` or `b`.
#' @noRd
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

cli_h2("Cleaning Abstracts")

# Load parsed abstracts
parsed_path <- here("data", "processed", "abstracts_parsed.csv")
if (!file.exists(parsed_path)) {
  stop("No parsed abstracts found. Run 01b_parse_web.R or 01_parse_pdf.R first.")
}
abstracts <- read_csv(parsed_path, show_col_types = FALSE)
cli_alert_info("Loaded {nrow(abstracts)} abstracts")

# --- Filter out video presentations ---
# Study focuses on oral presentations only. Video abstracts (2022: 10, 2023: 38)
# are a different presentation format and excluded per study protocol.
# NAs (e.g., 2018 where tagger failed) are assumed Oral since pre-2022
# congresses had no video section.
if ("session_type" %in% names(abstracts)) {
  abstracts <- abstracts |>
    mutate(session_type = if_else(is.na(session_type), "Oral", session_type)) |>
    filter(session_type != "Video")
  cli_alert_info("After excluding video presentations: {nrow(abstracts)} abstracts")
}

# --- Normalize titles ---
cli_alert_info("Normalizing titles...")
abstracts <- abstracts |>
  mutate(
    # Strip "N - " / "N – " session-number prefixes (2013, 2017, 2018, 2021 congresses)
    title = stringr::str_remove(title, "^[0-9]+\\s+[-\u2013]\\s*"),
    title_normalized = vapply(title, normalize_title, character(1))
  )

# --- Parse and normalize author names ---
cli_alert_info("Parsing author names...")
abstracts <- abstracts |>
  mutate(
    # Split raw author string into individual names
    # ScienceDirect format: "FI LastName, FI LastName, ..." (e.g., "J Hayden, M Milla")
    # Also handles "... Name" ellipsis format
    authors_truncated = map_lgl(authors_raw, function(raw) {
      if (is.na(raw) || raw == "") return(FALSE)
      str_detect(raw, "\\.{2,}")
    }),
    authors_list = map(authors_raw, function(raw) {
      if (is.na(raw) || raw == "") return(character(0))
      raw <- str_remove_all(raw, "\\b(MD|DO|PhD|MPH|MS|FACOG|FACS|MSCR|DrPH|MHS|MBA|RN|BSN)\\b")
      raw <- str_remove_all(raw, "\\d+")  # Remove superscript numbers
      raw <- str_remove(raw, "^\\.{3}\\s*")  # Remove leading "... "
      raw <- str_remove(raw, ",\\s*\\.{3}\\s*$")  # Remove trailing ", ..."
      # Split on commas — handles "FI Last, FI Last" format
      names <- str_split(raw, ",")[[1]]
      names <- str_squish(names)
      # Remove ellipsis entries
      names <- names[!str_detect(names, "^\\.\\.")]
      names <- names[nchar(names) > 1]
      names
    }),
    author_count = map_int(authors_list, length),
    author_name_first = map_chr(authors_list, ~ if (length(.x) > 0) .x[1] else NA_character_),
    # When ScienceDirect truncates the list ("Smith, Jones, ..."), the last
    # visible author is NOT the true last author. Set NA to avoid false
    # last-author scoring credit for truncated lists.
    author_name_last = map2_chr(authors_list, authors_truncated, function(nms, trunc) {
      if (trunc) return(NA_character_)
      if (length(nms) > 1) nms[length(nms)] else if (length(nms) == 1) nms[1] else NA_character_
    }),
    first_author_normalized = vapply(author_name_first, normalize_author, character(1)),
    last_author_normalized = vapply(author_name_last, normalize_author, character(1)),
    all_authors_normalized = map(authors_list, normalize_authors)
  )

# --- Ensure structured section columns exist ---
section_cols <- c("abstract_objective", "abstract_design", "abstract_setting",
                  "abstract_patients_participants", "abstract_intervention",
                  "abstract_measurements", "abstract_conclusion")
for (col in section_cols) {
  if (!col %in% names(abstracts)) abstracts[[col]] <- NA_character_
}
if (!"abstract_full_text" %in% names(abstracts)) abstracts$abstract_full_text <- NA_character_

# --- Build full abstract text for semantic similarity ---
abstracts <- abstracts |>
  mutate(
    abstract_text = pmap_chr(list(
      abstract_objective, abstract_design, abstract_setting,
      abstract_patients_participants, abstract_intervention,
      abstract_measurements, abstract_conclusion, abstract_full_text
    ), function(obj, des, set, pat, int, meas, conc, full) {
      parts <- c(obj, des, set, pat, int, meas, conc)
      parts <- parts[!is.na(parts)]
      if (length(parts) > 0) return(paste(parts, collapse = " "))
      # Fall back to full text if no structured sections
      if (!is.na(full) && nchar(full) > 20) return(full)
      NA_character_
    })
  )

# --- Extract keywords ---
cli_alert_info("Extracting keywords...")
keywords_list <- extract_keywords(abstracts$abstract_text, top_n = 10)
abstracts$keywords <- keywords_list

# --- Ensure optional columns exist ---
if (!"affiliation_raw" %in% names(abstracts)) abstracts$affiliation_raw <- NA_character_
if (!"abstract_design" %in% names(abstracts)) abstracts$abstract_design <- NA_character_
if (!"abstract_patients_participants" %in% names(abstracts)) abstracts$abstract_patients_participants <- NA_character_

# --- Derive predictor variables ---
cli_alert_info("Deriving predictor variables...")

# Use abstract_full_text or title for text-based detection when structured fields are missing
abstracts <- abstracts |>
  mutate(
    search_text = coalesce(abstract_full_text, abstract_text, title, ""),

    # RCT detection from Design field or full text
    is_rct = str_detect(
      tolower(coalesce(abstract_design, search_text, "")),
      "randomi[sz]ed|rct|random\\s+alloc"
    ),

    # Sample size extraction from Patients field or full text
    sample_size = map_dbl(coalesce(abstract_patients_participants, search_text), function(text) {
      if (is.na(text) || text == "") return(NA_real_)
      # Helper: filter out year-like numbers (1900-2099)
      drop_years <- function(nums) nums[nums < 1900 | nums > 2099]
      # Look for numbers preceded by n=, N=, or common patterns
      nums <- str_extract_all(text, "(?:n\\s*=\\s*|N\\s*=\\s*|total of\\s+|included\\s+)(\\d[\\d,]*)")[[1]]
      if (length(nums) > 0) {
        num_str <- str_extract(nums[1], "\\d[\\d,]*")
        val <- as.numeric(str_remove_all(num_str, ","))
        if (length(drop_years(val)) > 0) return(val)
      }
      # Fallback: largest number in text, excluding years and long IDs
      # (NCT trial IDs, DOI fragments, page numbers ≥ 5 digits are not sample sizes)
      raw_strs <- str_extract_all(text, "\\d+")[[1]]
      raw_strs <- raw_strs[nchar(raw_strs) <= 5]   # drop 6+-digit IDs
      all_nums <- as.numeric(raw_strs)
      all_nums <- all_nums[!is.na(all_nums) & all_nums > 1]
      all_nums <- drop_years(all_nums)
      if (length(all_nums) > 0) return(max(all_nums))
      NA_real_
    }),

    # Academic center detection from affiliation, authors, or abstract text
    is_academic = str_detect(
      tolower(coalesce(affiliation_raw, "", "")),
      "university|medical school|academic|teaching hospital|school of medicine"
    ) | str_detect(
      tolower(coalesce(search_text, "")),
      "\\buniversity\\b|\\bacademic\\b|teaching hospital|school of medicine|tertiary.*center|residency|fellowship"
    ),

    # US-based detection from affiliation, authors, or abstract text
    is_us_based = str_detect(
      tolower(paste(coalesce(affiliation_raw, ""), coalesce(search_text, ""))),
      paste0("\\b(", paste(c(
        tolower(state.name), tolower(state.abb), "united states", "usa",
        "new york", "los angeles", "chicago", "houston", "boston",
        "philadelphia", "san francisco", "seattle", "pittsburgh",
        "cleveland clinic", "mayo clinic", "johns hopkins",
        "columbia university", "stanford", "harvard", "yale",
        "duke", "emory", "vanderbilt", "cedars-sinai"
      ), collapse = "|"), ")\\b")
    )
  )

# --- Structured variable extraction (Cochrane MR000005) ---
abstracts <- abstracts |>
  mutate(
    search_text_lc = tolower(coalesce(search_text, abstract_full_text, "")),
    study_design = case_when(
      is_rct ~ "rct",
      str_detect(search_text_lc, "systematic review|meta-analysis|scoping review|narrative review|umbrella review") ~ "systematic_review",
      str_detect(search_text_lc, "prospective\\s+(cohort|observational|study|trial|longitudinal|database|registry|analysis)") ~ "prospective_cohort",
      str_detect(search_text_lc, paste0(
        "retrospective\\s+(cohort|review|chart|analysis|study|database|case)",
        "|chart review|database (study|analysis|review)|medical record review",
        "|retrospective analysis|reviewed.*charts|reviewed.*records",
        "|retrospective.*review of"
      )) ~ "retrospective_cohort",
      str_detect(search_text_lc, "case-control|case control") ~ "case_control",
      str_detect(search_text_lc, "case (series|report)|single.?case|video (presentation|case|demonstration)") ~ "case_series",
      str_detect(search_text_lc, "cross-sectional|cross sectional|survey|questionnaire") ~ "cross_sectional",
      str_detect(search_text_lc, "quality improvement|qi project|pdsa cycle") ~ "quality_improvement",
      str_detect(search_text_lc, "cost.?(effectiveness|analysis|benefit|utility)|economic (analysis|evaluation)") ~ "cost_analysis",
      str_detect(search_text_lc, "simulation|cadaver|bench.?top|dry lab|wet lab|ex.?vivo|animal model|porcine") ~ "simulation_lab",
      str_detect(search_text_lc, "validation (study|of)|validate[ds]?\\b|psychometric|reliability|accuracy") ~ "validation",
      str_detect(search_text_lc, "\\b(nsqip|acs-nsqip|acsnsqip|hcup|nis|nrd|seer|ncdb|national.*database|nationwide.*database|sart|puf)\\b") ~ "retrospective_cohort",
      str_detect(search_text_lc, "cohort study|cohort analysis|longitudinal study") ~ "prospective_cohort",
      str_detect(search_text_lc, "descriptive study|descriptive analysis") ~ "cross_sectional",
      TRUE ~ "other"
    ),
    is_multicenter = str_detect(search_text_lc,
      "multi-?center|multi-?site|multi-?institutional|\\d+\\s+(center|site|institution|hospital)s?\\b"),
    has_funding = str_detect(search_text_lc,
      "funded by|grant|supported by|\\bnih\\b|\\bnichd\\b|foundation|sponsor|funding"),
    stat_sig_reported = str_detect(search_text_lc,
      "p\\s*[<=]\\s*0\\.|confidence interval|odds ratio|hazard ratio|relative risk|\\bci\\b.*\\d"),

    # Numeric results present in measurements/conclusion (p-values, ORs, percentages)
    has_numeric_results = str_detect(
      tolower(coalesce(abstract_measurements, abstract_conclusion, "")),
      "\\d+\\.\\d|p\\s*[<=]|\\bor\\b\\s|\\bhr\\b\\s|\\brr\\b\\s|\\d+%|\\bci\\b"),

    # Database study (administrative/national database as data source)
    is_database_study = str_detect(search_text_lc,
      "\\bnsqip\\b|\\bacs-nsqip\\b|\\bhcup\\b|\\bnis\\b|\\bnrd\\b|\\bseer\\b|\\bncdb\\b|\\bsart\\b|\\bpuf\\b|\\bnational inpatient\\b|\\bnationwide.*database\\b|\\bnational.*database\\b|\\bamerican college of surgeons.*quality\\b|\\bpremier\\b|\\bmarketscan\\b|\\btrinetx\\b"),

    # Industry involvement (device/pharma company names in text)
    has_industry = str_detect(search_text_lc,
      "intuitive surgical|medtronic|ethicon|hologic|cooper surgical|myovant|abbvie|allergan|bayer|merck|pfizer|stryker|karl storz|olympus|applied medical|conceptus|novadaq|lumenis|gynesonics|acessa|sonata|minerva|\\bnovure\\b|\\bcoloplast\\b"),

    # Trial registration number (NCT or ISRCTN)
    has_trial_registration = str_detect(search_text_lc,
      "nct\\d{5,}|isrctn\\d+|clinicaltrials\\.gov|trial regist"),

    # IRB / ethics statement
    has_irb_statement = str_detect(search_text_lc,
      "\\birb\\b|institutional review board|ethics committee|ethical approval|ethically approved|exempt.*review|human subjects"),

    # Abstract word count (from full text)
    abstract_word_count = sapply(strsplit(coalesce(abstract_full_text, abstract_text, ""), "\\s+"),
                                 function(x) sum(nchar(x) > 0)),

    # Research category (mutually exclusive, priority order)
    research_category = case_when(
      str_detect(search_text_lc, "\\bcell\\b|molecular|protein|gene\\b|expression|pathway|receptor|histolog|tissue|\\bin vitro\\b|\\bin vivo\\b|biomarker") ~ "basic_science",
      str_detect(search_text_lc, "simulation|training|curriculum|learner|education|teaching|\\bvr\\b|virtual reality|warm.?up|\\bosce\\b") & study_design != "rct" ~ "education",
      str_detect(search_text_lc, "quality improvement|\\bqi\\b|compliance|safety culture|\\beras\\b|enhanced recovery|protocol implement|checklist|bundle") ~ "quality_improvement",
      str_detect(search_text_lc, "cost|utilization|disparit|access|insurance|medicaid|medicare|socioeconomic|equity|racial|ethnic|rural|urban|readmission|length of stay") ~ "health_services",
      str_detect(search_text_lc, "robot|davinci|da vinci|\\bai\\b|artificial intelligence|machine learning|deep learning|computer vision|instrument|device|platform") ~ "device_technology",
      str_detect(search_text_lc, "patient|surgery|procedure|operative|clinical|outcome|complication|surgical") ~ "clinical",
      TRUE ~ "other"
    ),

    # Primary procedure (most specific wins)
    primary_procedure = case_when(
      str_detect(search_text_lc, "sacrocolpopex|sacrocervicopex") ~ "sacrocolpopexy",
      str_detect(search_text_lc, "myomectom") ~ "myomectomy",
      str_detect(search_text_lc, "hysterectom") ~ "hysterectomy",
      str_detect(search_text_lc, "endometrios") ~ "endometriosis",
      str_detect(search_text_lc, "oophorectom|salpingo|adnex") ~ "adnexal_surgery",
      str_detect(search_text_lc, "sling|incontinence|prolapse|pelvic organ") ~ "pelvic_floor",
      str_detect(search_text_lc, "steriliz|tubal|essure") ~ "sterilization",
      str_detect(search_text_lc, "ectopic|pregnancy") ~ "ectopic_pregnancy",
      str_detect(search_text_lc, "cerclage|cervical insuff") ~ "cerclage",
      str_detect(search_text_lc, "fibroid|leiomyoma|uterine artery") ~ "fibroids",
      str_detect(search_text_lc, "cancer|malignan|oncolog|staging|sentinel") ~ "gynecologic_oncology",
      TRUE ~ NA_character_
    )
  ) |>
  select(-search_text_lc)

cli_alert_info("Study design: {paste(names(table(abstracts$study_design)), table(abstracts$study_design), sep='=', collapse=', ')}")
cli_alert_info("Multicenter: {sum(abstracts$is_multicenter, na.rm=TRUE)} | Funded: {sum(abstracts$has_funding, na.rm=TRUE)} | Stat sig reported: {sum(abstracts$stat_sig_reported, na.rm=TRUE)}")
cli_alert_info("Numeric results: {sum(abstracts$has_numeric_results, na.rm=TRUE)} | Database study: {sum(abstracts$is_database_study, na.rm=TRUE)} | Industry: {sum(abstracts$has_industry, na.rm=TRUE)}")
cli_alert_info("Trial registration: {sum(abstracts$has_trial_registration, na.rm=TRUE)} | IRB statement: {sum(abstracts$has_irb_statement, na.rm=TRUE)}")

# --- Result positivity classification (Cochrane MR000005) ---
# Scan multiple text fields in priority order: conclusion > measurements/results
# > full text. Many AAGL abstracts lack a structured conclusion but have
# results in abstract_measurements or abstract_full_text.
source(here("R", "utils_positivity.R"))
abstracts <- abstracts |>
  mutate(
    .positivity_text = coalesce(
      if_else(nchar(coalesce(abstract_conclusion, "")) >= 20,
              abstract_conclusion, NA_character_),
      if_else(nchar(coalesce(abstract_measurements, "")) >= 20,
              abstract_measurements, NA_character_),
      if_else(nchar(coalesce(abstract_full_text, "")) >= 30,
              abstract_full_text, NA_character_)
    ),
    result_positivity = vapply(
      .positivity_text,
      classify_result_positivity, character(1)
    )
  ) |>
  select(-.positivity_text)
cli_alert_info("Result positivity: {paste(names(table(abstracts$result_positivity)), table(abstracts$result_positivity), sep='=', collapse=', ')}")

# --- Abstract hash for dedup ---
abstracts <- abstracts |>
  mutate(
    abstract_hash = map2_chr(title, author_name_first, ~ {
      if (is.na(.x)) return(NA_character_)
      digest::digest(paste0(normalize_title(.x), "|",
                            normalize_author(.y %||% "")), algo = "md5")
    })
  )

# --- Validation ---
cli_alert_info("Validating...")
n_missing_title <- sum(is.na(abstracts$title) | nchar(abstracts$title) < 5)
n_missing_author <- sum(is.na(abstracts$first_author_normalized))

if (n_missing_title > 0) cli_alert_warning("{n_missing_title} abstracts with missing/short titles")
if (n_missing_author > 0) cli_alert_warning("{n_missing_author} abstracts with missing first author")

# Save
out_path <- here("data", "processed", "abstracts_cleaned.csv")
# Convert list columns for CSV
abstracts_save <- abstracts |>
  mutate(
    keywords_str = map_chr(keywords, ~ paste(.x, collapse = "; ")),
    all_authors_str = map_chr(all_authors_normalized, ~ paste(.x[!is.na(.x)], collapse = "; "))
  ) |>
  select(-keywords, -all_authors_normalized, -authors_list,
         -any_of("search_text"))

write_csv(abstracts_save, out_path)
cli_alert_success("Saved {nrow(abstracts_save)} cleaned abstracts to {out_path}")

# Summary stats
cli_h3("Summary")
cli_alert_info("Total abstracts: {nrow(abstracts)}")
cli_alert_info("RCTs: {sum(abstracts$is_rct, na.rm = TRUE)}")
cli_alert_info("Academic: {sum(abstracts$is_academic, na.rm = TRUE)}")
cli_alert_info("US-based: {sum(abstracts$is_us_based, na.rm = TRUE)}")
cli_alert_info("Median sample size: {median(abstracts$sample_size, na.rm = TRUE)}")
