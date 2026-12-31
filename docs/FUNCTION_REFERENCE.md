<!-- GENERATED FILE. Do not edit by hand.
     Source: the roxygen comments in R/, scripts/ and shiny/
     Regenerate: Rscript scripts/build_function_reference.R -->

# Function reference

240 functions: 74 shared ones, listed first, and 166 helpers that serve a single step.

The full description of a function stands above it in the source: every
argument, what comes back, and at least three worked examples with their
output. `tests/testthat/test-function_docs.R` runs the examples, so the
output shown is what the code returns. Examples that ask PubMed or another
public service are the exception, and say so.

This repository is a set of scripts, not an installed package, so `?name`
does not work. Load a file with `source()` before calling its functions:

```r
source(here::here("R", "utils_text.R"))
jaccard_similarity("Fibroids and fertility", "Fertility and fibroids")
#> [1] 1
```

## Shared functions

### Titles, author names and keywords

**`normalize_title(title)`**

Converts a title to lowercase, removes all non-alphanumeric characters (replacing them with spaces), and collapses runs of whitespace.

- **Returns:** Character scalar. Lowercase, punctuation-free, whitespace-normalized title string.
- **Source:** `R/utils_text.R`, with 3 worked examples

**`normalize_author(name)`**

Converts a wide variety of author name formats (Last-First, First-Last, initials-last, particles) into the canonical `"lastname fi"` form (lowercase last name + uppercase first initial).

- **Returns:** Character scalar in `"lastname fi"` format (e.g., `"smith J"`, `"van der berg A"`), or `NA_character_` for `NA` or empty input.
- **Source:** `R/utils_text.R`, with 4 worked examples

**`normalize_authors(names_vec)`**

Vectorized wrapper around `normalize_author()` that applies name normalization to each element of a character vector.

- **Returns:** Character vector of the same length as `names_vec`, with each element normalized to `"lastname fi"` format (or `NA_character_` for missing/empty elements).
- **Source:** `R/utils_text.R`, with 3 worked examples

**`extract_keywords(texts, top_n)`**

Tokenizes a list of abstract texts, removes stopwords, and returns the top `top_n` highest-frequency (term-frequency) keywords for each document.

- **Returns:** A list of character vectors, one per input element.
- **Source:** `R/utils_text.R`, with 3 worked examples

**`jaccard_similarity(a, b)`**

Computes the Jaccard index (intersection over union) between the unique word-token sets of two strings after applying `normalize_title()`.

- **Returns:** Numeric scalar in `[0, 1]`. Returns `0` if either input is `NA` or if either normalized token set is empty.
- **Source:** `R/utils_text.R`, with 3 worked examples

**`distinctive_phrase(title, n_words)`**

Extracts a consecutive window of `n_words` tokens from a normalized title, preferring windows that avoid generic leading terms.

- **Returns:** Character scalar. A space-separated phrase of up to `n_words` tokens.
- **Source:** `R/utils_text.R`, with 3 worked examples

**`abstract_hash(title, first_author)`**

Generates a stable MD5 fingerprint by concatenating the normalized title and normalized first-author name.

- **Returns:** Character scalar. A 32-character lowercase hexadecimal MD5 digest.
- **Source:** `R/utils_text.R`, with 3 worked examples

### Searching PubMed

**`rate_limited_search(query, retmax, cfg)`**

Submits a PubMed search query via `rentrez` while respecting NCBI's API rate limits (3 requests/second without an API key, up to 10/second with one).

- **Returns:** An `entrez_search` result object (from `rentrez`) with `ids` and `count` fields, or `NULL` on error (a warning is emitted and the function sleeps 1 second before returning).
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`fetch_pubmed_details(pmids, cfg)`**

Retrieves full PubMed article metadata (title, authors, journal, date, DOI, keywords, publication types) for a vector of PMIDs.

- **Returns:** A `tibble` with one row per PMID, combining all batch results.
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`parse_pubmed_xml(xml_text)`**

Parses raw PubMed XML (as returned by `rentrez::entrez_fetch()`) and coerces each `PubmedArticle` node into a one-row tibble, then combines all rows into a single tibble.

- **Returns:** A `tibble` with columns: `pmid`, `pub_title`, `pub_abstract`, `pub_first_author`, `pub_last_author`, `pub_all_authors`, `pub_journal`, `pub_journal_abbrev`, `pub_volume`, `pub_issue`, `pub_year`, `pub_month`, `pub_day`, `pub_doi`, `pub_keywords`, `pub_types`.
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`fetch_pubmed_xml(pmid, cache_dir, delay)`**

Retrieves the PubMed XML record for a single PMID, using a local disk cache to avoid redundant API calls.

- **Returns:** Character scalar. Raw XML string on success, or `NA_character_` if the fetch fails.
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`build_date_filter(cfg)`**

Constructs the `[PDAT]` Entrez date filter expression from config values, followed by a clause meant to leave out letters, comments, editorials, errata and retraction notices.

- **Returns:** Character scalar of the form `"YYYY/MM/DD:YYYY/MM/DD[PDAT] AND NOT (...)"`.
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`is_supplement_article(details_row, cfg)`**

Identifies PubMed articles that belong to the AAGL conference supplement issue of the Journal of Minimally Invasive Gynecology (JMIG) so they can be excluded from publication matches.

- **Returns:** Logical scalar. `TRUE` if the article is from the JMIG supplement issue defined in config; `FALSE` otherwise.
- **Source:** `R/utils_pubmed.R`, with 4 worked examples

**`build_search_strategies(abstract_row, cfg)`**

Builds up to six complementary PubMed Entrez query strings for a single abstract row, covering different combinations of title words, author names, keywords, and distinctive phrase fragments.

- **Returns:** Named character list with up to six elements: `title`, `first_author`, `last_author`, `author_keywords`, `title_fragment`, `author_broad`.
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`search_abstract(abstract_row, cfg)`**

Runs each query returned by `build_search_strategies()` against PubMed and aggregates the resulting PMIDs into a deduplicated tibble that records which strategies found each candidate.

- **Returns:** A `tibble` with columns: `pmid` (character), `strategies` (semicolon-separated strategy names that returned this PMID), `n_strategies` (integer), `first_query` (the query text of the first strategy that found this PMID).
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

### Searching the four other indexes

**`search_crossref(title, max_results, date_start, date_end)`**

Queries the CrossRef REST API using bibliographic title search and returns a tidy tibble of candidate publications with DOI, authors, journal, year, and abstract text.

- **Returns:** A `tibble` with columns: `doi`, `cr_title`, `cr_first_author`, `cr_last_author`, `cr_all_authors`, `cr_journal`, `cr_abstract`, `cr_year`, `cr_month`, `source` (always `"crossref"`).
- **Source:** `R/utils_crossref.R`, with 3 worked examples

**`search_openalex(title, first_author, max_results, date_start, date_end)`**

Queries the OpenAlex API using up to two complementary search strategies (keywords-only and author-plus-keywords) and returns a deduplicated tibble of candidate publications.

- **Returns:** A `tibble` with columns: `oa_id`, `pmid`, `doi`, `oa_title`, `oa_first_author`, `oa_last_author`, `oa_all_authors`, `oa_journal`, `oa_year`, `oa_pub_date`, `oa_affiliation`, `oa_country`, `oa_strategy`, `source` (`"openalex"`).
- **Source:** `R/utils_crossref.R`, with 3 worked examples

**`search_europmc(title, first_author, max_results, year_start, year_end)`**

Queries the Europe PMC REST API using up to three complementary strategies and returns a deduplicated tibble of candidate publications.

- **Returns:** A `tibble` with columns: `pmid`, `doi`, `epmc_title`, `epmc_first_author`, `epmc_journal`, `epmc_year`, `epmc_abstract`, `epmc_strategy`, `source` (`"europmc"`).
- **Source:** `R/utils_crossref.R`, with 3 worked examples

**`search_semantic_scholar(title, first_author, max_results, year_start, year_end)`**

Queries the Semantic Scholar Graph API bulk-search endpoint using keyword strategies and returns a deduplicated tibble of candidate publications with PMIDs extracted from external identifiers.

- **Returns:** A `tibble` with columns: `s2_id`, `pmid`, `doi`, `s2_title`, `s2_first_author`, `s2_last_author`, `s2_all_authors`, `s2_journal`, `s2_year`, `s2_pub_date`, `s2_strategy`, `source` (`"semantic_scholar"`).
- **Source:** `R/utils_crossref.R`, with 3 worked examples

### Searching OpenAlex by author

**`search_openalex_by_author(title, first_author, last_author, max_first_author, max_last_author, date_start, date_end, fetch_works, verbose)`**

Looks for papers with the abstract's first author, and then its last author, in OpenAlex's author field, and at least one of the title's main words in the paper's title.

- **Returns:** A tibble with one row per paper: `oa_id`, `pmid`, `doi`, `oa_title`, `oa_first_author`, `oa_last_author`, `oa_all_authors`, `oa_journal`, `oa_year`, `oa_pub_date`, `oa_strategy` and `source`.
- **Source:** `R/utils_openalex_author.R`, with 3 worked examples

### Adding search results to the candidate pool

**`merge_candidate_source(source_candidates, candidate_pool, cfg, source_label, fetch_details, is_supplement, verbose)`**

Takes the papers a supplementary search found, looks up the PubMed record of each paper that is new for its abstract, removes records of the congress supplement itself, and appends the rest to the candidate pool.

- **Returns:** A tibble: the pool with the new candidates added, one row per abstract and PMID, every column stored as character.
- **Source:** `R/utils_candidate_merge.R`, with 3 worked examples

### Scoring a candidate paper

**`score_match(abstract, candidate, cfg)`**

Computes a multi-component match score comparing a candidate PubMed publication to a conference abstract.

- **Returns:** Named list with component scores and a `total` field: `title_sim`, `title_points`, `abstract_semantic`, `abstract_points`, `first_author_points`, `last_author_points`, `coauthor_points`, `author_team_bonus`, `journal_points`, `keyword_points`, `date_points`, `no_text_penalty`, `total`.
- **Source:** `R/utils_scoring.R`, with 3 worked examples

**`compute_text_similarity(text_a, text_b)`**

Computes a cosine similarity score between two text strings using term- frequency vectors over a shared vocabulary, after removing stopwords and short tokens.

- **Returns:** Numeric scalar in `[0, 1]`. Returns `0` when either input is `NA`, when all tokens are removed by the stopword filter, or when either TF vector has zero norm.
- **Source:** `R/utils_scoring.R`, with 3 worked examples

**`classify_match(score, cfg, has_text_evidence, pre_conference)`**

Maps a numeric match score to a Cochrane-aligned match-confidence category.

- **Returns:** Character scalar. One of `"definite"`, `"probable"`, `"possible"`, `"no_match"`, or `"excluded"`.
- **Source:** `R/utils_scoring.R`, with 4 worked examples

**`score_abstract_candidates(abstract_row, candidates_df, cfg)`**

Applies `score_match()` to every candidate publication in `candidates_df`, selects the highest-scoring candidate, and returns its classification alongside score details for all candidates.

- **Returns:** A `tibble` with one row containing: `abstract_id`, `best_pmid`, `best_score`, `classification`, `has_tie`, `n_candidates`, `score_details`.
- **Source:** `R/utils_scoring.R`, with 3 worked examples

### Deciding whether an abstract was published

**`dedup_decisions_for_analysis(decisions)`**

Reduce the decision log to one row per abstract.

- **Returns:** A tibble with the columns of `decisions` and one row per `abstract_id`.
- **Source:** `R/utils_decisions.R`, with 3 worked examples

**`assign_final_published(results, decisions_deduped)`**

Assign final publication status.

- **Returns:** `results` with `manual_decision`, `manual_pmid`, `final_published` (logical) and `final_pmid`, the reviewer's PMID where there is one and the algorithm's otherwise.
- **Source:** `R/utils_decisions.R`, with 4 worked examples

**`publication_rate_summary(results_with_fp)`**

Summarise the publication rate and its denominator.

- **Returns:** One-row tibble: n_cohort, n_pending, n_evaluated, n_published, n_not_published, publication_rate.
- **Source:** `R/utils_decisions.R`, with 3 worked examples

**`apply_pre_congress_exclusion(results)`**

Apply the pre-congress exclusion to an already-assigned outcome.

- **Returns:** The same table with `final_published` set FALSE wherever the credited publication predates the congress.
- **Source:** `R/utils_decisions.R`, with 3 worked examples

**`adopt_analysis_outcome(results, fad_path)`**

Adopt the outcome R/06_analyze_results.R settled on.

- **Returns:** `results` with `final_published` and `final_pmid` taken from the analytical dataset where it exists, unchanged otherwise.
- **Source:** `R/utils_decisions.R`, with 3 worked examples

### Rulings not yet in the decision log

**`compare_rulings_to_log(rulings, decision_log, verbose)`**

Compare PI rulings with the decision log.

- **Returns:** `rulings` with one added column, `observed_status`: `recorded` or `pending`.
- **Source:** `R/utils_pending_adjudications.R`, with 3 worked examples

**`project_pending_adjudications(rulings, cohort, verbose)`**

Project the publication rate once pending rulings are entered.

- **Returns:** A one-row tibble: `n_evaluated`, `n_published_committed`, `rate_committed`, `n_pending_matches`, `n_published_projected`, `rate_projected`, `ci_lower_projected`, `ci_upper_projected`.
- **Source:** `R/utils_pending_adjudications.R`, with 3 worked examples

### Counts for the flow diagram

**`derive_flow_counts(analytic_tbl, n_parsed, n_cohort, assert)`**

Derive every box in the STROBE participant-flow diagram.

- **Returns:** A named list of integers, one per box: `parsed`, `video`, `cohort`, `pending`, `evaluated`, `published`, `not_published`, `pre_congress` and `no_pub_found`.
- **Source:** `R/utils_flow_counts.R`, with 3 worked examples

### Checks and repairs of the Cox model

**`ph_variable_type(x)`**

Classify a covariate for remediation purposes.

- **Returns:** Character scalar. `"numeric"`, `"logical"`, `"factor"` or `"character"`, the names of `PH_REMEDIATION_RULES`, or `"unsupported"`.
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_identify_violators(zph, candidates, alpha)`**

Identify every PH-violating covariate.

- **Returns:** A list of three: `global_p`, the p-value of the whole model; `violators`, a character vector; and `table`, the test for each term.
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_plan_remediation(violators, data, rules)`**

Plan remediation for every violator, or refuse.

- **Returns:** A data frame with one row per violator: `variable`, `variable_type`, `remediation` (used in the production model), `sensitivity` (used in the sensitivity model, or `NA`) and `rationale`.
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_production_formula(all_terms, plan, surv_lhs)`**

Build the production remediated formula.

- **Returns:** A formula. Stops when no unstratified term would be left.
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_timevarying_formula(all_terms, plan, surv_lhs)`**

Build the time-varying sensitivity formula for numeric violators.

- **Returns:** A formula, or `NULL` when no violator takes a time-varying rule.
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_retest(fit)`**

Post-remediation PH test, where one is defined.

- **Returns:** A list of two: `global_p`, numeric or `NA`, and `status`, one of `"ok"`, `"undefined_for_tt_models"`, `"model_not_fitted"` and `"cox_zph_failed"`.
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_model_comparison(fits)`**

Model comparison that does not disappear when there are many violators.

- **Returns:** A data frame with one row per model: `model`, `aic`, `n_terms` and `delta_aic_vs_original`, which is `NA` without an `original` fit.
- **Source:** `R/utils_ph.R`, with 3 worked examples

### Congress dates

**`congress_date_lookup(cfg)`**

Converts the `congresses` list in a config object into a named `Date` vector keyed by congress year (as a character string).

- **Returns:** Named `Date` vector. Names are congress years as character strings (e.g., `"2022"`, `"2023"`); values are the corresponding conference start dates.
- **Source:** `R/utils_congresses.R`, with 3 worked examples

**`conference_date_for(congress_year, cfg)`**

Vectorized lookup that maps a vector of congress year values to their corresponding conference `Date` objects.

- **Returns:** `Date` vector of the same length as `congress_year`.
- **Source:** `R/utils_congresses.R`, with 3 worked examples

### Study design, topic and procedure

**`classify_study_design(text, is_rct)`**

Assigns a study-design category to an abstract using ordered regex rules applied to the full abstract text.

- **Returns:** Character scalar. One of `"rct"`, `"systematic_review"`, `"prospective_cohort"`, `"retrospective_cohort"`, `"case_control"`, `"case_series"`, `"cross_sectional"`, `"quality_improvement"`, `"cost_analysis"`, `"simulation_lab"`, `"validation"`, or `"other"`.
- **Source:** `R/utils_classify.R`, with 4 worked examples

**`classify_research_category(text, study_design)`**

Assigns a broad research-domain category to an abstract using keyword detection applied to the full text.

- **Returns:** Character scalar. One of `"basic_science"`, `"education"`, `"quality_improvement"`, `"health_services"`, `"device_technology"`, `"clinical"`, or `"other"`.
- **Source:** `R/utils_classify.R`, with 4 worked examples

**`classify_primary_procedure(text)`**

Identifies the dominant gynecologic surgical procedure described in an abstract using ordered keyword matching.

- **Returns:** Character scalar. One of `"sacrocolpopexy"`, `"myomectomy"`, `"hysterectomy"`, `"endometriosis"`, `"adnexal_surgery"`, `"pelvic_floor"`, `"sterilization"`, `"ectopic_pregnancy"`, `"cerclage"`, `"fibroids"`, `"gynecologic_oncology"`, or `NA_character_` if no procedure keyword is detected.
- **Source:** `R/utils_classify.R`, with 3 worked examples

### Direction of the result

**`classify_result_positivity(text)`**

Classifies the directional result of an abstract as positive, negative, neutral, or unclear using regex-based NLP pattern matching applied to conclusion or results text.

- **Returns:** Character scalar. One of `"positive"`, `"negative"`, `"neutral"`, or `"unclear"`.
- **Source:** `R/utils_positivity.R`, with 5 worked examples

### Publication types

**`canonical_pub_type(types_str)`**

Takes a semicolon-delimited string of PubMed PublicationType tags (as stored in `pub_types` after parsing PubMed XML) and collapses it to a single canonical publication-type label using a priority hierarchy.

- **Returns:** Character scalar. One of `"Review"`, `"RCT/Trial"`, `"Case Report"`, `"Editorial/Letter"`, `"Observational Study"`, or `"Journal Article"` (catch-all).
- **Source:** `R/utils_pub_types.R`, with 4 worked examples

### Practice type, subspecialty and career stage

**`is_teaching_hospital(aff)`**

Returns `TRUE` if the affiliation string contains the name of one of 2,754 ACGME-accredited teaching hospitals loaded from `data/validation/teaching_hospital_names.txt`.

- **Returns:** Logical scalar. `TRUE` if the affiliation matches at least one known teaching hospital name; `FALSE` otherwise (including when the reference list has not been loaded).
- **Source:** `R/utils_affiliation.R`, with 3 worked examples

**`classify_practice_type(aff, all_aff, country)`**

Returns a single category label describing the institutional setting of a PubMed affiliation.

- **Returns:** Character scalar. One of `"academic"`, `"community"`, `"private_practice"`, `"research_institute"`, `"military_va"`, or `NA_character_` if no signal is found.
- **Source:** `R/utils_affiliation.R`, with 5 worked examples

**`classify_subspecialty(aff)`**

Detects the primary OB/GYN subspecialty of an author based on keywords found in their institutional affiliation or department name.

- **Returns:** Character scalar. One of `"MIGS"`, `"REI"`, `"GYN_ONC"`, `"FPMRS"`, `"MFM"`, `"family_planning"`, `"general_OBGYN"`, `"obstetrics"`, `"urology"`, `"surgery_other"`, or `NA_character_` if no subspecialty keyword is detected.
- **Source:** `R/utils_affiliation.R`, with 4 worked examples

**`classify_career_stage(aff)`**

Infers whether an author is a medical student, resident, fellow, junior faculty, or senior faculty based on keywords in their affiliation string.

- **Returns:** Character scalar. One of `"resident"`, `"fellow"`, `"student"`, `"faculty_junior"`, `"faculty_senior"`, or `NA_character_` if no career-stage signal is detected.
- **Source:** `R/utils_affiliation.R`, with 3 worked examples

### States and countries

**`parse_us_state(aff)`**

Extracts a 2-letter US state or territory abbreviation from a raw PubMed affiliation string using a four-strategy waterfall: institution name lookup, spelled-out state name, 2-letter code with optional ZIP, and city name lookup.

- **Returns:** Character scalar. A 2-letter uppercase state abbreviation (e.g., `"TX"`, `"CA"`, `"DC"`) or `NA_character_` if no US state can be identified.
- **Source:** `R/utils_states.R`, with 3 worked examples

**`parse_country(aff)`**

Identifies the country of origin for a PubMed affiliation using two strategies: checking the last comma-delimited token (where country typically appears) and scanning the full string for known country names.

- **Returns:** Character scalar. A canonical country name from `.COUNTRY_CANONICAL` (e.g., `"USA"`, `"Japan"`, `"United Kingdom"`) or `NA_character_` if no country is identified.
- **Source:** `R/utils_states.R`, with 4 worked examples

**`is_us_affiliation(aff)`**

Returns a logical indicator of whether a PubMed affiliation string belongs to a US-based institution.

- **Returns:** Logical scalar. `TRUE` if the affiliation contains US signals ("USA", "United States", a parseable US state, or a trailing "US" token).
- **Source:** `R/utils_states.R`, with 3 worked examples

### ACOG districts

**`acog_district_for_state(state)`**

Maps a 2-letter US state or territory abbreviation to its corresponding ACOG district Roman numeral.

- **Returns:** Character scalar. A Roman numeral string ("I" through "XI") for recognized US/Canadian codes, "AFS" for Armed Forces Section codes, or `NA_character_` if the code is unrecognized or missing.
- **Source:** `R/utils_acog.R`, with 4 worked examples

### Reading abstracts from a PDF

**`extract_pdf_text(pdf_path)`**

Reads a PDF file and returns its text content as a character vector with one element per page, using the `pdftools` package.

- **Returns:** Character vector. Each element contains the rendered text of one page.
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`is_title_line(line)`**

Applies heuristic rules to decide whether a single PDF line represents an abstract title rather than body text or an author line.

- **Returns:** Logical scalar. `TRUE` if the line likely represents a title.
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`is_author_line(line)`**

Applies heuristic rules to decide whether a single PDF line represents author names or institutional affiliations rather than title or body text.

- **Returns:** Logical scalar. `TRUE` if the line is likely an author or affiliation line.
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`detect_section_header(line)`**

Checks whether a line begins with a recognized CONSORT/IMRAD section heading (e.g., "Objective:", "Results", "Conclusion:") and returns the canonical section name.

- **Returns:** Character scalar. The matched section name (e.g., `"Objective"`, `"Results"`, `"Conclusion"`) or `NA_character_` if the line is not a section header.
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`parse_pdf_abstracts(pages_text)`**

Iterates over extracted PDF page text and applies a four-state finite automaton to segment individual abstracts from the AAGL annual meeting supplement published in the Journal of Minimally Invasive Gynecology.

- **Returns:** A list of named lists, one per detected abstract, each with elements: `title` (character), `authors` (character), `affiliation` (character), `body` (character), `sections` (named list of section text), `page` (integer).
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`abstracts_to_df(abstracts_list)`**

Converts the list output of `parse_pdf_abstracts()` into a tidy `tibble` suitable for downstream pipeline steps.

- **Returns:** A `tibble` with columns: `abstract_id` (character, format `"AAGL2023_NNN"`), `title`, `authors_raw`, `affiliation_raw`, `abstract_objective`, `abstract_design`, `abstract_setting`, `abstract_patients_participants`, `abstract_intervention`, `abstract_measurements`, `abstract_conclusion`, `PDF_page` (integer), `source` (always `"pdf"`).
- **Source:** `R/utils_pdf.R`, with 3 worked examples

### Reading a supplement's table of contents

**`normalize_session_label(x)`**

Canonical session label for a table-of-contents heading.

- **Returns:** Character vector as long as `x`: `"Oral"`, `"Video"`, `"Poster"`, or `NA_character_` for other text and for a heading that names both oral and video sessions.
- **Source:** `R/utils_toc.R`, with 3 worked examples

**`toc_page_number(x)`**

Extract the S-page number from a line of table-of-contents text.

- **Returns:** Integer vector as long as `x`: the first S-page of each line, or `NA` where there is none.
- **Source:** `R/utils_toc.R`, with 3 worked examples

**`find_session_boundaries(lines, min_items)`**

Locate session-block boundaries in supplement table-of-contents text.

- **Returns:** A data frame with one row per session family, in page order: `section`, `heading`, `first_page`, `last_page`, `n_entries` and `sparse`, which is `TRUE` below `min_items`.
- **Source:** `R/utils_toc.R`, with 4 worked examples

### Checking downloaded supplements

**`file_sha256(path)`**

SHA-256 of a file.

- **Returns:** Character scalar. The 64-character hash, or `NA_character_` if the file is missing or unreadable.
- **Source:** `R/utils_acquisition.R`, with 3 worked examples

**`is_real_pdf(path)`**

Does this file begin with a PDF magic number?.

- **Returns:** Logical scalar. `TRUE` if the first bytes are `%PDF-`.
- **Source:** `R/utils_acquisition.R`, with 3 worked examples

**`year_from_filename(path)`**

Congress year implied by a filename.

- **Returns:** Integer vector as long as `path`: the first year from 1900 to 2099 in each file name, or `NA` where there is none.
- **Source:** `R/utils_acquisition.R`, with 3 worked examples

**`check_acquisition(paths, expected_years)`**

Check a set of raw supplement files for identity problems.

- **Returns:** A data frame with one row per problem: `severity` (`"blocker"` or `"warning"`), `year`, `file` and `problem`.
- **Source:** `R/utils_acquisition.R`, with 4 worked examples

### Checking tables against the data contract

**`build_contract_agent(df, ds, label)`**

Build a pointblank agent from config/data_contract.yml.

- **Returns:** A list of two: `agent`, a pointblank agent that has not been run, and `ids`, the name of the rule behind each step, in order.
- **Source:** `R/utils_data_contract.R`, with 3 worked examples

**`validate_data_contract(contract_path, root, report_dir)`**

Validate every dataset named in the contract.

- **Returns:** A tibble of failures, one row per failing validation step, with `dataset`, `check`, `column`, `n_failed` and `detail`.
- **Source:** `R/utils_data_contract.R`, with 3 worked examples

### Reviewer pseudonyms

**`pseudonymise_reviewer(reviewer)`**

Pseudonymise a study-staff reviewer identifier.

- **Returns:** Character vector with human identifiers replaced by stable pseudonyms and the algorithmic marker preserved.
- **Source:** `R/utils_reviewer_ids.R`, with 3 worked examples

**`reviewer_identity_patterns()`**

Identifiers that must never appear in a tracked file.

- **Returns:** Character vector of regular expressions, one per identifier.
- **Source:** `R/utils_reviewer_ids.R`, with 3 worked examples

### Data kept outside the repository

**`external_path(key, env_var, cfg)`**

Resolve an external data path without hard-coding a personal location.

- **Returns:** Character scalar. The path as it was set, with `~` expanded, or `""` when it is set nowhere.
- **Source:** `R/utils_external_paths.R`, with 3 worked examples

**`external_available(path)`**

Is an external input actually available on this machine?.

- **Returns:** Logical scalar. `FALSE` for `""` and for a path that does not exist.
- **Source:** `R/utils_external_paths.R`, with 3 worked examples

## Helpers

Used inside one file. `%||%`, defined in many of them, returns its right
side when its left side is empty.

| File | Function | What it does |
|---|---|---|
| `R/01b_parse_web.R` | `scrape_listing_page` | Scrape one page of the supplement listing Returns a list: items (XML nodesets), has_next (logical), next_url (character) |
| `R/01b_parse_web.R` | `parse_sd_item` | Parse a single article list item from ScienceDirect |
| `R/01b_parse_web.R` | `sd_pii_from_url` | Extract ScienceDirect PII from article URL for cache keying |
| `R/01b_parse_web.R` | `fetch_sd_html_cached` | Fetch HTML with disk caching + retry/backoff |
| `R/01b_parse_web.R` | `fetch_article_abstract` | Fetch structured abstract text from an individual article page |
| `R/01d_tag_session_type.R` | `tag_one_congress` | Scrape session types (Oral/Video) from a ScienceDirect supplement TOC |
| `R/01d_tag_session_type.R` | `pii_from_url` | Extract PII from a ScienceDirect article URL |
| `R/01d_tag_session_type.R` | `merge_session` | Merge session_type tags into a pipeline CSV by PII or abstract_id |
| `R/02b_backfill_abstract_text.R` | `write_backfill_coverage` | Record which abstracts the text backfill attempted |
| `R/02b_backfill_abstract_text.R` | `fetch_pubmed_by_doi` | Fetch PubMed XML for a DOI via esearch + efetch, using file cache |
| `R/02b_backfill_abstract_text.R` | `parse_abstract_from_xml` | Parse abstract text from PubMed XML string |
| `R/03c_doi_chain_search.R` | `oa_get` | Rate-limited OpenAlex GET request |
| `R/03c_doi_chain_search.R` | `find_citing_papers` | Find papers that cite a given DOI via OpenAlex reverse citation search |
| `R/03c_doi_chain_search.R` | `doi_to_pmid` | Resolve a single DOI to a PMID via OpenAlex |
| `R/03c_doi_chain_search.R` | `dois_to_pmids_batch` | Batch-resolve DOIs to PMIDs via OpenAlex |
| `R/06_analyze_results.R` | `subgroup_rate` | Publication rate within each level of one variable |
| `R/06_analyze_results.R` | `is_near_zero_var` | Is a vector near-zero-variance? |
| `R/06_analyze_results.R` | `screen_model_vars` | Screen candidate model terms and record every decision |
| `R/09_enrich_authors.R` | `parse_affiliation` | Parse a PubMed affiliation string into city, state, and country |
| `R/09_enrich_authors.R` | `parse_authors` | Parse author list from a PubMed XML record |
| `R/09b_enrich_pub_types.R` | `extract_types` | Extract PublicationType values from PubMed XML for a given PMID |
| `R/09c_author_characteristics.R` | `clean_first_name` | Clean a given name for gender inference |
| `R/09d_enrich_metrics.R` | `oa_get` | GET request to OpenAlex API with polite pool email |
| `R/09e_enrich_orcid.R` | `parse_abstract_author` | Parse an AAGL author name into last name and initials for ORCID search |
| `R/09e_enrich_orcid.R` | `is_non_medical` | Check if an ORCID role indicates a non-medical profession |
| `R/09e_enrich_orcid.R` | `infer_career_stage` | Infer career stage from ORCID role and department text |
| `R/09e_enrich_orcid.R` | `infer_subspecialty_orcid` | Infer OB/GYN subspecialty from ORCID role and department text |
| `R/09e_enrich_orcid.R` | `search_orcid` | Search the ORCID public API for a researcher by name |
| `R/09e_enrich_orcid.R` | `.orcid_get` | Fetch an ORCID API endpoint with disk caching |
| `R/09e_enrich_orcid.R` | `fetch_orcid_person` | Name and biography section of an ORCID record, or NULL |
| `R/09e_enrich_orcid.R` | `fetch_orcid_employments` | Employment section of an ORCID record, or NULL |
| `R/09e_enrich_orcid.R` | `fetch_orcid_works` | Publications section of an ORCID record, or NULL |
| `R/09f_enrich_gender_from_pubmed.R` | `parse_name` | Parse an AAGL author string into last name and initials |
| `R/09f_enrich_gender_from_pubmed.R` | `extract_institution` | First institution named in an affiliation |
| `R/09f_enrich_gender_from_pubmed.R` | `fetch_full_name` | Fetch an author's full first name from PubMed |
| `R/09f_enrich_gender_from_pubmed.R` | `clean_first` | Title-case a first name for gender lookup |
| `R/09g_gender_from_orcid.R` | `extract_first_name` | Extract first name from a cached ORCID person record |
| `R/09h_gender_from_obgyn_pubs.R` | `parse_name` | Parse an AAGL author string into last name and initials |
| `R/09h_gender_from_obgyn_pubs.R` | `fetch_obgyn_first_name` | Search PubMed OB/GYN journals for an author's full first name |
| `R/09i_gender_from_openalex.R` | `parse_name` | Split "First M Last" into a surname and initials |
| `R/09i_gender_from_openalex.R` | `display_to_first_init` | Extract first initial from an OpenAlex display name |
| `R/09i_gender_from_openalex.R` | `fetch_openalex_first_name` | Search OpenAlex for an author's full first name |
| `R/09k_gender_from_nppes.R` | `empty_out` | The output table with no rows, for when the registry is unavailable |
| `R/10_npi_matching.R` | `normalize_dashes` | Normalize Unicode dashes/hyphens to ASCII |
| `R/10e_merge_demographics.R` | `read_sidecar` | Read a sidecar CSV with graceful fallback |
| `R/10e_merge_demographics.R` | `assert_unique_keys` | Assert that a sidecar has no duplicate abstract_id keys |
| `R/10e_merge_demographics.R` | `safe_join` | Left join that refuses to change the left table's row count |
| `R/10e_merge_demographics.R` | `assert_rows` | Assert that a tibble has exactly the expected number of rows |
| `R/10e_merge_demographics.R` | `clean_first_name` | Clean a first name for gender lookup |
| `R/10e_merge_demographics.R` | `extract_gender` | Extract gender from a sidecar tibble into a standard format |
| `R/10e_merge_demographics.R` | `harmonise_subspecialty` | Collapse the two subspecialty vocabularies onto one set of labels |
| `R/generate_decisions_pending.R` | `unwrap` | Put a wrapped YAML text on one line |
| `R/generate_decisions_pending.R` | `build_decisions_markdown` | Lines of docs/DECISIONS_PENDING.md, built from the failure manifest |
| `R/utils_affiliation.R` | `.normalize_aff` | Normalize an Affiliation String for Fixed-String Matching |
| `R/utils_candidate_merge.R` | `say_merge` | Print one line to the console |
| `R/utils_candidate_merge.R` | `standardise_pool` | Give an empty pool the two key columns, and store every column as text |
| `R/utils_candidate_merge.R` | `find_new_pairs` | Pairs of abstract and PMID that the pool does not hold yet |
| `R/utils_candidate_merge.R` | `drop_supplement_records` | Remove records of the congress supplement itself |
| `R/utils_crossref.R` | `.epmc_query` | Run a Single Europe PMC REST Query and Parse Results |
| `R/utils_crossref.R` | `.title_keywords` | Extract Distinctive Keywords from a Title for API Queries |
| `R/utils_crossref.R` | `.author_lastname` | Extract Last Name from a Normalized Author String |
| `R/utils_crossref.R` | `.openalex_query` | Execute a Single OpenAlex API Query and Parse Results |
| `R/utils_crossref.R` | `.s2_query` | Execute a Single Semantic Scholar Bulk Search Query |
| `R/utils_openalex_author.R` | `say_openalex` | Print one line to the console |
| `R/utils_openalex_author.R` | `text_or_na` | Return a text value, or NA when the field is absent |
| `R/utils_openalex_author.R` | `work_to_row` | Turn one OpenAlex work into a row |
| `R/utils_openalex_author.R` | `fetch_or_stop` | Ask OpenAlex once, and stop if it did not answer |
| `R/utils_openalex_author.R` | `run_openalex_author_search` | Run the author search for every abstract, resuming from a checkpoint |
| `R/utils_pending_adjudications.R` | `say_pending` | Print one line to the console |
| `R/utils_pending_adjudications.R` | `check_rulings` | Stop unless the rulings can be projected |
| `R/utils_pending_adjudications.R` | `wilson_percent` | Wilson interval in percent, as the headline rate uses |
| `scripts/audit_cohort_completeness.R` | `fetch_year` | Fetch one congress year's JMIG November deposit from Crossref, cached |
| `scripts/backfill_affiliations_from_cache.R` | `parse_affiliations` | Affiliations of one ScienceDirect page, as a list named by affiliation ID |
| `scripts/backfill_affiliations_from_cache.R` | `parse_affiliations_union` | Every distinct affiliation on one page, in printed order |
| `scripts/backfill_affiliations_from_cache.R` | `parse_authors_json` | Authors of one ScienceDirect page, each with an affiliation |
| `scripts/backfill_affiliations_from_cache.R` | `null_or_na` | Is a value NULL, empty or a single NA? |
| `scripts/backfill_affiliations_from_cache.R` | `pii_from_doi` | Read the ScienceDirect article number (PII) from a link |
| `scripts/backfill_sciencedirect_snippets.R` | `get_pii_from_crossref` | Ask CrossRef for the ScienceDirect article number (PII) of a DOI, or NA |
| `scripts/backfill_sciencedirect_snippets.R` | `fetch_snippets` | Get the abstract text of one ScienceDirect article |
| `scripts/backfill_sciencedirect_snippets.R` | `parse_snippets` | Abstract text of a downloaded page, or its preview when that is all |
| `scripts/build_docs_metadata.R` | `inventory_paths` | Every data file that docs/DATA_INVENTORY.md has to list |
| `scripts/build_docs_metadata.R` | `measure_file` | Measure one file: shape, size, age, git status |
| `scripts/build_function_reference.R` | `shared_file_topics` | What each file of shared functions is for |
| `scripts/build_function_reference.R` | `rd_to_markdown` | Turn Rd markup into plain Markdown, on one line |
| `scripts/build_function_reference.R` | `first_sentence` | The first sentence of a text |
| `scripts/build_function_reference.R` | `opening_sentences` | The first sentence, and the second too when the first only names a type |
| `scripts/build_function_reference.R` | `format_main_function` | Lines that describe one main function |
| `scripts/build_function_reference.R` | `format_function_reference` | The whole guide, one element per line |
| `scripts/build_gold_standard.R` | `verify_one` | Search PubMed by several routes for the paper of one abstract |
| `scripts/build_lockfile.R` | `record_for` | The renv.lock entry of one installed package, or NULL |
| `scripts/completion_report.R` | `f` | Print one line of the report: a label and its value |
| `scripts/completion_report.R` | `read_if` | Read a CSV file of the repository, or NULL when it is not there |
| `scripts/elsevier_api_probe.R` | `hit` | Send one request to the Elsevier API |
| `scripts/elsevier_api_probe.R` | `report` | Print the outcome of one request, and return its status code |
| `scripts/elsevier_api_probe.R` | `.err_of` | Short reason for a refused Elsevier request |
| `scripts/elsevier_api_probe.R` | `scopus_indexed` | How many Scopus records carry this DOI |
| `scripts/estimand_drift_report.R` | `flatten_fp` | Flatten nested settings into one list, with names such as "a.b" |
| `scripts/function_docs_tools.R` | `documented_files` | Files whose top-level functions must be documented |
| `scripts/function_docs_tools.R` | `split_roxygen_tags` | Split a roxygen block into its tags |
| `scripts/function_docs_tools.R` | `pick_tags` | All tags of one kind |
| `scripts/function_docs_tools.R` | `tag_text` | One tag as a single squished string, or NA |
| `scripts/function_docs_tools.R` | `title_text` | The title: @title, or the first paragraph of an untagged block |
| `scripts/function_docs_tools.R` | `documented_arguments` | Argument names a block documents |
| `scripts/function_docs_tools.R` | `documented_imports` | Outside functions a block imports, as "package::function" |
| `scripts/function_docs_tools.R` | `is_function_definition` | Is this expression `name <- function(...)`? |
| `scripts/function_docs_tools.R` | `read_file_docs` | Read the documentation of every top-level function in one file |
| `scripts/function_docs_tools.R` | `read_function_docs` | Read the documentation of every function in the repository |
| `scripts/function_docs_tools.R` | `split_examples` | Split examples at their numbered comments, "# 1 |
| `scripts/function_docs_tools.R` | `examples_need_network` | Were these examples marked as not to be run? |
| `scripts/function_docs_tools.R` | `unused_arguments` | Arguments one example never passes to the function |
| `scripts/function_docs_tools.R` | `called_imports` | Outside functions a definition calls, as "package::function" |
| `scripts/function_docs_tools.R` | `describe_doc_problems` | Everything wrong with one function's comment block |
| `scripts/function_docs_tools.R` | `find_doc_problems` | Check every function against the documentation standard |
| `scripts/function_docs_tools.R` | `load_shared_functions` | Load the shared functions without running library() or source() |
| `scripts/function_docs_tools.R` | `run_example_code` | Run example code and write each result under the call that made it |
| `scripts/function_docs_tools.R` | `find_wrong_outputs` | Examples whose shown output is not what R returns |
| `scripts/ingest_jmig_2017_json.R` | `pii_to_sd` | Rewrite a printed article number (PII) the way ScienceDirect does |
| `scripts/prefill_algorithm_decisions.R` | `pick` | First value of a column as text, or NA when there is none |
| `scripts/rescue_2016.R` | `fetch_listing` | Download a listing page, waiting longer after each refusal |
| `scripts/rescue_2016.R` | `parse_sd_item` | Turn one article of a ScienceDirect listing into a row |
| `scripts/rescue_2016.R` | `sd_pii` | Article number (PII) in a ScienceDirect link |
| `scripts/rescue_2016.R` | `fetch_cached` | Article page from the cache, or downloaded and then cached |
| `scripts/rescue_2016.R` | `get_section` | Text of the first of these sections that the abstract has |
| `scripts/warm_sd_cache.R` | `get_arg` | Value that follows a command-line option, or a default |
| `deploy_shiny.R` | `copy_if` | Copy a file into the app folder, and warn when it is missing |
| `shiny/adjudication_app/app.R` | `app_path` | Path of a data file: the deployed bundle first, then the repository |
| `shiny/adjudication_app/app.R` | `get_sheet_id` | Get the Google Sheet ID from env or config |
| `shiny/adjudication_app/app.R` | `gs_auth_init` | Attempt Google Sheets authentication via service account |
| `shiny/adjudication_app/app.R` | `gs_available` | Check if Google Sheets backend is available |
| `shiny/adjudication_app/app.R` | `empty_decisions` | A decision table with every column and no rows |
| `shiny/adjudication_app/app.R` | `gs_read_decisions` | Read decisions from Google Sheets |
| `shiny/adjudication_app/app.R` | `gs_ensure_headers` | Ensure the sheet's header row contains all DECISION_COLS |
| `shiny/adjudication_app/app.R` | `gs_append_decision` | Append a single decision row to Google Sheet |
| `shiny/adjudication_app/app.R` | `gs_all_decisions` | Read all decisions from Google Sheet then download as tibble |
| `shiny/adjudication_app/app.R` | `gs_dedup_sheet` | Compact the Google Sheet by rewriting only the deduplicated rows |
| `shiny/adjudication_app/app.R` | `load_data` | Read everything the app shows into one list |
| `shiny/adjudication_app/app.R` | `dedup_decisions` | Deduplicate decisions: keep latest per (abstract_id, reviewer) pair |
| `shiny/adjudication_app/app.R` | `help_icon` | A question mark that shows a hint when pointed at |
| `shiny/adjudication_app/app.R` | `server` | Server side of the review app |
