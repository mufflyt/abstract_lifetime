<!-- GENERATED FILE. Do not edit by hand.
     Source: the roxygen comments in R/, scripts/ and shiny/
     Regenerate: Rscript scripts/build_function_reference.R -->

# Function reference

313 functions: 101 shared ones, listed first, and 212 helpers that serve a single step.

The full description of a function stands above it in the source: every
argument, what comes back, and at least three worked examples with their
output. `tests/testthat/test-function_docs.R` runs the examples, so the
output shown is what the code returns. Examples that ask PubMed or another
public service are the exception, and say so.

"Used by" is worked out from the code. Where it says "tests only", no step
of the pipeline calls the function. For `classify_study_design()` and its
neighbours the scripts hold the same rules in a copy of their own, so a
change to one has to be made in the other.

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
- **Used by:** `R/01c_compare_sources.R`, `R/02_clean_abstracts.R`, `R/09e_fidelity_checks.R`, `R/utils_scoring.R`, `R/utils_text.R`, `scripts/build_gold_standard.R`
- **Source:** `R/utils_text.R`, with 3 worked examples

**`normalize_author(name)`**

Converts a wide variety of author name formats (Last-First, First-Last, initials-last, particles) into the canonical `"lastname fi"` form (lowercase last name + uppercase first initial).

- **Returns:** Character scalar in `"lastname fi"` format (e.g., `"smith J"`, `"van der berg A"`), or `NA_character_` for `NA` or empty input.
- **Used by:** `R/02_clean_abstracts.R`, `R/10_npi_matching.R`, `R/10c_coauthor_triangulation.R`, `R/10f_senior_author_triangulation.R`, `R/10g_second_author_triangulation.R`, `R/utils_scoring.R`, `R/utils_text.R`
- **Source:** `R/utils_text.R`, with 4 worked examples

**`normalize_authors(names_vec)`**

Vectorized wrapper around `normalize_author()` that applies name normalization to each element of a character vector.

- **Returns:** Character vector of the same length as `names_vec`, with each element normalized to `"lastname fi"` format (or `NA_character_` for missing/empty elements).
- **Used by:** `R/02_clean_abstracts.R`, `R/utils_scoring.R`
- **Source:** `R/utils_text.R`, with 3 worked examples

**`extract_keywords(texts, top_n)`**

Tokenizes a list of abstract texts, removes stopwords, and returns the top `top_n` highest-frequency (term-frequency) keywords for each document.

- **Returns:** A list of character vectors, one per input element.
- **Used by:** `R/02_clean_abstracts.R`
- **Source:** `R/utils_text.R`, with 3 worked examples

**`jaccard_similarity(a, b)`**

Computes the Jaccard index (intersection over union) between the unique word-token sets of two strings after applying `normalize_title()`.

- **Returns:** Numeric scalar in `[0, 1]`. Returns `0` if either input is `NA` or if either normalized token set is empty.
- **Used by:** `R/01c_compare_sources.R`, `R/utils_scoring.R`, `scripts/build_gold_standard.R`
- **Source:** `R/utils_text.R`, with 3 worked examples

**`distinctive_phrase(title, n_words)`**

Extracts a consecutive window of `n_words` tokens from a normalized title, preferring windows that avoid generic leading terms.

- **Returns:** Character scalar. A space-separated phrase of up to `n_words` tokens.
- **Used by:** `R/utils_pubmed.R`
- **Source:** `R/utils_text.R`, with 3 worked examples

**`abstract_hash(title, first_author)`**

Generates a stable MD5 fingerprint by concatenating the normalized title and normalized first-author name.

- **Returns:** Character scalar. A 32-character lowercase hexadecimal MD5 digest.
- **Used by:** nothing
- **Source:** `R/utils_text.R`, with 3 worked examples

### Searching PubMed

**`rate_limited_search(query, retmax, cfg)`**

Submits a PubMed search query via `rentrez` while respecting NCBI's API rate limits (3 requests/second without an API key, up to 10/second with one).

- **Returns:** An `entrez_search` result object (from `rentrez`) with `ids` and `count` fields, or `NULL` on error (a warning is emitted and the function sleeps 1 second before returning).
- **Used by:** `R/utils_pubmed.R`, `scripts/update_saved_inputs.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`fetch_pubmed_details(pmids, cfg)`**

Retrieves full PubMed article metadata (title, authors, journal, date, DOI, keywords, publication types) for a vector of PMIDs.

- **Returns:** A `tibble` with one row per PMID, combining all batch results.
- **Used by:** `R/03_search_pubmed.R`, `R/utils_candidate_merge.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`parse_pubmed_xml(xml_text)`**

Parses raw PubMed XML (as returned by `rentrez::entrez_fetch()`) and coerces each `PubmedArticle` node into a one-row tibble, then combines all rows into a single tibble.

- **Returns:** A `tibble` with columns: `pmid`, `pub_title`, `pub_abstract`, `pub_first_author`, `pub_last_author`, `pub_all_authors`, `pub_journal`, `pub_journal_abbrev`, `pub_volume`, `pub_issue`, `pub_year`, `pub_month`, `pub_day`, `pub_doi`, `pub_keywords`, `pub_types`.
- **Used by:** `R/utils_pubmed.R`, `scripts/rebuild_candidate_pool.R`, `scripts/update_saved_inputs.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`fetch_pubmed_xml(pmid, cache_dir, delay)`**

Retrieves the PubMed XML record for a single PMID, using a local disk cache to avoid redundant API calls.

- **Returns:** Character scalar. Raw XML string on success, or `NA_character_` if the fetch fails.
- **Used by:** `R/09_enrich_authors.R`, `R/09b_enrich_pub_types.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`build_date_filter(cfg)`**

Constructs the `[PDAT]` Entrez date filter expression from config values, followed by a clause that leaves out letters, comments, editorials, errata and retraction notices.

- **Returns:** Character scalar of the form `"YYYY/MM/DD:YYYY/MM/DD[PDAT] NOT (...)"`.
- **Used by:** `R/utils_pubmed.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`is_supplement_article(details_row, cfg)`**

Identifies PubMed articles that belong to the AAGL conference supplement issue of the Journal of Minimally Invasive Gynecology (JMIG) so they can be excluded from publication matches.

- **Returns:** Logical scalar. `TRUE` if the article is from the JMIG supplement issue defined in config; `FALSE` otherwise.
- **Used by:** `R/03_search_pubmed.R`, `R/utils_candidate_merge.R`
- **Source:** `R/utils_pubmed.R`, with 4 worked examples

**`build_search_strategies(abstract_row, cfg)`**

Builds up to six complementary PubMed Entrez query strings for a single abstract row, covering different combinations of title words, author names, keywords, and distinctive phrase fragments.

- **Returns:** Named character list with up to six elements: `title`, `first_author`, `last_author`, `author_keywords`, `title_fragment`, `author_broad`.
- **Used by:** `R/03_search_pubmed.R`, `R/utils_pubmed.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

**`search_abstract(abstract_row, cfg)`**

Runs each query returned by `build_search_strategies()` against PubMed and aggregates the resulting PMIDs into a deduplicated tibble that records which strategies found each candidate.

- **Returns:** A `tibble` with columns: `pmid` (character), `strategies` (semicolon-separated strategy names that returned this PMID), `n_strategies` (integer), `first_query` (the query text of the first strategy that found this PMID).
- **Used by:** `R/03_search_pubmed.R`
- **Source:** `R/utils_pubmed.R`, with 3 worked examples

### Searching the four other indexes

**`search_crossref(title, max_results, date_start, date_end)`**

Queries the CrossRef REST API using bibliographic title search and returns a tidy tibble of candidate publications with DOI, authors, journal, year, and abstract text.

- **Returns:** A `tibble` with columns: `doi`, `cr_title`, `cr_first_author`, `cr_last_author`, `cr_all_authors`, `cr_journal`, `cr_abstract`, `cr_year`, `cr_month`, `source` (always `"crossref"`).
- **Used by:** `R/03b_search_crossref.R`
- **Source:** `R/utils_crossref.R`, with 3 worked examples

**`search_openalex(title, first_author, max_results, date_start, date_end)`**

Queries the OpenAlex API using up to two complementary search strategies (keywords-only and author-plus-keywords) and returns a deduplicated tibble of candidate publications.

- **Returns:** A `tibble` with columns: `oa_id`, `pmid`, `doi`, `oa_title`, `oa_first_author`, `oa_last_author`, `oa_all_authors`, `oa_journal`, `oa_year`, `oa_pub_date`, `oa_affiliation`, `oa_country`, `oa_strategy`, `source` (`"openalex"`).
- **Used by:** `R/03b_search_crossref.R`
- **Source:** `R/utils_crossref.R`, with 3 worked examples

**`search_europmc(title, first_author, max_results, year_start, year_end)`**

Queries the Europe PMC REST API using up to three complementary strategies and returns a deduplicated tibble of candidate publications.

- **Returns:** A `tibble` with columns: `pmid`, `doi`, `epmc_title`, `epmc_first_author`, `epmc_journal`, `epmc_year`, `epmc_abstract`, `epmc_strategy`, `source` (`"europmc"`).
- **Used by:** `R/03b_search_crossref.R`
- **Source:** `R/utils_crossref.R`, with 3 worked examples

**`search_semantic_scholar(title, first_author, max_results, year_start, year_end)`**

Queries the Semantic Scholar Graph API bulk-search endpoint using keyword strategies and returns a deduplicated tibble of candidate publications with PMIDs extracted from external identifiers.

- **Returns:** A `tibble` with columns: `s2_id`, `pmid`, `doi`, `s2_title`, `s2_first_author`, `s2_last_author`, `s2_all_authors`, `s2_journal`, `s2_year`, `s2_pub_date`, `s2_strategy`, `source` (`"semantic_scholar"`).
- **Used by:** `R/03b_search_crossref.R`
- **Source:** `R/utils_crossref.R`, with 3 worked examples

### Searching OpenAlex by author

**`search_openalex_by_author(title, first_author, last_author, max_first_author, max_last_author, date_start, date_end, fetch_works, verbose)`**

Looks for papers with the abstract's first author, and then its last author, in OpenAlex's author field, and at least one of the title's main words in the paper's title.

- **Returns:** A tibble with one row per paper: `oa_id`, `pmid`, `doi`, `oa_title`, `oa_first_author`, `oa_last_author`, `oa_all_authors`, `oa_journal`, `oa_year`, `oa_pub_date`, `oa_strategy` and `source`.
- **Used by:** `R/utils_openalex_author.R`
- **Source:** `R/utils_openalex_author.R`, with 3 worked examples

### Adding search results to the candidate pool

**`merge_candidate_source(source_candidates, candidate_pool, cfg, source_label, fetch_details, is_supplement, verbose)`**

Takes the papers a supplementary search found, looks up the PubMed record of each paper that is new for its abstract, removes records of the congress supplement itself, and appends the rest to the candidate pool.

- **Returns:** A tibble: the pool with the new candidates added, one row per abstract and PMID, every column stored as character.
- **Used by:** `R/03b_search_crossref.R`
- **Source:** `R/utils_candidate_merge.R`, with 3 worked examples

### Scoring a candidate paper

**`score_match(abstract, candidate, cfg)`**

Computes a multi-component match score comparing a candidate PubMed publication to a conference abstract.

- **Returns:** Named list with component scores and a `total` field: `title_sim`, `title_points`, `abstract_semantic`, `abstract_points`, `first_author_points`, `last_author_points`, `coauthor_points`, `author_team_bonus`, `journal_points`, `keyword_points`, `date_points`, `no_text_penalty`, `total`.
- **Used by:** `R/utils_scoring.R`
- **Source:** `R/utils_scoring.R`, with 3 worked examples

**`compute_text_similarity(text_a, text_b)`**

Computes a cosine similarity score between two text strings using term- frequency vectors over a shared vocabulary, after removing stopwords and short tokens.

- **Returns:** Numeric scalar in `[0, 1]`. Returns `0` when either input is `NA`, when all tokens are removed by the stopword filter, or when either TF vector has zero norm.
- **Used by:** `R/utils_scoring.R`
- **Source:** `R/utils_scoring.R`, with 3 worked examples

**`classify_match(score, cfg, has_text_evidence, pre_conference)`**

Maps a numeric match score to a Cochrane-aligned match-confidence category.

- **Returns:** Character scalar. One of `"definite"`, `"probable"`, `"possible"`, `"no_match"`, or `"excluded"`.
- **Used by:** `R/utils_scoring.R`
- **Source:** `R/utils_scoring.R`, with 4 worked examples

**`score_abstract_candidates(abstract_row, candidates_df, cfg)`**

Applies `score_match()` to every candidate publication in `candidates_df`, selects the highest-scoring candidate, and returns its classification alongside score details for all candidates.

- **Returns:** A `tibble` with one row containing: `abstract_id`, `best_pmid`, `best_score`, `classification`, `has_tie`, `n_candidates`, `score_details`.
- **Used by:** `R/04_score_matches.R`
- **Source:** `R/utils_scoring.R`, with 3 worked examples

### Deciding whether an abstract was published

**`dedup_decisions_for_analysis(decisions)`**

Reduce the decision log to one row per abstract.

- **Returns:** A tibble with the columns of `decisions` and one row per `abstract_id`.
- **Used by:** `R/06_analyze_results.R`, `R/07_make_tables.R`, `R/08_make_figures.R`
- **Source:** `R/utils_decisions.R`, with 3 worked examples

**`assign_final_published(results, decisions_deduped)`**

Assign final publication status.

- **Returns:** `results` with `manual_decision`, `manual_pmid`, `final_published` (logical) and `final_pmid`, the reviewer's PMID where there is one and the algorithm's otherwise.
- **Used by:** `R/06_analyze_results.R`, `R/07_make_tables.R`, `R/08_make_figures.R`
- **Source:** `R/utils_decisions.R`, with 4 worked examples

**`publication_rate_summary(results_with_fp)`**

Summarise the publication rate and its denominator.

- **Returns:** One-row tibble: n_cohort, n_pending, n_evaluated, n_published, n_not_published, publication_rate.
- **Used by:** tests only
- **Source:** `R/utils_decisions.R`, with 3 worked examples

**`apply_pre_congress_exclusion(results)`**

Apply the pre-congress exclusion to an already-assigned outcome.

- **Returns:** The same table with `final_published` set FALSE wherever the credited publication predates the congress.
- **Used by:** `R/06_analyze_results.R`
- **Source:** `R/utils_decisions.R`, with 3 worked examples

**`adopt_analysis_outcome(results, fad_path)`**

Adopt the outcome R/06_analyze_results.R settled on.

- **Returns:** `results` with `final_published` and `final_pmid` taken from the analytical dataset where it exists, unchanged otherwise.
- **Used by:** `R/07_make_tables.R`, `R/08_make_figures.R`
- **Source:** `R/utils_decisions.R`, with 3 worked examples

### Rulings not yet in the decision log

**`compare_rulings_to_log(rulings, decision_log, verbose)`**

Compare PI rulings with the decision log.

- **Returns:** `rulings` with one added column, `observed_status`: `recorded` or `pending`.
- **Used by:** tests only
- **Source:** `R/utils_pending_adjudications.R`, with 3 worked examples

**`project_pending_adjudications(rulings, cohort, verbose)`**

Project the publication rate once pending rulings are entered.

- **Returns:** A one-row tibble: `n_evaluated`, `n_published_committed`, `rate_committed`, `n_pending_matches`, `n_published_projected`, `rate_projected`, `ci_lower_projected`, `ci_upper_projected`.
- **Used by:** `docs/aagl_abstract_programmatic.Rmd`, `docs/abstract_results_section.Rmd`, `docs/technical_appendix.Rmd`
- **Source:** `R/utils_pending_adjudications.R`, with 3 worked examples

**`keep_independent_reviews(decision_log, verbose)`**

Keep the decisions that reviewers made on their own.

- **Returns:** `decision_log` without the rulings.
- **Used by:** `R/10_interrater.R`, `docs/abstract_results_section.Rmd`
- **Source:** `R/utils_pending_adjudications.R`, with 3 worked examples

### Taking videos out of the study

**`find_marked_videos(decisions, min_reviewers)`**

Abstracts that reviewers marked as videos.

- **Returns:** A tibble with one row per abstract, in the order of `abstract_id`: `abstract_id`, `reviewers` and `notes`, the last two with "; " between the reviewers.
- **Used by:** tests only
- **Source:** `R/utils_videos.R`, with 3 worked examples

**`exclude_videos(presentations, ruled_videos, verbose)`**

Take the videos out of the presentations.

- **Returns:** `presentations` without the videos.
- **Used by:** `R/02_clean_abstracts.R`
- **Source:** `R/utils_videos.R`, with 3 worked examples

### Counts for the flow diagram

**`derive_flow_counts(analytic_tbl, n_parsed, n_cohort, n_marked_video, assert)`**

Derive every box in the STROBE participant-flow diagram.

- **Returns:** A named list of integers, one per box: `parsed`, `video`, `listed_video`, `marked_video`, `cohort`, `pending`, `evaluated`, `published`, `not_published`, `pre_congress` and `no_pub_found`.
- **Used by:** `R/strobe_flowchart.R`
- **Source:** `R/utils_flow_counts.R`, with 3 worked examples

### The flow chart of who was left out

**`draw_inclusion_flow(flow_counts, video_outcomes, congress_years, verbose)`**

Draw the Flow of Presentations Through the Study.

- **Returns:** A ggplot object.
- **Used by:** `R/strobe_flowchart.R`
- **Source:** `R/utils_flow_chart.R`, with 3 worked examples

### Counting all authors of an abstract

**`fetch_author_counts(abstract_dois, batch_size, fetch_works, verbose)`**

Looks up each abstract by its DOI and counts the authors in OpenAlex.

- **Returns:** A tibble in the order of `abstract_dois`: `abstract_id`, `doi` and `n_authors_openalex`.
- **Used by:** `R/02e_full_author_counts.R`
- **Source:** `R/utils_author_counts.R`, with 3 worked examples

**`use_full_author_counts(abstract_table, author_counts, verbose)`**

Changes `n_authors` only where the listing was cut, and never to a smaller number.

- **Returns:** `abstract_table` with the same rows and columns, and the full count in `n_authors`.
- **Used by:** `R/06_analyze_results.R`, `R/07_make_tables.R`
- **Source:** `R/utils_author_counts.R`, with 3 worked examples

### Checks and repairs of the Cox model

**`ph_variable_type(x)`**

Classify a covariate for remediation purposes.

- **Returns:** Character scalar. `"numeric"`, `"logical"`, `"factor"` or `"character"`, the names of `PH_REMEDIATION_RULES`, or `"unsupported"`.
- **Used by:** `R/utils_ph.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_identify_violators(zph, candidates, alpha)`**

Identify every PH-violating covariate.

- **Returns:** A list of three: `global_p`, the p-value of the whole model; `violators`, a character vector; and `table`, the test for each term.
- **Used by:** `R/06_analyze_results.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_plan_remediation(violators, data, rules)`**

Plan remediation for every violator, or refuse.

- **Returns:** A data frame with one row per violator: `variable`, `variable_type`, `remediation` (used in the production model), `sensitivity` (used in the sensitivity model, or `NA`) and `rationale`.
- **Used by:** `R/06_analyze_results.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_production_formula(all_terms, plan, surv_lhs)`**

Build the production remediated formula.

- **Returns:** A formula. Stops when no unstratified term would be left.
- **Used by:** `R/06_analyze_results.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_timevarying_formula(all_terms, plan, surv_lhs)`**

Build the time-varying sensitivity formula for numeric violators.

- **Returns:** A formula, or `NULL` when no violator takes a time-varying rule.
- **Used by:** `R/06_analyze_results.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_retest(fit)`**

Post-remediation PH test, where one is defined.

- **Returns:** A list of two: `global_p`, numeric or `NA`, and `status`, one of `"ok"`, `"undefined_for_tt_models"`, `"model_not_fitted"` and `"cox_zph_failed"`.
- **Used by:** `R/06_analyze_results.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

**`ph_model_comparison(fits)`**

Model comparison that does not disappear when there are many violators.

- **Returns:** A data frame with one row per model: `model`, `aic`, `n_terms` and `delta_aic_vs_original`, which is `NA` without an `original` fit.
- **Used by:** `R/06_analyze_results.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_ph.R`, with 3 worked examples

### Chances, the congress year and a curve

**`estimate_publication_chances(abstract_table, predictors, verbose)`**

Fits the logistic model and turns it into chances.

- **Returns:** A tibble with one row per predictor and group: `predictor`, `group`, `chance_pct`, `conf_low_pct`, `conf_high_pct`, the difference from the first group with its 95% interval and p value (NA for the first group), and `n_abstracts`.
- **Used by:** `R/utils_chance_report.R`, `R/utils_senior_author.R`
- **Source:** `R/utils_publication_models.R`, with 3 worked examples

**`fit_congress_year_model(abstract_table, predictors, verbose)`**

The publication rate differs between congresses.

- **Returns:** A tibble with one row per term, without the intercept: `term`, `odds_ratio` with its 95% Wald interval and `p_value`, `odds_ratio_without_year`, `congress_year_sd` (spread of the congresses on the log-odds scale), `congress_year_p_value`, `n_congresses` and `n_abstracts`.
- **Used by:** `R/06e_publication_models.R`, `R/utils_senior_author.R`
- **Source:** `R/utils_publication_models.R`, with 3 worked examples

**`estimate_author_curve(abstract_table, predictors, author_values, knots, verbose)`**

Fits the logistic model with a curve (a restricted cubic spline) for the number of authors, so that the chance may rise and then level off.

- **Returns:** A tibble with one row per value: `n_authors`, `chance_pct` with its 95% interval, `abstracts_with_count` (how many abstracts have that count), `p_any_effect` (is there any association), `p_curved` (is it more than a straight line) and `n_abstracts`.
- **Used by:** `R/utils_chance_report.R`
- **Source:** `R/utils_publication_models.R`, with 3 worked examples

### Sentences and figures for the Results section

**`write_chance_sentences(chances, group_names, alpha, verbose)`**

Writes one sentence pair per predictor, in words for a clinical reader.

- **Returns:** A tibble with the columns `predictor`, `clear_difference` and `sentence`, one row per compared group.
- **Used by:** `R/utils_chance_report.R`
- **Source:** `R/utils_chance_report.R`, with 3 worked examples

**`write_author_sentence(author_curve, alpha, verbose)`**

Says how the chance of publication rises with the number of authors, and from which count on it stays within one percentage point of its highest value.

- **Returns:** One character string.
- **Used by:** `R/utils_chance_report.R`
- **Source:** `R/utils_chance_report.R`, with 3 worked examples

**`draw_chance_figure(chances, group_names, alpha, verbose)`**

One row per group, with the chance as a dot, its 95% interval as a line and the number written beside it.

- **Returns:** A ggplot object.
- **Used by:** `R/utils_chance_report.R`
- **Source:** `R/utils_chance_report.R`, with 3 worked examples

**`draw_author_figure(author_curve, verbose)`**

The chance of a full paper for each number of authors, with its 95% interval and the number of abstracts behind each point.

- **Returns:** A ggplot object.
- **Used by:** `R/utils_chance_report.R`
- **Source:** `R/utils_chance_report.R`, with 3 worked examples

**`report_publication_chances(abstract_table, predictors, group_names, author_values, alpha, figure_folder, verbose)`**

Fits the logistic model, turns it into chances with the package marginaleffects, and returns sentences for the Results section and figures for publication.

- **Returns:** A list: `paragraph` (one string, ready for the Results section), `sentences`, `chances`, `author_curve` (tables), `figures` (two ggplot objects) and `figure_files` (the paths).
- **Used by:** `R/06e_publication_models.R`, `docs/aagl_abstract_programmatic.Rmd`, `docs/abstract_results_section.Rmd`
- **Source:** `R/utils_chance_report.R`, with 3 worked examples

### Which searches found the papers, as an UpSet chart

**`find_paper_sources(published_papers, returned_by_source, verbose)`**

Looks for every published paper among those that each search returned for the same abstract.

- **Returns:** A tibble with `abstract_id`, `pmid` and one logical column per search.
- **Used by:** `R/06f_publication_sources.R`
- **Source:** `R/utils_source_chart.R`, with 3 worked examples

**`count_source_combinations(paper_sources, source_names)`**

The numbers behind an UpSet chart: how many papers were found by exactly this combination of searches, and by no other.

- **Returns:** A tibble, largest combination first: `combination` (the names, joined with " + "), `n_sources` and `n_papers`.
- **Used by:** `R/06f_publication_sources.R`, `R/utils_source_chart.R`
- **Source:** `R/utils_source_chart.R`, with 3 worked examples

**`draw_source_chart(paper_sources, source_notes, main_source, chart_title, note_below, verbose)`**

An UpSet chart replaces a Venn diagram when there are more than three sets.

- **Returns:** A ggplot object. Save it about 10 inches wide and 6.5 high.
- **Used by:** `R/06f_publication_sources.R`
- **Source:** `R/utils_source_chart.R`, with 3 worked examples

### The senior author's experience

**`fetch_senior_author_papers(congress_abstracts, batch_size, fetch_works, verbose)`**

Looks up each abstract in OpenAlex by its DOI, takes the last author, and counts that person's articles and reviews in PubMed from the years before the congress.

- **Returns:** A tibble in the order of `congress_abstracts`: `abstract_id`, `openalex_author_id` and `papers_before_congress`.
- **Used by:** `R/02g_senior_author_papers.R`
- **Source:** `R/utils_senior_author.R`, with 3 worked examples

**`estimate_senior_author_effect(abstract_table, predictors, verbose)`**

Adds the senior author's earlier papers to the logistic model.

- **Returns:** A list of three tibbles. `chances`: one row per group, in percent, with how many abstracts were left out because the senior author's papers (`n_senior_unknown`) or only another value (`n_other_missing`) are unknown.
- **Used by:** `R/06g_senior_author.R`
- **Source:** `R/utils_senior_author.R`, with 3 worked examples

**`write_senior_author_sentence(chances, checks, alpha, verbose)`**

Says what the chance was without and with experience.

- **Returns:** Character scalar.
- **Used by:** `R/06g_senior_author.R`, `docs/abstract_results_section.Rmd`
- **Source:** `R/utils_senior_author.R`, with 3 worked examples

**`draw_senior_author_figure(chances, missing_traits, verbose)`**

The chance of a full paper for five groups of senior authors, by the number of papers they had before the congress, with the number of abstracts in each.

- **Returns:** A ggplot object.
- **Used by:** `R/06g_senior_author.R`
- **Source:** `R/utils_senior_author.R`, with 3 worked examples

### What came from outside, saved for a rerun

**`publication_date(pub_year, pub_month)`**

PubMed gives the month as a number, as an English abbreviation or not at all.

- **Returns:** A `Date` vector, `NA` where the year is missing.
- **Used by:** `R/05_adjudicate.R`, `R/06_analyze_results.R`, `R/utils_crossref.R`, `R/utils_openalex_author.R`
- **Source:** `R/utils_saved_inputs.R`, with 3 worked examples

**`restore_fetched_fields(abstract_table, saved_fields, verbose)`**

Cleaning starts from the congress listing, which lacks many abstract texts and all affiliations.

- **Returns:** `abstract_table` with the gaps filled.
- **Used by:** `R/02f_restore_fetched_fields.R`
- **Source:** `R/utils_saved_inputs.R`, with 3 worked examples

**`check_linked_papers(needed_pmids, linked_papers, need_date, verbose)`**

Every paper that is linked to an abstract needs a date.

- **Returns:** `linked_papers` with `pmid` as text, one row per paper.
- **Used by:** `R/05_adjudicate.R`, `R/06_analyze_results.R`
- **Source:** `R/utils_saved_inputs.R`, with 3 worked examples

**`repeat_saved_searches(abstract_papers, saved_searches, ask_pubmed, verbose)`**

Repeats each saved PubMed search of an abstract and looks for its paper among the first results, as many as `R/03_search_pubmed.R` kept.

- **Returns:** A tibble with one row per abstract and search: `abstract_id`, `pmid`, `strategy` and `found`.
- **Used by:** `scripts/update_saved_inputs.R`
- **Source:** `R/utils_saved_inputs.R`, with 3 worked examples

### Comparing a rerun with the saved results

**`compare_saved_table(saved_table, rebuilt_table, tolerance)`**

Compares two tables cell by cell, in order.

- **Returns:** A tibble with one row: `verdict` (`"same"` or `"different"`), `n_cells_different` and `first_difference`, a sentence that says where the first difference is.
- **Used by:** `R/utils_reproduction.R`
- **Source:** `R/utils_reproduction.R`, with 3 worked examples

**`compare_result_folders(file_names, saved_folder, rebuilt_folder, tolerance, verbose)`**

Reads each file from two folders, compares them with `compare_saved_table()` and prints one line per file.

- **Returns:** A tibble with one row per file: `file_name`, `verdict` (`"same"`, `"different"` or `"missing"`), `n_cells_different` and `first_difference`.
- **Used by:** `reproduce.R`
- **Source:** `R/utils_reproduction.R`, with 3 worked examples

### Congress dates

**`congress_date_lookup(cfg)`**

Converts the `congresses` list in a config object into a named `Date` vector keyed by congress year (as a character string).

- **Returns:** Named `Date` vector. Names are congress years as character strings (e.g., `"2022"`, `"2023"`); values are the corresponding conference start dates.
- **Used by:** `R/utils_congresses.R`
- **Source:** `R/utils_congresses.R`, with 3 worked examples

**`conference_date_for(congress_year, cfg)`**

Vectorized lookup that maps a vector of congress year values to their corresponding conference `Date` objects.

- **Returns:** `Date` vector of the same length as `congress_year`.
- **Used by:** `R/05_adjudicate.R`, `R/06_analyze_results.R`, `R/08_make_figures.R`, `R/utils_scoring.R`, `scripts/ph_diagnostics_report.R`, `scripts/regen_ph_diagnostics.R`
- **Source:** `R/utils_congresses.R`, with 3 worked examples

### Study design, topic and procedure

**`classify_study_design(text, is_rct)`**

Assigns a study-design category to an abstract using ordered regex rules applied to the full abstract text.

- **Returns:** Character scalar. One of `"rct"`, `"systematic_review"`, `"prospective_cohort"`, `"retrospective_cohort"`, `"case_control"`, `"case_series"`, `"cross_sectional"`, `"quality_improvement"`, `"cost_analysis"`, `"simulation_lab"`, `"validation"`, or `"other"`.
- **Used by:** tests only
- **Source:** `R/utils_classify.R`, with 4 worked examples

**`classify_research_category(text, study_design)`**

Assigns a broad research-domain category to an abstract using keyword detection applied to the full text.

- **Returns:** Character scalar. One of `"basic_science"`, `"education"`, `"quality_improvement"`, `"health_services"`, `"device_technology"`, `"clinical"`, or `"other"`.
- **Used by:** tests only
- **Source:** `R/utils_classify.R`, with 4 worked examples

**`classify_primary_procedure(text)`**

Identifies the dominant gynecologic surgical procedure described in an abstract using ordered keyword matching.

- **Returns:** Character scalar. One of `"sacrocolpopexy"`, `"myomectomy"`, `"hysterectomy"`, `"endometriosis"`, `"adnexal_surgery"`, `"pelvic_floor"`, `"sterilization"`, `"ectopic_pregnancy"`, `"cerclage"`, `"fibroids"`, `"gynecologic_oncology"`, or `NA_character_` if no procedure keyword is detected.
- **Used by:** tests only
- **Source:** `R/utils_classify.R`, with 3 worked examples

### Direction of the result

**`classify_result_positivity(text)`**

Classifies the directional result of an abstract as positive, negative, neutral, or unclear using regex-based NLP pattern matching applied to conclusion or results text.

- **Returns:** Character scalar. One of `"positive"`, `"negative"`, `"neutral"`, or `"unclear"`.
- **Used by:** `R/02_clean_abstracts.R`, `R/02d_rederive_predictors.R`
- **Source:** `R/utils_positivity.R`, with 5 worked examples

### Publication types

**`canonical_pub_type(types_str)`**

Takes a semicolon-delimited string of PubMed PublicationType tags (as stored in `pub_types` after parsing PubMed XML) and collapses it to a single canonical publication-type label using a priority hierarchy.

- **Returns:** Character scalar. One of `"Review"`, `"RCT/Trial"`, `"Case Report"`, `"Editorial/Letter"`, `"Observational Study"`, or `"Journal Article"` (catch-all).
- **Used by:** `R/09b_enrich_pub_types.R`
- **Source:** `R/utils_pub_types.R`, with 4 worked examples

### Practice type, subspecialty and career stage

**`is_teaching_hospital(aff)`**

Returns `TRUE` if the affiliation string contains the name of one of 2,754 ACGME-accredited teaching hospitals loaded from `data/validation/teaching_hospital_names.txt`.

- **Returns:** Logical scalar. `TRUE` if the affiliation matches at least one known teaching hospital name; `FALSE` otherwise (including when the reference list has not been loaded).
- **Used by:** `R/utils_affiliation.R`
- **Source:** `R/utils_affiliation.R`, with 3 worked examples

**`classify_practice_type(aff, all_aff, country)`**

Returns a single category label describing the institutional setting of a PubMed affiliation.

- **Returns:** Character scalar. One of `"academic"`, `"community"`, `"private_practice"`, `"research_institute"`, `"military_va"`, or `NA_character_` if no signal is found.
- **Used by:** `R/09c_author_characteristics.R`
- **Source:** `R/utils_affiliation.R`, with 5 worked examples

**`classify_subspecialty(aff)`**

Detects the primary OB/GYN subspecialty of an author based on keywords found in their institutional affiliation or department name.

- **Returns:** Character scalar. One of `"MIGS"`, `"REI"`, `"GYN_ONC"`, `"FPMRS"`, `"MFM"`, `"family_planning"`, `"general_OBGYN"`, `"obstetrics"`, `"urology"`, `"surgery_other"`, or `NA_character_` if no subspecialty keyword is detected.
- **Used by:** `R/09c_author_characteristics.R`
- **Source:** `R/utils_affiliation.R`, with 4 worked examples

**`classify_career_stage(aff)`**

Infers whether an author is a medical student, resident, fellow, junior faculty, or senior faculty based on keywords in their affiliation string.

- **Returns:** Character scalar. One of `"resident"`, `"fellow"`, `"student"`, `"faculty_junior"`, `"faculty_senior"`, or `NA_character_` if no career-stage signal is detected.
- **Used by:** `R/09c_author_characteristics.R`
- **Source:** `R/utils_affiliation.R`, with 3 worked examples

### States and countries

**`parse_us_state(aff)`**

Extracts a 2-letter US state or territory abbreviation from a raw PubMed affiliation string using a four-strategy waterfall: institution name lookup, spelled-out state name, 2-letter code with optional ZIP, and city name lookup.

- **Returns:** Character scalar. A 2-letter uppercase state abbreviation (e.g., `"TX"`, `"CA"`, `"DC"`) or `NA_character_` if no US state can be identified.
- **Used by:** `R/09_enrich_authors.R`, `R/09c_author_characteristics.R`, `R/10_npi_matching.R`, `R/utils_states.R`
- **Source:** `R/utils_states.R`, with 3 worked examples

**`parse_country(aff)`**

Identifies the country of origin for a PubMed affiliation using two strategies: checking the last comma-delimited token (where country typically appears) and scanning the full string for known country names.

- **Returns:** Character scalar. A canonical country name from `.COUNTRY_CANONICAL` (e.g., `"USA"`, `"Japan"`, `"United Kingdom"`) or `NA_character_` if no country is identified.
- **Used by:** `R/09_enrich_authors.R`, `R/09c_author_characteristics.R`
- **Source:** `R/utils_states.R`, with 4 worked examples

**`is_us_affiliation(aff)`**

Returns a logical indicator of whether a PubMed affiliation string belongs to a US-based institution.

- **Returns:** Logical scalar. `TRUE` if the affiliation contains US signals ("USA", "United States", a parseable US state, or a trailing "US" token).
- **Used by:** tests only
- **Source:** `R/utils_states.R`, with 3 worked examples

### ACOG districts

**`acog_district_for_state(state)`**

Maps a 2-letter US state or territory abbreviation to its corresponding ACOG district Roman numeral.

- **Returns:** Character scalar. A Roman numeral string ("I" through "XI") for recognized US/Canadian codes, "AFS" for Armed Forces Section codes, or `NA_character_` if the code is unrecognized or missing.
- **Used by:** `R/09c_author_characteristics.R`, `R/10_npi_matching.R`
- **Source:** `R/utils_acog.R`, with 4 worked examples

### Reading abstracts from a PDF

**`extract_pdf_text(pdf_path)`**

Reads a PDF file and returns its text content as a character vector with one element per page, using the `pdftools` package.

- **Returns:** Character vector. Each element contains the rendered text of one page.
- **Used by:** `R/01_parse_pdf.R`
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`is_title_line(line)`**

Applies heuristic rules to decide whether a single PDF line represents an abstract title rather than body text or an author line.

- **Returns:** Logical scalar. `TRUE` if the line likely represents a title.
- **Used by:** `R/utils_pdf.R`
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`is_author_line(line)`**

Applies heuristic rules to decide whether a single PDF line represents author names or institutional affiliations rather than title or body text.

- **Returns:** Logical scalar. `TRUE` if the line is likely an author or affiliation line.
- **Used by:** `R/utils_pdf.R`
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`detect_section_header(line)`**

Checks whether a line begins with a recognized CONSORT/IMRAD section heading (e.g., "Objective:", "Results", "Conclusion:") and returns the canonical section name.

- **Returns:** Character scalar. The matched section name (e.g., `"Objective"`, `"Results"`, `"Conclusion"`) or `NA_character_` if the line is not a section header.
- **Used by:** `R/utils_pdf.R`
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`parse_pdf_abstracts(pages_text)`**

Iterates over extracted PDF page text and applies a four-state finite automaton to segment individual abstracts from the AAGL annual meeting supplement published in the Journal of Minimally Invasive Gynecology.

- **Returns:** A list of named lists, one per detected abstract, each with elements: `title` (character), `authors` (character), `affiliation` (character), `body` (character), `sections` (named list of section text), `page` (integer).
- **Used by:** `R/01_parse_pdf.R`
- **Source:** `R/utils_pdf.R`, with 3 worked examples

**`abstracts_to_df(abstracts_list)`**

Converts the list output of `parse_pdf_abstracts()` into a tidy `tibble` suitable for downstream pipeline steps.

- **Returns:** A `tibble` with columns: `abstract_id` (character, format `"AAGL2023_NNN"`), `title`, `authors_raw`, `affiliation_raw`, `abstract_objective`, `abstract_design`, `abstract_setting`, `abstract_patients_participants`, `abstract_intervention`, `abstract_measurements`, `abstract_conclusion`, `PDF_page` (integer), `source` (always `"pdf"`).
- **Used by:** `R/01_parse_pdf.R`
- **Source:** `R/utils_pdf.R`, with 3 worked examples

### Reading a supplement's table of contents

**`normalize_session_label(x)`**

Canonical session label for a table-of-contents heading.

- **Returns:** Character vector as long as `x`: `"Oral"`, `"Video"`, `"Poster"`, or `NA_character_` for other text and for a heading that names both oral and video sessions.
- **Used by:** `R/utils_toc.R`
- **Source:** `R/utils_toc.R`, with 3 worked examples

**`toc_page_number(x)`**

Extract the S-page number from a line of table-of-contents text.

- **Returns:** Integer vector as long as `x`: the first S-page of each line, or `NA` where there is none.
- **Used by:** `R/utils_toc.R`
- **Source:** `R/utils_toc.R`, with 3 worked examples

**`find_session_boundaries(lines, min_items)`**

Locate session-block boundaries in supplement table-of-contents text.

- **Returns:** A data frame with one row per session family, in page order: `section`, `heading`, `first_page`, `last_page`, `n_entries` and `sparse`, which is `TRUE` below `min_items`.
- **Used by:** `scripts/extract_session_boundaries.R`
- **Source:** `R/utils_toc.R`, with 4 worked examples

### Checking downloaded supplements

**`file_sha256(path)`**

SHA-256 of a file.

- **Returns:** Character scalar. The 64-character hash, or `NA_character_` if the file is missing or unreadable.
- **Used by:** `R/utils_acquisition.R`, `scripts/acquire_supplements.R`
- **Source:** `R/utils_acquisition.R`, with 3 worked examples

**`is_real_pdf(path)`**

Does this file begin with a PDF magic number?.

- **Returns:** Logical scalar. `TRUE` if the first bytes are `%PDF-`.
- **Used by:** `R/utils_acquisition.R`
- **Source:** `R/utils_acquisition.R`, with 3 worked examples

**`year_from_filename(path)`**

Congress year implied by a filename.

- **Returns:** Integer vector as long as `path`: the first year from 1900 to 2099 in each file name, or `NA` where there is none.
- **Used by:** `R/utils_acquisition.R`, `scripts/acquire_supplements.R`
- **Source:** `R/utils_acquisition.R`, with 3 worked examples

**`check_acquisition(paths, expected_years)`**

Check a set of raw supplement files for identity problems.

- **Returns:** A data frame with one row per problem: `severity` (`"blocker"` or `"warning"`), `year`, `file` and `problem`.
- **Used by:** `scripts/acquire_supplements.R`
- **Source:** `R/utils_acquisition.R`, with 4 worked examples

### Checking tables against the data contract

**`build_contract_agent(df, ds, label)`**

Build a pointblank agent from config/data_contract.yml.

- **Returns:** A list of two: `agent`, a pointblank agent that has not been run, and `ids`, the name of the rule behind each step, in order.
- **Used by:** `R/utils_data_contract.R`
- **Source:** `R/utils_data_contract.R`, with 3 worked examples

**`validate_data_contract(contract_path, root, report_dir)`**

Validate every dataset named in the contract.

- **Returns:** A tibble of failures, one row per failing validation step, with `dataset`, `check`, `column`, `n_failed` and `detail`.
- **Used by:** `scripts/check_data_contract.R`
- **Source:** `R/utils_data_contract.R`, with 3 worked examples

### Reviewer pseudonyms

**`pseudonymise_reviewer(reviewer)`**

Pseudonymise a study-staff reviewer identifier.

- **Returns:** Character vector with human identifiers replaced by stable pseudonyms and the algorithmic marker preserved.
- **Used by:** tests only
- **Source:** `R/utils_reviewer_ids.R`, with 3 worked examples

**`reviewer_identity_patterns()`**

Identifiers that must never appear in a tracked file.

- **Returns:** Character vector of regular expressions, one per identifier.
- **Used by:** tests only
- **Source:** `R/utils_reviewer_ids.R`, with 3 worked examples

### Data kept outside the repository

**`external_path(key, env_var, cfg)`**

Resolve an external data path without hard-coding a personal location.

- **Returns:** Character scalar. The path as it was set, with `~` expanded, or `""` when it is set nowhere.
- **Used by:** `R/09j_gender_from_open_payments.R`, `R/10c_coauthor_triangulation.R`
- **Source:** `R/utils_external_paths.R`, with 3 worked examples

**`external_available(path)`**

Is an external input actually available on this machine?.

- **Returns:** Logical scalar. `FALSE` for `""` and for a path that does not exist.
- **Used by:** `R/09j_gender_from_open_payments.R`, `R/10c_coauthor_triangulation.R`
- **Source:** `R/utils_external_paths.R`, with 3 worked examples

## Helpers

Each serves one file, or one group of shared functions. `%||%`, defined in
many of them, returns its right side when its left side is empty.

### `R/01b_parse_web.R`

| Function | What it does | Returns |
|---|---|---|
| `scrape_listing_page(url)` | Download one page of the supplement listing and split it into articles | A list: `items` (the article nodes), `has_next` (TRUE when the page links to another) and `next_url` |
| `parse_sd_item(element)` | Parse a single article list item from ScienceDirect | A one-row tibble: `subtype`, `title`, `authors_raw`, `page_range`, `doi`, `article_url` and `pdf_url` |
| `sd_pii_from_url(article_url)` | Read the ScienceDirect article number (PII) from a link, to name its cache file | The article number, or NA when the link has none |
| `fetch_sd_html_cached(article_url, cache_dir, polite_sleep, max_retries)` | Article page from the cache, or downloaded with retries and then cached | The page source as one string, or NA when it could not be fetched |
| `fetch_article_abstract(article_url, cache_dir)` | Fetch structured abstract text from an individual article page | A list: `sections` (text named by its heading, such as "Objective") and `abstract_full` (the whole text, or NA) |

### `R/01d_tag_session_type.R`

| Function | What it does | Returns |
|---|---|---|
| `tag_one_congress(toc_url, year)` | Scrape session types (Oral/Video) from a ScienceDirect supplement TOC | Tibble with columns `pii`, `congress_year`, `session_type` |
| `pii_from_url(u)` | Extract PII from a ScienceDirect article URL | Character |
| `merge_session(path)` | Merge session_type tags into a pipeline CSV by PII or abstract_id | Invisible NULL |

### `R/02b_backfill_abstract_text.R`

| Function | What it does | Returns |
|---|---|---|
| `write_backfill_coverage(missing_df, cache_dir)` | Record which abstracts the text backfill attempted | The table it wrote: `abstract_id`, `congress_year` and `attempted` |
| `fetch_pubmed_by_doi(doi_raw)` | Fetch PubMed XML for a DOI via esearch + efetch, using file cache | Character scalar |
| `parse_abstract_from_xml(xml_str)` | Parse abstract text from PubMed XML string | Character scalar |

### `R/03c_doi_chain_search.R`

| Function | What it does | Returns |
|---|---|---|
| `oa_get(url)` | Rate-limited OpenAlex GET request | Parsed JSON list, or NULL on failure |
| `find_citing_papers(doi_bare)` | Find papers that cite a given DOI via OpenAlex reverse citation search | Tibble with `pub_title`, `pub_doi`, `pub_year`, `strategy` |
| `doi_to_pmid(doi_bare)` | Resolve a single DOI to a PMID via OpenAlex. **Nothing uses it** | Character scalar |
| `dois_to_pmids_batch(dois)` | Batch-resolve DOIs to PMIDs via OpenAlex | Named character vector (DOI -> PMID or NA) |

### `R/06_analyze_results.R`

| Function | What it does | Returns |
|---|---|---|
| `subgroup_rate(data, var)` | Publication rate within each level of one variable | A tibble, one row per level, highest rate first: the level, `n`, `n_published`, `rate` in percent, the two availability shares in percent and `outcome_conditional_stratifier` |
| `is_near_zero_var(x)` | Is a vector near-zero-variance? | Logical scalar |
| `screen_model_vars(data, candidates, model_label)` | Screen candidate model terms and record every decision | Character vector of the terms that pass |

### `R/06e_publication_models.R`

| Function | What it does | Returns |
|---|---|---|
| `save_model_table(model_table, file_name)` | Round the numbers, save the table and say where it is | The path, invisibly |

### `R/06f_publication_sources.R`

| Function | What it does | Returns |
|---|---|---|
| `read_returned_papers(file_name)` | Read the abstract and paper numbers that one search returned | A tibble with `abstract_id` and `pmid`, `doi` or both |

### `R/09_enrich_authors.R`

| Function | What it does | Returns |
|---|---|---|
| `parse_affiliation(aff)` | Parse a PubMed affiliation string into city, state, and country | Named list with `city`, `state`, `country` |
| `parse_authors(xml_text, pmid, abstract_id)` | Parse author list from a PubMed XML record | Tibble with one row per author: `abstract_id`, `pmid`, `position`, `last_name`, `first_name`, `initials`, `affiliation`, `affiliation_city`, `affiliation_state`, `affiliation_country` |

### `R/09b_enrich_pub_types.R`

| Function | What it does | Returns |
|---|---|---|
| `extract_types(pmid)` | Extract PublicationType values from PubMed XML for a given PMID | Character scalar |

### `R/09c_author_characteristics.R`

| Function | What it does | Returns |
|---|---|---|
| `clean_first_name(n)` | Clean a given name for gender inference | Character scalar |

### `R/09d_enrich_metrics.R`

| Function | What it does | Returns |
|---|---|---|
| `oa_get(url)` | GET request to OpenAlex API with polite pool email | Parsed JSON list, or `NULL` on failure |

### `R/09e_enrich_orcid.R`

| Function | What it does | Returns |
|---|---|---|
| `parse_abstract_author(x)` | Parse an AAGL author name into last name and initials for ORCID search | Named list with `last` and `initial` (full initials like "R.S.", not just the first, to narrow ORCID candidates) |
| `is_non_medical(role)` | Check if an ORCID role indicates a non-medical profession | Logical |
| `infer_career_stage(role, dept)` | Infer career stage from ORCID role and department text | Character scalar |
| `infer_subspecialty_orcid(role, dept)` | Infer OB/GYN subspecialty from ORCID role and department text | Character scalar |
| `search_orcid(last, first_word, aff)` | Search the ORCID public API for a researcher by name | Character scalar |
| `.orcid_get(orcid, endpoint)` | Fetch an ORCID API endpoint with disk caching | Parsed JSON list, or NULL on failure |
| `fetch_orcid_person(oid)` | Name and biography section of an ORCID record, or NULL | The parsed reply as a list, or NULL |
| `fetch_orcid_employments(oid)` | Employment section of an ORCID record, or NULL | The parsed reply as a list, or NULL |
| `fetch_orcid_works(oid)` | Publications section of an ORCID record, or NULL | The parsed reply as a list, or NULL |

### `R/09f_enrich_gender_from_pubmed.R`

| Function | What it does | Returns |
|---|---|---|
| `parse_name(x)` | Parse an AAGL author string into last name and initials | Named list with `last` (character) and `init` (character, periods stripped, e.g., "RS") |
| `extract_institution(aff)` | First institution named in an affiliation | One name, or NA |
| `fetch_full_name(last, init, institution)` | Fetch an author's full first name from PubMed | Character scalar |
| `clean_first(n)` | Title-case a first name for gender lookup. **Nothing uses it** | Character scalar |

### `R/09g_gender_from_orcid.R`

| Function | What it does | Returns |
|---|---|---|
| `extract_first_name(orcid_id)` | Extract first name from a cached ORCID person record | Character scalar |

### `R/09h_gender_from_obgyn_pubs.R`

| Function | What it does | Returns |
|---|---|---|
| `parse_name(x)` | Parse an AAGL author string into last name and initials | Named list with `last` and `init` |
| `fetch_obgyn_first_name(last, init)` | Search PubMed OB/GYN journals for an author's full first name | Character scalar |

### `R/09i_gender_from_openalex.R`

| Function | What it does | Returns |
|---|---|---|
| `parse_name(x)` | Split "First M Last" into a surname and initials | A list: `last` and `init` (everything before the surname, without periods) |
| `display_to_first_init(display_name, last)` | Extract first initial from an OpenAlex display name | Character scalar |
| `fetch_openalex_first_name(last, init)` | Search OpenAlex for an author's full first name | Character scalar |

### `R/09k_gender_from_nppes.R`

| Function | What it does | Returns |
|---|---|---|
| `empty_out()` | The output table with no rows, for when the registry is unavailable | A tibble with zero rows and the columns `abstract_id`, `npi_number`, `nppes_gender` and `nppes_sex_raw` |

### `R/10_npi_matching.R`

| Function | What it does | Returns |
|---|---|---|
| `normalize_dashes(x)` | Normalize Unicode dashes/hyphens to ASCII | Character vector with all Unicode dashes replaced by ASCII hyphen |

### `R/10e_merge_demographics.R`

| Function | What it does | Returns |
|---|---|---|
| `read_sidecar(path, label)` | Read a sidecar CSV with graceful fallback | A tibble (empty if file not found) |
| `assert_unique_keys(tbl, source_label)` | Assert that a sidecar has no duplicate abstract_id keys | The input tibble (invisible), for pipe chaining |
| `safe_join(left, right, by, label)` | Left join that refuses to change the left table's row count | `left` with `right`'s columns, same row count |
| `assert_rows(tbl, source_label)` | Assert that a tibble has exactly the expected number of rows | The input tibble (invisible), for pipe chaining |
| `clean_first_name(n)` | Clean a first name for gender lookup | Character scalar |
| `extract_gender(tbl, gender_col, new_name)` | Extract gender from a sidecar tibble into a standard format | Tibble with columns `abstract_id` and `new_name`, one row per abstract (deduplicated), NAs removed |
| `harmonise_subspecialty(x)` | Collapse the two subspecialty vocabularies onto one set of labels | Character vector using the short-code vocabulary |

### `R/generate_decisions_pending.R`

| Function | What it does | Returns |
|---|---|---|
| `unwrap(x)` | Put a wrapped YAML text on one line | One string, with every run of spaces and line breaks as one space |
| `heading_link(heading)` | Link that GitHub gives to a heading | The link, without the leading number sign |
| `build_decisions_markdown(manifest_path)` | Lines of docs/DECISIONS_PENDING.md, built from the failure manifest | The whole page as one string that ends in a line break |

### `R/strobe_flowchart.R`

| Function | What it does | Returns |
|---|---|---|
| `read_study_table(...)` | Read a table of the project without messages | A tibble |

### `R/utils_affiliation.R`

| Function | What it does | Returns |
|---|---|---|
| `.normalize_aff(x)` | Normalize an Affiliation String for Fixed-String Matching | Character scalar or vector |

### `R/utils_author_counts.R`

| Function | What it does | Returns |
|---|---|---|
| `say_author_counts(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `plain_doi(doi)` | Write a DOI in one way, so that two sources can be compared | The DOIs in lower case, without the address |

### `R/utils_candidate_merge.R`

| Function | What it does | Returns |
|---|---|---|
| `say_merge(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `standardise_pool(candidate_pool)` | Give an empty pool the two key columns, and store every column as text | The pool with text columns, or an empty one with `abstract_id` and `pmid` |
| `find_new_pairs(source_candidates, candidate_pool)` | Pairs of abstract and PMID that the pool does not hold yet | A tibble of distinct `abstract_id` and `pmid` pairs, without blank PMIDs |
| `drop_supplement_records(publication_details, cfg, is_supplement)` | Remove records of the congress supplement itself | The rows that are not supplement records |

### `R/utils_chance_labels.R`

| Function | What it does | Returns |
|---|---|---|
| `aagl_group_names()` | The name of each group of the AAGL study, as a reader should see it | A tibble with the columns `predictor`, `group` and `group_name` |

### `R/utils_chance_report.R`

| Function | What it does | Returns |
|---|---|---|
| `say_chance_report(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `write_p_value(p_value)` | Write a p value, never as zero | Text such as `p = 0.067` or `p < 0.001` |
| `start_sentence(words)` | Start a sentence with a capital letter | The text with its first letter in upper case |
| `count_in_words(count)` | Write a count in words up to ten | Text such as `four`, or the number itself above ten |
| `name_the_groups(chances, group_names)` | Add the reader's name of each group, and stop where one is missing | `chances` with the column `group_name` |
| `journal_look()` | The look of the figures: white, sans serif, black axes, 10 points | A ggplot2 theme |
| `start_sentence_each(words)` | Start each text of a vector with a capital letter | The texts with an upper-case first letter |
| `save_journal_figure(figure, figure_folder, file_stem, height, verbose, width)` | Save a figure as PNG, PDF and TIFF at 300 dots per inch | The three paths |

### `R/utils_crossref.R`

| Function | What it does | Returns |
|---|---|---|
| `.epmc_query(query, max_results)` | Run a Single Europe PMC REST Query and Parse Results | A `tibble` with columns: `pmid`, `doi`, `epmc_title`, `epmc_first_author`, `epmc_journal`, `epmc_year`, `epmc_abstract`, `source` (`"europmc"`) |
| `.title_keywords(title, n)` | Extract Distinctive Keywords from a Title for API Queries | Character vector of up to `n` unique lowercase keywords, each at least 4 characters long and not in the internal stopword list |
| `.author_lastname(normalized_author)` | Extract Last Name from a Normalized Author String | Character scalar with the last-name portion, or `NULL` if the input is `NA` or empty |
| `.openalex_query(base_url, search_term, date_filter, max_results, email)` | Execute a Single OpenAlex API Query and Parse Results | A `tibble` with `oa_id`, `pmid`, `doi`, `oa_title`, `oa_first_author`, `oa_last_author`, `oa_all_authors`, `oa_journal`, `oa_year`, `oa_pub_date`, `oa_affiliation`, `oa_country` |
| `.s2_query(base_url, search_term, year_filter, max_results)` | Execute a Single Semantic Scholar Bulk Search Query | A `tibble` with `s2_id`, `pmid`, `doi`, `s2_title`, `s2_first_author`, `s2_last_author`, `s2_all_authors`, `s2_journal`, `s2_year`, `s2_pub_date` |

### `R/utils_flow_chart.R`

| Function | What it does | Returns |
|---|---|---|
| `flow_chart_boxes(flow_counts, video_outcomes, congress_years)` | Where each box of the flow chart stands and what it says | Tibble, one row per box, with its corners, heading, number and text |

### `R/utils_openalex_author.R`

| Function | What it does | Returns |
|---|---|---|
| `say_openalex(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `text_or_na(field_value)` | Return a text value, or NA when the field is absent | One string: the first value, or NA |
| `work_to_row(work, strategy_label)` | Turn one OpenAlex work into a row | A one-row tibble: identifiers, title, first, last and all authors, journal, date, `oa_strategy` and `source` |
| `fetch_or_stop(fetch_works, ...)` | Ask OpenAlex once, and stop if it did not answer | What `fetch_works` returned |
| `run_openalex_author_search(abstracts, checkpoint_path, date_start, date_end, search_one, pause_seconds, verbose)` | Run the author search for every abstract, resuming from a checkpoint | A tibble of every paper found in this and earlier runs, with its `abstract_id` |

### `R/utils_pending_adjudications.R`

| Function | What it does | Returns |
|---|---|---|
| `say_pending(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `check_rulings(rulings, cohort)` | Stop unless the rulings can be projected | TRUE, invisibly |
| `wilson_percent(n_published, n_evaluated)` | Wilson interval in percent, as the headline rate uses | Two numbers: the lower and upper 95% limits, in percent |

### `R/utils_publication_models.R`

| Function | What it does | Returns |
|---|---|---|
| `say_publication_models(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `prepare_model_rows(abstract_table, predictors, needed, verbose)` | Check the input, keep the complete rows and build the formula | A list with the complete rows and the right-hand side of the formula |

### `R/utils_reproduction.R`

| Function | What it does | Returns |
|---|---|---|
| `same_value(saved_value, rebuilt_value, tolerance)` | Is this the same value, up to a small relative difference? | A logical vector |
| `read_as_text(file_path)` | Read a CSV or text file as a table of text | A tibble |

### `R/utils_saved_inputs.R`

| Function | What it does | Returns |
|---|---|---|
| `say_saved_inputs(verbose, template, ...)` | Print one line to the console | NULL, invisibly |

### `R/utils_senior_author.R`

| Function | What it does | Returns |
|---|---|---|
| `say_senior_author(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `count_papers_by_year(author_id, fetch_works)` | Count the earlier papers of one author, by year, in OpenAlex | A tibble with `paper_year` and `paper_count` |
| `group_senior_experience(earlier_papers)` | Sort the number of earlier papers into five groups | An ordered set of groups as a factor |
| `check_senior_effect(model_rows, predictors, check_name)` | Odds ratio for twice as many earlier papers, with its interval | One row: the check, the odds ratio, its interval and p value, and the number of abstracts |

### `R/utils_source_chart.R`

| Function | What it does | Returns |
|---|---|---|
| `say_source_chart(verbose, template, ...)` | Print one line to the console | NULL, invisibly |
| `was_returned(published_papers, returned_papers)` | Was each paper returned for its own abstract? | A logical vector, one per published paper |

### `scripts/audit_cohort_completeness.R`

| Function | What it does | Returns |
|---|---|---|
| `fetch_year(year)` | Fetch one congress year's JMIG November deposit from Crossref, cached | List of Crossref work items |

### `scripts/backfill_affiliations_from_cache.R`

| Function | What it does | Returns |
|---|---|---|
| `parse_affiliations(html_txt)` | Affiliations of one ScienceDirect page, as a list named by affiliation ID | A named list of affiliations |
| `parse_affiliations_union(html_txt)` | Every distinct affiliation on one page, in printed order | Character vector of affiliations, each once |
| `parse_authors_json(html_txt, aff_map)` | Authors of one ScienceDirect page, each with an affiliation | A tibble, one row per author: `position`, `given_name`, `surname` and `affiliation` (several joined with " \| ", or NA) |
| `null_or_na(x)` | Is a value NULL, empty or a single NA? **Nothing uses it** | TRUE or FALSE |
| `pii_from_doi(doi)` | Read the ScienceDirect article number (PII) from a link | The article number, or NA |

### `scripts/backfill_sciencedirect_snippets.R`

| Function | What it does | Returns |
|---|---|---|
| `get_pii_from_crossref(doi)` | Ask CrossRef for the ScienceDirect article number (PII) of a DOI, or NA | The article number, or NA when CrossRef did not answer or does not hold it |
| `fetch_snippets(pii)` | Get the abstract text of one ScienceDirect article | The abstract text, or NA |
| `parse_snippets(html_txt)` | Abstract text of a downloaded page, or its preview when that is all | One string with the section headings left in, or NA |

### `scripts/build_docs_metadata.R`

| Function | What it does | Returns |
|---|---|---|
| `inventory_paths()` | Every data file that docs/DATA_INVENTORY.md has to list | Character vector of full paths |
| `measure_file(path, tracked)` | Measure one file: shape, size, age, git status | One-row tibble |

### `scripts/build_function_reference.R`

| Function | What it does | Returns |
|---|---|---|
| `shared_file_topics()` | What each file of shared functions is for | Topics named by file, in the order the guide lists them |
| `rd_to_markdown(rd_text)` | Turn Rd markup into plain Markdown, on one line | The text on one line, with code in backticks and `\|` escaped for a table |
| `first_sentence(text)` | The first sentence of a text | The text up to the first full stop that ends a sentence, or all of it |
| `opening_sentences(text, short_length)` | The first sentence, and the second too when the first only names a type | One or two sentences, as one string |
| `describe_users(users)` | Name the files that use a function | One string |
| `format_helpers(in_file)` | Table of the helpers in one file | Character vector of Markdown lines |
| `format_main_function(one_function)` | Lines that describe one main function | Character vector of Markdown lines |
| `format_function_reference(function_docs)` | The whole guide, one element per line | Character vector of Markdown lines |

### `scripts/build_gold_standard.R`

| Function | What it does | Returns |
|---|---|---|
| `verify_one(row)` | Search PubMed by several routes for the paper of one abstract | A one-row tibble with the best candidate by title similarity |

### `scripts/build_lockfile.R`

| Function | What it does | Returns |
|---|---|---|
| `record_for(p)` | The renv.lock entry of one installed package, or NULL | A list with the package's name, version and source, or NULL when it is not installed |

### `scripts/build_script_reference.R`

| Function | What it does | Returns |
|---|---|---|
| `mark_files(text)` | Put the file names of a header field in backticks | The text as Markdown |
| `format_script(one_script)` | Lines that describe one script | Character vector of Markdown lines |
| `pipeline_steps(root)` | The steps of 00_run_all.R, with the scripts each one runs | A tibble with `step`, the printed heading, and `path` |
| `format_script_reference(script_docs)` | The whole guide, one element per line | Character vector of Markdown lines |

### `scripts/compare_with_videos.R`

| Function | What it does | Returns |
|---|---|---|
| `read_main_results(results_folder)` | The main results of one analysis in one table | Tibble with `measure`, `value` and `p_value` |

### `scripts/completion_report.R`

| Function | What it does | Returns |
|---|---|---|
| `f(k, v)` | Print one line of the report: a label and its value | NULL |
| `read_if(p)` | Read a CSV file of the repository, or NULL when it is not there | A tibble, or NULL |

### `scripts/elsevier_api_probe.R`

| Function | What it does | Returns |
|---|---|---|
| `hit(url, query, insttoken)` | Send one request to the Elsevier API | The httr response, or NULL |
| `report(r, label)` | Print the outcome of one request, and return its status code | The HTTP status code, invisibly |
| `.err_of(r)` | Short reason for a refused Elsevier request | The service's own status code, or the first 60 characters of its reply |
| `scopus_indexed(doi)` | How many Scopus records carry this DOI | A whole number, or NA |

### `scripts/estimand_drift_report.R`

| Function | What it does | Returns |
|---|---|---|
| `flatten_fp(x, prefix)` | Flatten nested settings into one list, with names such as "a.b" | A named list of strings |

### `scripts/function_docs_tools.R`

| Function | What it does | Returns |
|---|---|---|
| `documented_files(root)` | Files whose top-level functions must be documented | Character vector of full paths |
| `split_roxygen_tags(roxygen_lines)` | Split a roxygen block into its tags | A list with one entry per tag: its name, `tag`, and its `lines` |
| `pick_tags(roxygen_tags, tag_name)` | All tags of one kind | The matching entries, possibly none |
| `tag_text(roxygen_tags, tag_name)` | One tag as a single squished string, or NA | One string |
| `title_text(roxygen_tags)` | The title: @title, or the first paragraph of an untagged block | One string, "" when there is no title |
| `documented_arguments(roxygen_tags)` | Argument names a block documents | Character vector |
| `documented_imports(roxygen_tags)` | Outside functions a block imports, as "package::function" | Character vector |
| `is_function_definition(expression)` | Is this expression `name <- function(...)`? | TRUE or FALSE |
| `read_file_docs(path, root)` | Read the documentation of every top-level function in one file | A tibble, one row per function: where it is, its arguments, and what its comment block says |
| `read_function_docs(root, verbose)` | Read the documentation of every function in the repository | A tibble, one row per function, as `read_file_docs()` returns it |
| `split_examples(example_lines)` | Split examples at their numbered comments, "# 1 | A list of character vectors, one per example |
| `examples_need_network(example_lines)` | Were these examples marked as not to be run? | TRUE or FALSE |
| `unused_arguments(example_lines, function_name, function_body)` | Arguments one example never passes to the function | Character vector of argument names |
| `called_imports(function_body, own_names)` | Outside functions a definition calls, as "package::function" | Sorted character vector |
| `find_users(function_docs, root)` | Files that use each function | A list with one character vector of paths per row, in the same order |
| `describe_doc_problems(one_function, own_names)` | Everything wrong with one function's comment block | Character vector of problems |
| `find_doc_problems(function_docs)` | Check every function against the documentation standard | A tibble with `path`, `function_name` and `problem` |
| `load_shared_functions(root, last_file, parent_env)` | Load the shared functions without running library() or source() | An environment that holds the functions |
| `run_example_code(example_lines, shared_functions)` | Run example code and write each result under the call that made it | The code, with `#>` lines holding what R printed |
| `find_wrong_outputs(function_docs, root, parent_env)` | Examples whose shown output is not what R returns | A tibble, one row per function whose examples are wrong: the first line that differs, as `shown` and as `actual` |

### `scripts/ingest_jmig_2017_json.R`

| Function | What it does | Returns |
|---|---|---|
| `pii_to_sd(jmig_pii)` | Rewrite a printed article number (PII) the way ScienceDirect does | The number without dashes and brackets, "S1553465017304533" |

### `scripts/prefill_algorithm_decisions.R`

| Function | What it does | Returns |
|---|---|---|
| `pick(df, col)` | First value of a column as text, or NA when there is none | One string |

### `scripts/rescue_2016.R`

| Function | What it does | Returns |
|---|---|---|
| `fetch_listing(url, max_attempts)` | Download a listing page, waiting longer after each refusal | The page source, as one string |
| `parse_sd_item(el)` | Turn one article of a ScienceDirect listing into a row | A one-row tibble with the columns that `R/01b_parse_web.R` writes |
| `sd_pii(u)` | Article number (PII) in a ScienceDirect link | The article number, or NA |
| `fetch_cached(u, max_attempts)` | Article page from the cache, or downloaded and then cached | The page source as one string, or NA |
| `get_section(d, ...)` | Text of the first of these sections that the abstract has | One string, or NA |

### `scripts/script_docs_tools.R`

| Function | What it does | Returns |
|---|---|---|
| `script_files(root)` | Files whose header comment is checked | Character vector of full paths |
| `is_function_file(relative_path)` | Does this file only define functions for other files? | TRUE or FALSE, one per path |
| `header_lines(source_lines)` | The comment block at the top of a script | The lines up to the first line of code, without the leading `#` and without a `#!` line |
| `header_field(header, field_name)` | One field of a header, such as "Reads" | The text on one line, or NA when the header has no such field |
| `files_named_in(text)` | File names in a text, with "name.png,pdf" read as two files | Character vector of file names, without their folders |
| `is_data_file(name)` | Is this the name of a data, settings, figure or document file? | TRUE or FALSE, one per name |
| `files_used_by(script_expressions)` | Data files that the code of a script names | Character vector of file names, without their folders |
| `sourced_scripts(path)` | Scripts that another script runs with source(), in order | Character vector of paths from the top of the repository |
| `read_script_docs(root, verbose)` | Read the header of every script | A tibble, one row per script: `path`, `title`, `about` (the text between the title and the fields), `reads`, `writes`, `needs`, `run`, `files_used` and `in_run_all` |
| `describe_script_problems(one_script)` | Everything wrong with one script's header | Character vector of problems |
| `find_script_problems(script_docs)` | Check every header against the code under it | A tibble with `path` and `problem` |

### `scripts/warm_sd_cache.R`

| Function | What it does | Returns |
|---|---|---|
| `get_arg(name, default)` | Value that follows a command-line option, or a default | The value as text, or `default` as given |

### `deploy_shiny.R`

| Function | What it does | Returns |
|---|---|---|
| `copy_if(src, dst)` | Copy a file into the app folder, and warn when it is missing | Nothing of use |

### `shiny/adjudication_app/app.R`

| Function | What it does | Returns |
|---|---|---|
| `app_path(...)` | Path of a data file: the deployed bundle first, then the repository | One path |
| `get_sheet_id()` | ID of the Google Sheet, from GOOGLE_SHEETS_ID or else config.yml | One string, or NULL when neither holds it |
| `gs_auth_init()` | Sign in to Google Sheets with the service account's key file | TRUE when a key file worked |
| `gs_available()` | Can the app reach its Google Sheet? **Nothing uses it** | TRUE or FALSE |
| `empty_decisions()` | A decision table with every column and no rows | A tibble with zero rows and the columns of `DECISION_COLS`, all text |
| `gs_read_decisions(sheet_id)` | Read every decision from the Google Sheet | A tibble with the columns of `DECISION_COLS`, all text |
| `gs_ensure_headers(sheet_id)` | Add missing `DECISION_COLS` to the right of the sheet's header row | TRUE, or FALSE with a warning when the sheet could not be changed |
| `gs_append_decision(sheet_id, new_row)` | Add one decision below the last row of the Google Sheet | TRUE, or FALSE with a warning when nothing was saved |
| `gs_all_decisions(sheet_id)` | Every decision in the Google Sheet. **Nothing uses it** | What `gs_read_decisions()` returns |
| `gs_dedup_sheet(sheet_id)` | Rewrite the Google Sheet with one row per abstract and reviewer. **Nothing uses it** | NULL, invisibly, or the result of its last message |
| `load_data(use_gs, sheet_id)` | Read everything the app shows into one list | A list of five tibbles: `review_queue`, `candidates`, `scores_detail`, `decisions` and `abstracts` |
| `dedup_decisions(decisions)` | Keep the latest decision of each reviewer on each abstract | The remaining rows, with `reviewer` in capitals |
| `help_icon(text)` | A question mark that shows a hint when pointed at | A Shiny tag |
| `server(input, output, session)` | Server side of the review app | Nothing |
