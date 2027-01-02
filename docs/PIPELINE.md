# Pipeline

What happens to the data, step by step, from the congress supplements to the results.

Two scripts run it:

| Command | Does | Time |
|---|---|---|
| `Rscript reproduce.R` | rebuilds the results from what the searches saved, and compares them with the results in git | about a minute, no network |
| `AAGL_REFRESH=true Rscript 00_run_all.R` | does everything again, searches included, and **overwrites the saved files** | 3 to 4 hours |

[REPRODUCIBILITY.md](REPRODUCIBILITY.md) says which one to use. The other two
descriptions of the pipeline are for looking things up:
[SCRIPT_REFERENCE.md](SCRIPT_REFERENCE.md) gives the files that each script reads and
writes, and [`pipeline_manifest.yml`](pipeline_manifest.yml) says the same for
programs. The tests compare both with the code.

## The steps at a glance

The steps marked ● are the ones that `reproduce.R` runs.

| Step | Script | What it does | What comes out |
|---|---|---|---|
| 1 | `01b_parse_web.R` | Reads the supplements | 1,154 presentations |
| 1d | `01d_tag_session_type.R` | Tells orals from videos | |
| 2 ● | `02_clean_abstracts.R` | Leaves out 197 videos, cleans titles and authors | **957 abstracts, the cohort** |
| 2b, 2c | `02b_backfill_abstract_text.R`, `backfill_sciencedirect_snippets.R` | Fetch missing abstract text | |
| 2f ● | `02f_restore_fetched_fields.R` | Puts the saved texts back where they cannot be fetched today | |
| 2d ● | `02d_rederive_predictors.R` | Works out design, sample size, location and so on | 682 abstracts with text, 50 columns each |
| 2e | `02e_full_author_counts.R` | Counts all authors, because the listing stops at five | |
| 2g | `02g_senior_author_papers.R` | Counts the papers each senior author had before the congress | |
| 3, 3b, 3c | `03_search_pubmed.R`, `03b_search_crossref.R`, `03c_doi_chain_search.R` | Search five indexes for papers | 65,697 pairs of abstract and paper |
| 4 | `04_score_matches.R` | Scores every pair and picks the best | one class per abstract |
| 5 ● | `05_adjudicate.R` | Attaches the chosen paper, lists what people must review | 243 abstracts to review |
| review | the [review app](https://mufflyt.shinyapps.io/aagl-adjudication/) | People decide. Not part of any run | the decision log |
| 5b to 5h8 | `09*.R` and `10*.R`, [listed below](#5b-to-5h8-authors-and-papers) | Add publication types, citations and author details | 88 columns per abstract |
| 5i ● | `09e_fidelity_checks.R` | Compares each abstract with its paper | a description that nothing else uses |
| 6 ● | `06_analyze_results.R` | Decides what was published, fits the main models | **179 of 933 published** |
| 6a2 to 6c ● | `06d_model_stability.R`, `06e_publication_models.R`, `06f_publication_sources.R`, `06g_senior_author.R`, `06b_missingness.R`, `validation_gold_standard.R`, `10_interrater.R` | Chances, robustness, sources, missing data, validation, agreement | tables in `output/` |
| 7, 8, 8b ● | `07_make_tables.R`, `08_make_figures.R`, `strobe_flowchart.R` | Tables, figures and the flow chart | `output/tables/`, `output/figures/` |
| 9 | `deploy.R` | Refreshes the review app's data | |
| 10 | `06c_session_snapshot.R` | Records the R version and the packages | |

## The same as a picture

Blue boxes need the network, the orange one needs people, and grey ones are files in
git that `reproduce.R` starts from.

```mermaid
flowchart TD
  SD["ScienceDirect<br/>12 congress supplements"] --> S1["Read<br/>1,154 presentations"]
  S1 --> S2["Clean<br/>957 oral presentations"]
  S2 --> S3["Search PubMed, CrossRef, Europe PMC,<br/>OpenAlex and Semantic Scholar"]
  S3 --> S4["Score<br/>65,697 pairs of abstract and paper"]
  S4 --> SAVED[("Saved scores and papers<br/>match_scores.csv<br/>data/saved_inputs/")]
  SAVED --> S5["Attach the best paper<br/>243 abstracts to review"]
  S5 --> REV["People decide<br/>in the review app"]
  REV --> LOG[("Decision log<br/>manual_review_decisions.csv")]
  S5 --> ENR["Add author details<br/>ORCID, NPPES, genderize.io and others"]
  ENR --> ACC[("abstracts_with_matches.csv<br/>957 x 88")]
  ACC --> S6["Analyze<br/>179 of 933 published"]
  LOG --> S6
  S6 --> FIN[("final_analytical_dataset.csv<br/>957 x 93")]
  FIN --> OUT["Tables, figures, sentences"]

  classDef net fill:#dbeafe,stroke:#1d4ed8,color:#111827;
  classDef people fill:#ffedd5,stroke:#c2410c,color:#111827;
  classDef saved fill:#e5e7eb,stroke:#4b5563,color:#111827;
  class SD,S1,S3,ENR net;
  class REV people;
  class SAVED,LOG,ACC,FIN saved;
```

## What a run does and does not repeat

- **Reading the supplements is skipped** when the parsed table covers every
  congress, as it does here. ScienceDirect no longer answers, so it could not be
  repeated ([FAILURE_MODES.md](FAILURE_MODES.md) F1).
- **Searches continue from their checkpoints.** A finished abstract is not
  searched again, even after a query has changed (F6).
- **Human decisions are read, never made.** They come from
  `output/manual_review_decisions.csv`.
- **Two steps run only if** the web pages could not be read, which has not happened:
  `R/01_parse_pdf.R` and `R/01c_compare_sources.R`.
- **The author details** are steps 5d to 5h8. `R/run_demographics.R` runs the same
  scripts alone. `R/10c_coauthor_triangulation.R` is run by hand.

`output/abstracts_with_matches.csv` grows along the way. Step 5 creates it and five
later steps add columns in place, so the order matters. The list is in
[SOURCE_OF_TRUTH.md](SOURCE_OF_TRUTH.md#writers-of-outputabstracts_with_matchescsv).

---

## Each step in detail

For every step: what goes **in**, what happens to it, and what comes **out**.

### 1. `R/01b_parse_web.R`: read the supplements

- **In**: 12 ScienceDirect issue URLs from `config.yml:congresses[*].sciencedirect_url`.
- **Functions**: `scrape_listing_page()`, `parse_sd_item()`,
  `fetch_sd_html_cached()`, `fetch_article_abstract()`.
- **Transformation**: fetch the issue listing; parse title, authors, page range,
  DOI, article URL, PDF URL and ScienceDirect subtype from each
  `li.js-article-list-item`; filter to conference abstracts; deduplicate by DOI
  then title; assign `abstract_id`; then fetch each article page (disk-cached in
  `data/cache/sd_html/`, 1,154 files) and extract structured abstract sections,
  falling back to the `#preview-section-snippets` panel for paywalled years.
- **Out**: `data/processed/abstracts_parsed_web.csv` and a byte-identical
  `abstracts_parsed.csv`. Grain: one presentation. 1,154 × 20.
- **Skipped** when the file already has at least 80 rows for every configured
  congress. In practice it never runs again.
- **Caveat**: the listing stops at about 100 items per congress. See
  [COHORT_ASSEMBLY.md](COHORT_ASSEMBLY.md) §5.

### 1d. `R/01d_tag_session_type.R`: oral or video

- **In**: the same 12 URLs; `abstracts_parsed_web.csv` as a PII bridge.
- **Function**: `tag_one_congress()`, `merge_session()`.
- **Transformation**: `xml_find_all(page, "//h3[contains(@class,'section-title')] | //li[contains(@class,'js-article-list-item')]")`
  walked in document order, carrying the current section heading forward; the
  heading is collapsed to `Oral`/`Video`/`Poster` by substring.
- **Out**: `session_type` written **in place** into `abstracts_parsed_web.csv`,
  `abstracts_parsed.csv`, `abstracts_cleaned.csv` and
  `output/abstracts_with_matches.csv`.

### 2. `R/02_clean_abstracts.R`: define the cohort

- **In**: `abstracts_parsed.csv`, `data/saved_inputs/video_presentations.csv`.
- **Transformation**, in order: impute `NA` session type to `Oral` and drop
  `Video` (**1,154 → 1,106**); drop the 149 that two reviewers marked as videos
  (**1,106 → 957**), with `exclude_videos()`; strip `^\d+\s+[-–]\s*` session-number title
  prefixes; split and normalise author names (`normalize_author()`), setting the
  last author to `NA` when the ScienceDirect list was ellipsis-truncated; build
  `abstract_text` by concatenating the structured sections, falling back to
  `abstract_full_text`; extract 10 TF keywords; derive ~20 predictor variables
  by regex over `search_text = coalesce(abstract_full_text, abstract_text, title)`;
  classify `result_positivity`; compute an MD5 `abstract_hash`.
- **Out**: `data/processed/abstracts_cleaned.csv`, 957 × 50.
- **Later steps** still hold the 149 in tables that were made before 2027-01-01, such as
  the scores and the author details. Each analysis step keeps only the abstracts of this
  file.
- **Caveat**: for 2012 to 2018 only the title is available here. Stage 2d works
  the predictors out again once the text has arrived.

### 2b. `R/02b_backfill_abstract_text.R`: missing text from PubMed

- **In**: `abstracts_cleaned.csv` rows with `abstract_text` shorter than 10
  characters and a DOI; PubMed E-utilities.
- **Transformation**: `esearch` the DOI, `efetch` the XML (cached in
  `data/cache/pubmed_xml/`), concatenate `AbstractText` nodes.
- **Out**: `abstract_text` patched in place. Section columns are **not** filled.

### 2c. `scripts/backfill_sciencedirect_snippets.R`: missing text from previews

- Same column, from the cached ScienceDirect `#preview-section-snippets` panel.
  Together 2b and 2c give 59% to 90% of the abstracts of 2012 to 2016 a text. 2017
  and 2018 have none.

### 2f. `R/02f_restore_fetched_fields.R`: the saved texts

- **In**: `abstracts_cleaned.csv` and `data/saved_inputs/fetched_abstract_fields.csv`.
- Steps 2b and 2c depend on services that change or refuse. This step fills what they
  could not fetch today from the copy in git, so a rerun starts from the same texts.

### 2d. `R/02d_rederive_predictors.R`: study characteristics, from the full text

- **In**: `abstracts_cleaned.csv`, `abstract_affiliations.csv`.
- **Transformation**: applies the rules of stage 2 to the recovered text, takes
  `is_academic` and `is_us_based` from the affiliations instead of the text, and
  clears 96 texts that held only a page footnote. Changes covariates only, never
  a title, an author or a keyword, because the search and the scores rest on
  those.
- **Caveat**: 14 abstracts from US hospitals count as foreign
  ([FAILURE_MODES.md](FAILURE_MODES.md) F22).

### 2e. `R/02e_full_author_counts.R`: all authors

- ScienceDirect cuts a list at five names. This step asks OpenAlex for the full count,
  by the abstract's DOI, and saves it in `data/processed/openalex_author_counts.csv`.
  Step 6 uses it for the 335 lists that were cut.

### 2g. `R/02g_senior_author_papers.R`: the senior author's earlier papers

- Asks OpenAlex who the last author of each abstract is, and how many articles and reviews
  that person had in PubMed from the years before the congress. Saved in
  `data/saved_inputs/senior_author_papers.csv`, so a rerun asks nothing. Only step 6a5
  uses it.

### 3. `R/03_search_pubmed.R`: search PubMed, six ways

- **In**: `abstracts_cleaned.csv`; resume state in
  `data/cache/checkpoints/pubmed_search_checkpoint.rds`.
- **Functions**: `build_search_strategies()`, `rate_limited_search()`,
  `fetch_pubmed_details()`, `parse_pubmed_xml()`, `is_supplement_article()`.
- **Out**: `pubmed_candidates.csv` (one row per abstract × PMID),
  `pubmed_strategy_results.csv`, `output/search_strategy_efficacy.csv`.
- See [PUBLICATION_SEARCH.md](PUBLICATION_SEARCH.md) for every query.

### 3b. `R/03b_search_crossref.R`: search four more indexes

CrossRef (only for abstracts with ≤ 2 PubMed hits), Europe PMC, OpenAlex and
Semantic Scholar for all abstracts. New PMIDs are resolved through
`fetch_pubmed_details()` and appended to `pubmed_candidates.csv`, which the
script **rewrites in place**.

### 3c. `R/03c_doi_chain_search.R`: papers that cite the abstract

Queries OpenAlex for works citing each abstract's own supplement DOI.
Output merged into the pool by stage 3b on the next run.

### 4. `R/04_score_matches.R`: score the candidates

- **In**: `abstracts_cleaned.csv` × `pubmed_candidates.csv`.
- **Functions**: `score_abstract_candidates()` → `score_match()` →
  `classify_match()`.
- **Out**: `match_scores.csv` (1,106 × 17, the best candidate of each abstract) and
  `match_scores_detailed.rds` (all 64,718 scored pairs). Both were made before the 149
  marked videos were left out, and 57,157 of the pairs belong to the 957 abstracts of the
  study.
- Step 4b, `scripts/update_saved_inputs.R`, then adds the details of papers that are
  new to `data/saved_inputs/linked_papers.csv`. Later steps read them from there.
- See [MATCHING_ALGORITHM.md](MATCHING_ALGORITHM.md).

### 5. `R/05_adjudicate.R`: attach the paper, list what to review

- **In**: `abstracts_cleaned.csv`, `match_scores.csv`,
  `data/saved_inputs/linked_papers.csv`.
- **Transformation**: join the best PMID's publication fields; compute
  `pub_date` as the first day of the PubMed issue month and
  `months_to_pub = (pub_date − congress_date)/30.44`; blank the publication
  fields for `no_match`/`no_candidates`/`possible`; retain `excluded`
  abstracts in the cohort.
- **Out**: `output/abstracts_with_matches.csv`,
  `output/manual_review_queue.csv` (243 rows: `probable`, `possible` or any tie).

### 5b to 5h8: authors and papers

Each script looks in one source and writes a small table of its own.
`10e_merge_demographics.R` joins them at the end and settles the gender from eleven
sources in a fixed order. [AUTHOR_ENRICHMENT.md](AUTHOR_ENRICHMENT.md) explains how
far each value can be trusted.

| Step | Script | Adds |
|---|---|---|
| 5b | `R/09b_enrich_pub_types.R` | the type of the paper, such as trial or review |
| 5c | `R/09_enrich_authors.R` | full names and affiliations from the paper |
| 5d | `R/09c_author_characteristics.R` | a description of the authors |
| 5e | `R/09d_enrich_metrics.R` | citations and journal impact |
| 5f | `scripts/backfill_affiliations_from_cache.R` | affiliations from the congress pages |
| 5g | `R/09e_enrich_orcid.R` | the first author in ORCID |
| 5h | `R/10_npi_matching.R` | the NPI of US first authors |
| 5h2 to 5h6b | `R/09f_enrich_gender_from_pubmed.R`, `R/09g_gender_from_orcid.R`, `R/09h_gender_from_obgyn_pubs.R`, `R/09i_gender_from_openalex.R`, `R/09j_gender_from_open_payments.R`, `R/09k_gender_from_nppes.R` | gender, one source each |
| 5h7 | written out in `00_run_all.R` | one first name from all sources |
| 5h8 | `R/10b_resolve_names_openalex.R`, `R/10d_orcid_demographics.R`, `R/10f_senior_author_triangulation.R`, `R/10g_second_author_triangulation.R`, `R/10e_merge_demographics.R` | remaining names, then everything joined |

### 5i. `R/09e_fidelity_checks.R`: compare the abstract with its paper

- **Out**: `data/processed/fidelity_checks.csv`, 212 rows, one for each `definite` or
  `probable` abstract. It says whether the title and the first author changed. No
  other step uses it.

### 6. `R/06_analyze_results.R`: the outcome and the main models

- **In**: `output/abstracts_with_matches.csv`,
  `output/manual_review_decisions.csv`.
- **Functions**: `dedup_decisions_for_analysis()`, `assign_final_published()`
  (both in `R/utils_decisions.R`).
- **Out**: `output/final_analytical_dataset.csv` (957 × 93), the tables for each
  aim, and the fitted models. See
  [STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md).

### 6a2 to 6c. What else the data say, and how sure we are

| Step | Script | Answers | Writes |
|---|---|---|---|
| 6a2 | `R/06d_model_stability.R` | Do the findings hold in other samples? | `model_predictor_stability.csv`, `model_leave_one_congress_out.csv` |
| 6a3 | `R/06e_publication_models.R` | What is the chance of a paper in each group? | `publication_chances.csv`, `congress_year_model.csv`, `author_count_curve.csv`, `results_sentences.csv`, two figures |
| 6a4 | `R/06f_publication_sources.R` | Which searches found the papers? | `publication_sources.csv`, `publication_source_combinations.csv`, the UpSet chart |
| 6a5 | `R/06g_senior_author.R` | Does the senior author's experience go with publication? | `senior_author_chances.csv`, `senior_author_checks.csv`, `senior_author_model.csv`, one figure |
| 6b0 | `R/06b_missingness.R` | What is missing, and do the unresolved abstracts differ? | `missingness_*`, `unresolved_vs_evaluated.csv` |
| 6b | `R/validation_gold_standard.R` | How does the matching compare with another search, on 50 abstracts, 44 of them in the study? | `validation_metrics.csv` |
| 6c | `R/10_interrater.R` | How often do two reviewers agree? | `interrater_agreement.csv` |

### 7, 8 and 8b. Tables and figures

`R/07_make_tables.R` and `R/08_make_figures.R` take the decision rules from
`R/utils_decisions.R` and then adopt the outcome that stage 6 settled, so a table
or figure cannot disagree with the analysis about which abstracts were
published. Until 2026-09-03 each had its own copy of the rules
([FAILURE_MODES.md](FAILURE_MODES.md) F9).

`R/strobe_flowchart.R` draws Figure 1. It checks its own arithmetic and stops when the
boxes do not add up. It saves every number of the chart in `output/flow_counts.csv`.

### 9 and 10. The app and the record

The review app is `shiny/adjudication_app/app.R`. `shiny/adjudication_app/deploy.R` rebuilds the review app's data and checks it. It
publishes the app only with `SHINY_DEPLOY=true`. `R/06c_session_snapshot.R` writes the
R version and the packages to `output/session_snapshot.txt`.

---

## Functions and scripts

Every function is described in [FUNCTION_REFERENCE.md](FUNCTION_REFERENCE.md) and
above its definition. Every script is described in
[SCRIPT_REFERENCE.md](SCRIPT_REFERENCE.md) and in its header. Both guides are
generated, and the tests fail when one is out of date:

```bash
Rscript scripts/build_function_reference.R
Rscript scripts/build_script_reference.R
```

Two more scripts are run by hand: `scripts/build_docs_metadata.R` writes the data
dictionary and the file list, and `scripts/audit_cohort_completeness.R` compares what was
read with CrossRef's list of each supplement.
