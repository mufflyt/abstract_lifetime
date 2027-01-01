# Pipeline

What happens to the data, step by step, in the order of `00_run_all.R`. To rebuild the
saved results without searching again, run `reproduce.R`
([REPRODUCIBILITY.md](REPRODUCIBILITY.md)).

- For the files each script reads and writes, and how to run it alone, see
  [SCRIPT_REFERENCE.md](SCRIPT_REFERENCE.md), which is generated from the code.
- For a machine-readable version, see
  [`pipeline_manifest.yml`](pipeline_manifest.yml).
  `tests/testthat/test-script_docs.R` checks it against the code.

## The steps at a glance

| Step | What it does | What comes out |
|---|---|---|
| 1, 1d | Read the supplements and tell orals from videos | 1,154 presentations |
| 2 to 2d | Leave out 48 videos, clean titles and authors, recover missing text | 1,106 abstracts, the cohort |
| 3, 3b, 3c | Search five indexes for papers | 65,697 pairs of abstract and paper |
| 4 | Score every candidate and pick the best | one class per abstract |
| 5 | Attach the chosen paper, list what people must review | 285 abstracts to review |
| review | People decide in the app. This is not part of the run | the decision log |
| 5b to 5h8 | Add publication types, citations and author demographics | 88 columns per abstract |
| 5i | Compare each abstract with its paper | a description, used by nothing else |
| 6 to 6c | Decide what was published, run the models and checks | 170 of 1,051 published |
| 7, 8, 8b | Make the tables, the figures and the flow chart | `output/tables/`, `output/figures/` |
| 9, 10 | Refresh the review app's data, record the R version | |

## What a run does and does not repeat

- **Reading the supplements is skipped** when the parsed table covers every
  congress, as it does here. ScienceDirect no longer answers, so it could not be
  repeated ([FAILURE_MODES.md](FAILURE_MODES.md) F1).
- **Searches continue from their checkpoints.** A finished abstract is not
  searched again, even after a query has changed (F6).
- **Human decisions are read, never made.** They come from
  `output/manual_review_decisions.csv`.
- **`R/01_parse_pdf.R` and `R/01c_compare_sources.R` run only if** the web pages
  could not be read, which has not happened.
- **The author demographics** run as part of the pipeline, as steps 5d to 5h8.
  `R/run_demographics.R` runs the same scripts alone. Until 2026-09-03 the last
  of them was missing from the pipeline (F8).

`output/abstracts_with_matches.csv` grows along the way. Step 5 creates it and
five later steps add columns in place, so the order matters. The list is in
[SOURCE_OF_TRUTH.md](SOURCE_OF_TRUTH.md#writers-of-outputabstracts_with_matchescsv).

---

## Data-flow diagram

```mermaid
flowchart TD
  subgraph SRC["External sources"]
    SD["ScienceDirect<br/>JMIG AAGL supplements<br/>12 issue URLs"]
    PM["PubMed E-utilities"]
    CR["CrossRef REST"]
    EP["Europe PMC REST"]
    OA["OpenAlex"]
    S2["Semantic Scholar"]
    OR["ORCID public API"]
    OP["CMS Open Payments"]
    NP["ABOG NPI file +<br/>NPPES DuckDB (local)"]
    GS["Google Sheet<br/>adjudication decisions"]
  end

  SD --> P1["01b_parse_web.R"]
  SD --> P1D["01d_tag_session_type.R"]
  P1 --> APW[("abstracts_parsed_web.csv<br/>1154 x 20")]
  P1D --> APW
  APW --> P2["02_clean_abstracts.R<br/>drops 48 videos"]
  P2 --> ACL[("abstracts_cleaned.csv<br/>1106 x 50")]
  PM --> P2B["02b_backfill_abstract_text.R"]
  SD --> P2C["backfill_sciencedirect_snippets.R"]
  P2B --> ACL
  P2C --> ACL

  ACL --> S3["03_search_pubmed.R<br/>6 strategies"]
  PM --> S3
  S3 --> PC[("pubmed_candidates.csv<br/>65697 pairs, not in git")]
  S3 --> PSR[("pubmed_strategy_results.csv")]
  ACL --> S3B["03b_search_crossref.R"]
  CR --> S3B
  EP --> S3B
  OA --> S3B
  S2 --> S3B
  S3B --> PC
  ACL --> S3C["03c_doi_chain_search.R"]
  OA --> S3C
  S3C --> PC

  ACL --> S4["04_score_matches.R<br/>10-component score"]
  PC --> S4
  S4 --> MS[("match_scores.csv<br/>1106 x 17")]
  S4 --> MSD[("match_scores_detailed.rds<br/>64718 scored candidates")]

  MS --> S5["05_adjudicate.R"]
  ACL --> S5
  PC --> S5
  S5 --> AWM[("abstracts_with_matches.csv<br/>1106 x 88")]
  S5 --> MRQ[("manual_review_queue.csv<br/>285")]

  MRQ --> SHINY["Shiny adjudication app"]
  GS <--> SHINY
  SHINY --> MRD[("manual_review_decisions.csv<br/>2372 x 56")]

  AWM --> ENR["09b, 09_enrich_authors, 09c,<br/>09d, 09e, 09f-09k, 10, 10b, 10d,<br/>10f, 10g"]
  PM --> ENR
  OA --> ENR
  OR --> ENR
  OP --> ENR
  NP --> ENR
  ENR --> SIDE[("sidecar CSVs<br/>gender_from_*, npi_matches,<br/>orcid_*, publication_metrics")]
  SIDE --> M10E["10e_merge_demographics.R<br/>11-tier gender waterfall"]
  M10E --> AWM

  AWM --> S6["06_analyze_results.R"]
  MRD --> S6
  S6 --> FAD[("final_analytical_dataset.csv<br/>1106 x 93")]
  S6 --> AIMS[("aim1-aim5, sensitivity,<br/>cox_ph_assumption")]
  S6 --> MODELS[("km_fit.rds, cox_model.rds,<br/>logistic_model.rds")]

  FAD --> S7["07_make_tables.R"]
  FAD --> S8["08_make_figures.R"]
  FAD --> SFC["strobe_flowchart.R"]
  S7 --> TABLES[("tables/table1-4")]
  S8 --> FIGS[("figures/figure2-8, S1-S4")]
  SFC --> STROBE[("figure1_strobe_flowchart")]

  MS --> VAL["validation_gold_standard.R"]
  VAL --> VM[("validation_metrics.csv")]
  MRD --> IRR["10_interrater.R"]
  IRR --> IRA[("interrater_agreement.csv")]
```

---

## Stage detail

Format: **INPUT → SCRIPT/FUNCTION → TRANSFORMATION → OUTPUT.**

### 1. `R/01b_parse_web.R` — supplement ingestion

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
- **Short-circuit**: if the CSV already has ≥ 80 × *n*<sub>congresses</sub> rows
  covering every configured year, the scrape is skipped entirely
  (`R/01b_parse_web.R:376-386`). In practice **the scrape never re-runs.**
- **Caveat**: truncated at ~100 items per congress. See
  [COHORT_ASSEMBLY.md](COHORT_ASSEMBLY.md) §5.

### 1d. `R/01d_tag_session_type.R` — programme section

- **In**: the same 12 URLs; `abstracts_parsed_web.csv` as a PII bridge.
- **Function**: `tag_one_congress()`, `merge_session()`.
- **Transformation**: `xml_find_all(page, "//h3[contains(@class,'section-title')] | //li[contains(@class,'js-article-list-item')]")`
  walked in document order, carrying the current section heading forward; the
  heading is collapsed to `Oral`/`Video`/`Poster` by substring.
- **Out**: `session_type` written **in place** into `abstracts_parsed_web.csv`,
  `abstracts_parsed.csv`, `abstracts_cleaned.csv` and
  `output/abstracts_with_matches.csv`.

### 2. `R/02_clean_abstracts.R` — cohort definition and predictor derivation

- **In**: `abstracts_parsed.csv`.
- **Transformation**, in order: impute `NA` session type to `Oral` and drop
  `Video` (**1,154 → 1,106**); strip `^\d+\s+[-–]\s*` session-number title
  prefixes; split and normalise author names (`normalize_author()`), setting the
  last author to `NA` when the ScienceDirect list was ellipsis-truncated; build
  `abstract_text` by concatenating the structured sections, falling back to
  `abstract_full_text`; extract 10 TF keywords; derive ~20 predictor variables
  by regex over `search_text = coalesce(abstract_full_text, abstract_text, title)`;
  classify `result_positivity`; compute an MD5 `abstract_hash`.
- **Out**: `data/processed/abstracts_cleaned.csv`, 1,106 × 50.
- **Caveat**: for 2012 to 2018 only the title is available here. Stage 2d works
  the predictors out again once the text has arrived.

### 2b. `R/02b_backfill_abstract_text.R`

- **In**: `abstracts_cleaned.csv` rows with `abstract_text` shorter than 10
  characters and a DOI; PubMed E-utilities.
- **Transformation**: `esearch` the DOI, `efetch` the XML (cached in
  `data/cache/pubmed_xml/`), concatenate `AbstractText` nodes.
- **Out**: `abstract_text` patched in place. Section columns are **not** filled.

### 2c. `scripts/backfill_sciencedirect_snippets.R`

- Same target column, from the cached ScienceDirect `#preview-section-snippets`
  panel. Together 2b and 2c raise `abstract_text` coverage for 2012–2018 from
  ~0% to 59–100%, except 2017 and 2018, which remain at 1/97 and 0/95.

### 2d. `R/02d_rederive_predictors.R` — predictors again, from the full text

- **In**: `abstracts_cleaned.csv`, `abstract_affiliations.csv`.
- **Transformation**: applies the rules of stage 2 to the recovered text, takes
  `is_academic` and `is_us_based` from the affiliations instead of the text, and
  clears 96 texts that held only a page footnote. Changes covariates only, never
  a title, an author or a keyword, because the search and the scores rest on
  those.
- **Caveat**: 14 abstracts from US hospitals count as foreign
  ([FAILURE_MODES.md](FAILURE_MODES.md) F22).

### 3. `R/03_search_pubmed.R` — six-strategy PubMed search

- **In**: `abstracts_cleaned.csv`; resume state in
  `data/cache/checkpoints/pubmed_search_checkpoint.rds`.
- **Functions**: `build_search_strategies()`, `rate_limited_search()`,
  `fetch_pubmed_details()`, `parse_pubmed_xml()`, `is_supplement_article()`.
- **Out**: `pubmed_candidates.csv` (one row per abstract × PMID),
  `pubmed_strategy_results.csv`, `output/search_strategy_efficacy.csv`.
- See [PUBLICATION_SEARCH.md](PUBLICATION_SEARCH.md) for every query.

### 3b. `R/03b_search_crossref.R` — four supplementary sources

CrossRef (only for abstracts with ≤ 2 PubMed hits), Europe PMC, OpenAlex and
Semantic Scholar for all abstracts. New PMIDs are resolved through
`fetch_pubmed_details()` and appended to `pubmed_candidates.csv`, which the
script **rewrites in place**.

### 3c. `R/03c_doi_chain_search.R` — reverse citation

Queries OpenAlex for works citing each abstract's own supplement DOI.
Output merged into the pool by stage 3b on the next run.

### 4. `R/04_score_matches.R` — composite scoring

- **In**: `abstracts_cleaned.csv` × `pubmed_candidates.csv`.
- **Functions**: `score_abstract_candidates()` → `score_match()` →
  `classify_match()`.
- **Out**: `match_scores.csv` (1,106 × 17, best candidate flattened) and
  `match_scores_detailed.rds` (list-column with all 64,718 scored candidates).
- See [MATCHING_ALGORITHM.md](MATCHING_ALGORITHM.md).

### 5. `R/05_adjudicate.R` — join publication metadata, build the review queue

- **In**: `abstracts_cleaned.csv`, `match_scores.csv`,
  `data/saved_inputs/linked_papers.csv`.
- **Transformation**: join the best PMID's publication fields; compute
  `pub_date` as the first day of the PubMed issue month and
  `months_to_pub = (pub_date − congress_date)/30.44`; blank the publication
  fields for `no_match`/`no_candidates`/`possible`; retain `excluded`
  abstracts in the cohort.
- **Out**: `output/abstracts_with_matches.csv`,
  `output/manual_review_queue.csv` (285 rows: `probable`, `possible` or any tie).

### 5b–5i. Enrichment (`09*` and `10*`)

See [AUTHOR_ENRICHMENT.md](AUTHOR_ENRICHMENT.md). Each script writes a sidecar
CSV; `10e_merge_demographics.R` joins them onto
`output/abstracts_with_matches.csv` and resolves the eleven-tier gender
waterfall.

### 6. `R/06_analyze_results.R` — decisions, outcome, and all five aims

- **In**: `output/abstracts_with_matches.csv`,
  `output/manual_review_decisions.csv`.
- **Functions**: `dedup_decisions_for_analysis()`, `assign_final_published()`
  (both in `R/utils_decisions.R`).
- **Out**: `output/final_analytical_dataset.csv` (1,106 × 93) plus the aim CSVs
  and six model RDS files. See
  [STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md).

### 7/8. Tables and figures

`R/07_make_tables.R` and `R/08_make_figures.R` take the decision rules from
`R/utils_decisions.R` and then adopt the outcome that stage 6 settled, so a table
or figure cannot disagree with the analysis about which abstracts were
published. Until 2026-09-03 each had its own copy of the rules
([FAILURE_MODES.md](FAILURE_MODES.md) F9).

`R/strobe_flowchart.R` produces the cohort figure with `stopifnot()` assertions,
and is now the only generator of one. `R/strobe_flow_diagram.R`, an older
DiagrammeR version of the same idea, was deleted on 2026-09-05: it was absent
from `00_run_all.R` and its outputs were gitignored, so it produced a third flow
diagram that nothing read.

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
