<!-- GENERATED FILE. Do not edit by hand.
     Source: the header comment of every script
     Regenerate: Rscript scripts/build_script_reference.R -->

# Script reference

87 scripts: 49 that `00_run_all.R` runs, in the order below, and 38 for other work.
Another 35 files only define functions.

The file names come from the scripts' headers, and
`tests/testthat/test-script_docs.R` checks each header against the code. Run
everything from the top folder of the repository. Scripts that need the
network save their progress, so they can be stopped and started again.

For what the steps do to the data, see [PIPELINE.md](PIPELINE.md). For the
functions, see [FUNCTION_REFERENCE.md](FUNCTION_REFERENCE.md).

## The pipeline

**`00_run_all.R`**: search again and run every step of the pipeline, in order

- **Reads:** `config.yml`, then what each step reads. Step 5h7 is written out below and reads `output/abstracts_with_matches.csv`, `data/processed/author_characteristics.csv` and `data/processed/gender_from_pubmed.csv`. Step 1 checks for `data/processed/abstracts_parsed.csv`, `data/processed/abstracts_parsed_web.csv` and `data/processed/abstracts_parsed_pdf.csv`
- **Writes:** `output/abstracts_with_matches.csv` (step 5h7), and what each step writes
- **Needs:** network access to PubMed, CrossRef, Europe PMC, OpenAlex, Semantic Scholar, ORCID and genderize.io. ENTREZ_KEY in ~/.Renviron makes the PubMed steps faster
- **Run:** `AAGL_REFRESH=true Rscript 00_run_all.R`

### Step 1: Data Ingestion

**`R/01b_parse_web.R`**: read the congress supplements from ScienceDirect

- **Reads:** `config.yml`, `data/processed/abstracts_parsed_web.csv`
- **Writes:** `data/processed/abstracts_parsed_web.csv`, `data/processed/abstracts_parsed.csv` (the same table)
- **Needs:** network access to sciencedirect.com, which now refuses it (HTTP 403)
- **Run:** `Rscript R/01b_parse_web.R`

**`R/01_parse_pdf.R`**: read the abstracts from a PDF, as a fallback

- **Reads:** `config.yml`, `data/raw/` (the PDF that `config.yml` names)
- **Writes:** `data/processed/abstracts_parsed_pdf.csv`, and `data/processed/abstracts_parsed.csv` when that is missing
- **Needs:** the supplement PDF, which is not in the repository
- **Run:** `Rscript R/01_parse_pdf.R`

**`R/01c_compare_sources.R`**: compare the web version with the PDF version

- **Reads:** `data/processed/abstracts_parsed_web.csv`, `data/processed/abstracts_parsed_pdf.csv`
- **Writes:** `data/processed/source_comparison.csv`
- **Run:** `Rscript R/01c_compare_sources.R`

### Step 1d: Session Type Tagging

**`R/01d_tag_session_type.R`**: tell oral presentations from videos

- **Reads:** `config.yml`, `data/processed/abstracts_parsed_web.csv`
- **Writes:** the column `session_type` in `data/processed/abstracts_parsed_web.csv`, `data/processed/abstracts_parsed.csv`, `data/processed/abstracts_cleaned.csv` and `output/abstracts_with_matches.csv`
- **Needs:** network access to sciencedirect.com
- **Run:** `Rscript R/01d_tag_session_type.R`

### Step 2: Cleaning Abstracts

**`R/02_clean_abstracts.R`**: define the cohort and clean titles and authors

- **Reads:** `config.yml`, `data/processed/abstracts_parsed.csv`, `data/saved_inputs/video_presentations.csv`
- **Writes:** `data/processed/abstracts_cleaned.csv`
- **Run:** `Rscript R/02_clean_abstracts.R`

### Step 2b: Abstract Text Backfill (PubMed XML)

**`R/02b_backfill_abstract_text.R`**: get missing abstract text from PubMed, for 2012 to 2018

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`
- **Writes:** `data/processed/abstracts_cleaned.csv` (`abstract_text` only), `output/backfill_coverage.csv`
- **Needs:** network access to PubMed. ENTREZ_KEY makes it faster
- **Run:** `Rscript R/02b_backfill_abstract_text.R`

### Step 2c: Abstract Text Backfill (ScienceDirect snippets)

**`scripts/backfill_sciencedirect_snippets.R`**: abstract text from public previews

- **Reads:** `data/processed/abstracts_cleaned.csv`
- **Writes:** `data/processed/abstracts_cleaned.csv` (`abstract_text` only)
- **Needs:** network access to CrossRef and sciencedirect.com for pages not in the cache
- **Run:** `Rscript scripts/backfill_sciencedirect_snippets.R`

### Step 2f: Saved Abstract Texts and Affiliations

**`scripts/update_saved_inputs.R`**: save what a new ruling or a new search needs

- **Reads:** `config.yml`, `data/saved_inputs/linked_papers.csv`, `data/saved_inputs/fetched_abstract_fields.csv`, `data/processed/abstracts_cleaned.csv`, `data/processed/match_scores.csv`, `data/saved_inputs/pubmed_search_hits.csv`, `data/processed/pubmed_strategy_results.csv`, `output/manual_review_decisions.csv`
- **Writes:** `data/saved_inputs/linked_papers.csv`, `data/saved_inputs/pubmed_search_hits.csv`, `data/saved_inputs/fetched_abstract_fields.csv`
- **Needs:** network access to PubMed when a paper is missing. ENTREZ_KEY makes it faster
- **Run:** `Rscript scripts/update_saved_inputs.R`

**`R/02f_restore_fetched_fields.R`**: put the saved abstract texts and affiliations back

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/saved_inputs/fetched_abstract_fields.csv`
- **Writes:** `data/processed/abstracts_cleaned.csv` (`abstract_text` and `affiliation_raw` only)
- **Run:** `Rscript R/02f_restore_fetched_fields.R`

### Step 2d: Re-derive Study Characteristics

**`R/02d_rederive_predictors.R`**: work out the study characteristics again, from the full text

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/processed/abstract_affiliations.csv`
- **Writes:** `data/processed/abstracts_cleaned.csv` (covariates and degenerate text only)
- **Run:** `Rscript R/02d_rederive_predictors.R`

### Step 2e: Full Author Counts (OpenAlex)

**`R/02e_full_author_counts.R`**: count all authors of each abstract

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/processed/openalex_author_counts.csv` (when there is one)
- **Writes:** `data/processed/openalex_author_counts.csv`
- **Needs:** network access to OpenAlex, and the openalexR package
- **Run:** `Rscript R/02e_full_author_counts.R`

### Step 2g: Senior Authors' Earlier Papers (OpenAlex)

**`R/02g_senior_author_papers.R`**: count the senior author's earlier papers

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/saved_inputs/senior_author_papers.csv` (when there is one)
- **Writes:** `data/saved_inputs/senior_author_papers.csv`
- **Needs:** network access to OpenAlex, and the openalexR package
- **Run:** `Rscript R/02g_senior_author_papers.R`

### Step 3: PubMed Search

**`R/03_search_pubmed.R`**: search PubMed for the paper of each abstract

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `data/cache/checkpoints/pubmed_search_checkpoint.rds`
- **Writes:** `data/processed/pubmed_candidates.csv`, `data/processed/pubmed_strategy_results.csv`, `output/search_strategy_efficacy.csv`, `data/cache/checkpoints/pubmed_search_checkpoint.rds`
- **Needs:** network access to PubMed, and hours on a first run. ENTREZ_KEY makes it faster
- **Run:** `Rscript R/03_search_pubmed.R`

### Step 3b: Supplementary Search

**`R/03b_search_crossref.R`**: search four more indexes

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `data/processed/pubmed_candidates.csv`, `data/processed/doi_chain_candidates.csv`, and the checkpoints named below
- **Writes:** `data/processed/pubmed_candidates.csv`, `data/processed/crossref_candidates.csv`, `data/processed/europmc_candidates.csv`, `data/processed/openalex_candidates.csv`, `data/processed/openalex_author_candidates.csv`, `data/processed/semantic_scholar_candidates.csv`, and in `data/cache/checkpoints/` `europmc_search_checkpoint.rds`, `openalex_search_checkpoint.rds`, `openalex_author_checkpoint.rds` and `semantic_scholar_checkpoint.rds`
- **Needs:** network access to CrossRef, Europe PMC, OpenAlex, Semantic Scholar and PubMed. The openalexR package for the author search
- **Run:** `Rscript R/03b_search_crossref.R`

### Step 3c: DOI-chain Search

**`R/03c_doi_chain_search.R`**: find papers that cite the abstract itself

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `data/processed/pubmed_candidates.csv`, `data/cache/checkpoints/doi_chain_checkpoint.rds`
- **Writes:** `data/processed/doi_chain_candidates.csv`, `data/cache/checkpoints/doi_chain_checkpoint.rds`
- **Needs:** network access to OpenAlex. PIPELINE_EMAIL is sent when it is set
- **Run:** `Rscript R/03c_doi_chain_search.R`

### Step 4: Scoring Matches

**`R/04_score_matches.R`**: score the candidates and pick the best one

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `data/processed/pubmed_candidates.csv`
- **Writes:** `data/processed/match_scores.csv` (one row per abstract), `data/processed/match_scores_detailed.rds` (every candidate)
- **Needs:** `pubmed_candidates.csv`, which is too large for git. Restore it with `scripts/rebuild_candidate_pool.R`
- **Run:** `Rscript R/04_score_matches.R`

### Step 4b: Saved Details of the Linked Papers

**`scripts/update_saved_inputs.R`**: save what a new ruling or a new search needs

- **Reads:** `config.yml`, `data/saved_inputs/linked_papers.csv`, `data/saved_inputs/fetched_abstract_fields.csv`, `data/processed/abstracts_cleaned.csv`, `data/processed/match_scores.csv`, `data/saved_inputs/pubmed_search_hits.csv`, `data/processed/pubmed_strategy_results.csv`, `output/manual_review_decisions.csv`
- **Writes:** `data/saved_inputs/linked_papers.csv`, `data/saved_inputs/pubmed_search_hits.csv`, `data/saved_inputs/fetched_abstract_fields.csv`
- **Needs:** network access to PubMed when a paper is missing. ENTREZ_KEY makes it faster
- **Run:** `Rscript scripts/update_saved_inputs.R`

### Step 5: Adjudication

**`R/05_adjudicate.R`**: attach the chosen paper and list what to review

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `data/processed/match_scores.csv`, `data/saved_inputs/linked_papers.csv`, `output/abstracts_with_matches.csv` (from an earlier run, when there is one)
- **Writes:** `output/abstracts_with_matches.csv`, `output/manual_review_queue.csv`
- **Needs:** a row in `linked_papers.csv` for every best candidate. `scripts/update_saved_inputs.R` adds the missing ones
- **Run:** `Rscript R/05_adjudicate.R`

### Step 5b: Publication Type Enrichment

**`R/09b_enrich_pub_types.R`**: add the publication type of every matched paper

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`
- **Writes:** `data/processed/matched_pub_types.csv`, `output/abstracts_with_matches.csv` (the columns `pub_types` and `pub_type_canonical`)
- **Needs:** network access to PubMed. ENTREZ_KEY makes it faster
- **Run:** `Rscript R/09b_enrich_pub_types.R`

### Step 5c: Author Enrichment

**`R/09_enrich_authors.R`**: full author names and affiliations of matched papers

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`
- **Writes:** `data/processed/authors_pubmed.csv` (one row per author per paper)
- **Needs:** network access to PubMed. ENTREZ_KEY makes it faster
- **Run:** `Rscript R/09_enrich_authors.R`

### Step 5d: Author Characteristics

**`R/09c_author_characteristics.R`**: describe the authors of each abstract

- **Reads:** `data/processed/authors_pubmed.csv`, `output/abstracts_with_matches.csv`, `data/processed/abstracts_cleaned.csv`, `data/validation/international_gender_lookup.csv`
- **Writes:** `data/processed/author_characteristics.csv`
- **Needs:** the gender package, and network access to genderize.io. GENDERIZE_API_KEY raises its daily limit. The list of teaching hospitals in `data/validation/` is read by `R/utils_affiliation.R`
- **Run:** `Rscript R/09c_author_characteristics.R`

### Step 5e: Citation Metrics

**`R/09d_enrich_metrics.R`**: add citation counts and a measure of journal impact

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`
- **Writes:** `data/processed/publication_metrics.csv`, `output/abstracts_with_matches.csv`
- **Needs:** network access to OpenAlex. PIPELINE_EMAIL is sent when it is set
- **Run:** `Rscript R/09d_enrich_metrics.R`

### Step 5f: Affiliation Backfill

**`scripts/backfill_affiliations_from_cache.R`**: affiliations from cached pages

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/cache/sd_html/<PII>.html`
- **Writes:** `data/processed/abstracts_cleaned.csv` (`affiliation_raw`), `data/processed/abstract_author_affiliations.csv`, `data/processed/abstract_affiliations.csv`
- **Needs:** the ScienceDirect cache, which is not in git and cannot be downloaded again
- **Run:** `Rscript scripts/backfill_affiliations_from_cache.R`

### Step 5g: ORCID Enrichment

**`R/09e_enrich_orcid.R`**: look up each first author in ORCID

- **Reads:** `data/processed/abstracts_cleaned.csv`, `output/abstracts_with_matches.csv`
- **Writes:** `data/processed/orcid_enrichment.csv`, `output/abstracts_with_matches.csv`
- **Needs:** network access to ORCID's public service. No key
- **Run:** `Rscript R/09e_enrich_orcid.R`

### Step 5h: NPI Matching

**`R/10_npi_matching.R`**: match US first authors to their NPI

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `output/abstracts_with_matches.csv`, `data/processed/author_characteristics.csv`, `data/processed/authors_pubmed.csv`, `data/processed/openalex_author_names.csv`, `data/processed/gender_from_pubmed.csv`, `data/processed/gender_from_obgyn_pubs.csv`, `data/processed/gender_from_openalex.csv`, `data/processed/gender_from_open_payments.csv`, `data/processed/gender_from_orcid.csv`, `data/processed/npi_matches.csv` (to avoid replacing a fuller table)
- **Writes:** `data/processed/npi_matches.csv`, or `data/processed/npi_matches_nogender.csv` when the new table would lose the gender column
- **Needs:** two files outside the repository: the ABOG-NPI list (ABOG_NPI_PATH) and the NPPES database (NPPES_DUCKDB_PATH)
- **Run:** `Rscript R/10_npi_matching.R`

### Step 5h2: Gender from PubMed Author Search

**`R/09f_enrich_gender_from_pubmed.R`**: first author gender, from full names in PubMed

- **Reads:** `data/processed/abstracts_cleaned.csv`
- **Writes:** `data/processed/gender_from_pubmed.csv` (with the recovered name in `pubmed_full_first`)
- **Needs:** network access to PubMed and genderize.io, and the gender package
- **Run:** `Rscript R/09f_enrich_gender_from_pubmed.R`

### Step 5h3: Gender from ORCID Person Records

**`R/09g_gender_from_orcid.R`**: first author gender, from names in ORCID

- **Reads:** `data/processed/orcid_enrichment.csv`, `data/cache/orcid/<iD>_person.rds`
- **Writes:** `data/processed/gender_from_orcid.csv`
- **Needs:** the cache that `09e_enrich_orcid.R` fills, network access to genderize.io, and the gender package
- **Run:** `Rscript R/09g_gender_from_orcid.R`

### Step 5h4: Gender from OB/GYN Publications

**`R/09h_gender_from_obgyn_pubs.R`**: first author gender, from any OB/GYN paper

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/processed/gender_from_obgyn_pubs.csv` (from an earlier run)
- **Writes:** `data/processed/gender_from_obgyn_pubs.csv`
- **Needs:** network access to PubMed and genderize.io, and the gender package
- **Run:** `Rscript R/09h_gender_from_obgyn_pubs.R`

### Step 5h5: Gender from OpenAlex Works Search

**`R/09i_gender_from_openalex.R`**: first author gender, from names in OpenAlex

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/processed/gender_from_openalex.csv` (from an earlier run)
- **Writes:** `data/processed/gender_from_openalex.csv`
- **Needs:** network access to OpenAlex and genderize.io, and the gender package
- **Run:** `Rscript R/09i_gender_from_openalex.R`

### Step 5h6: Gender from Open Payments

**`R/09j_gender_from_open_payments.R`**: first author gender, from CMS Open Payments

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/processed/gender_from_open_payments.csv` (from an earlier run), and the DuckDB copy of Open Payments
- **Writes:** `data/processed/gender_from_open_payments.csv`
- **Needs:** the Open Payments database, which is outside the repository (NPPES_DUCKDB_PATH), network access to genderize.io, and the gender package
- **Run:** `Rscript R/09j_gender_from_open_payments.R`

### Step 5h6b: Gender from NPPES

**`R/09k_gender_from_nppes.R`**: first author gender, from the NPPES registry

- **Reads:** `data/processed/npi_matches.csv`
- **Writes:** `data/processed/gender_from_nppes.csv`, `data/processed/gender_nppes_abog_conflicts.csv`
- **Needs:** network access to the NPPES registry, and the mysterycall package
- **Run:** `Rscript R/09k_gender_from_nppes.R`

### Step 5h8: Demographics Merge

**`R/10b_resolve_names_openalex.R`**: turn initials into full names, through OpenAlex

- **Reads:** `data/processed/abstracts_cleaned.csv`, `data/processed/npi_matches.csv`, `data/cache/openalex_names_checkpoint.rds`
- **Writes:** `data/processed/openalex_author_names.csv`, `data/cache/openalex_names_checkpoint.rds`
- **Needs:** network access to OpenAlex. PIPELINE_EMAIL is sent when it is set
- **Run:** `Rscript R/10b_resolve_names_openalex.R`

**`R/10d_orcid_demographics.R`**: country and institution of authors without an NPI, from ORCID

- **Reads:** `data/processed/npi_matches.csv`, `data/processed/openalex_author_names.csv`, `data/cache/orcid_demographics_checkpoint.rds`
- **Writes:** `data/processed/orcid_demographics.csv`, `data/cache/orcid_demographics_checkpoint.rds`
- **Needs:** network access to ORCID's public service. No key
- **Run:** `Rscript R/10d_orcid_demographics.R`

**`R/10f_senior_author_triangulation.R`**: full names through the last author

- **Reads:** `output/abstracts_with_matches.csv`, `data/processed/abstracts_cleaned.csv`, `data/validation/international_gender_lookup.csv`
- **Writes:** `data/processed/senior_triangulation.csv`
- **Needs:** network access to PubMed, and the gender package
- **Run:** `Rscript R/10f_senior_author_triangulation.R`

**`R/10g_second_author_triangulation.R`**: full names through the second author

- **Reads:** `output/abstracts_with_matches.csv`, `data/processed/abstracts_cleaned.csv`, `data/validation/international_gender_lookup.csv`
- **Writes:** `data/processed/second_author_triangulation.csv`
- **Needs:** network access to PubMed, and the gender package
- **Run:** `Rscript R/10g_second_author_triangulation.R`

**`R/10e_merge_demographics.R`**: join the author demographics onto the abstracts

- **Reads:** `output/abstracts_with_matches.csv`, `data/validation/international_gender_lookup.csv`, and in `data/processed/`: `author_characteristics.csv`, `openalex_author_names.csv`, `npi_matches.csv`, `orcid_demographics.csv`, `senior_triangulation.csv`, `second_author_triangulation.csv`, `gender_from_nppes.csv`, `gender_from_pubmed.csv`, `gender_from_orcid.csv`, `gender_from_obgyn_pubs.csv`, `gender_from_openalex.csv`, `gender_from_open_payments.csv`
- **Writes:** `output/abstracts_with_matches.csv`, `data/processed/gender_resolution_policy.csv`, `data/processed/gender_conflicts.csv`
- **Needs:** the gender package. The mysterycall package is optional
- **Run:** `Rscript R/10e_merge_demographics.R`

### Step 5i: Fidelity Checks

**`R/09e_fidelity_checks.R`**: compare each abstract with the paper it became

- **Reads:** `output/abstracts_with_matches.csv`, `data/processed/abstracts_cleaned.csv`, `data/processed/authors_pubmed.csv`
- **Writes:** `data/processed/fidelity_checks.csv`
- **Run:** `Rscript R/09e_fidelity_checks.R`

### Step 6: Analysis

**`R/06_analyze_results.R`**: decide what was published and run the analysis

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`, `data/processed/openalex_author_counts.csv`, `data/saved_inputs/linked_papers.csv`, `data/saved_inputs/pubmed_search_hits.csv`, `data/processed/pubmed_strategy_results.csv`, `data/processed/crossref_candidates.csv`, `data/processed/europmc_candidates.csv`, `data/processed/openalex_candidates.csv`, `data/processed/semantic_scholar_candidates.csv`
- **Writes:** `output/final_analytical_dataset.csv`, `output/shared_publication_matches.csv`, `output/model_variable_screen.csv`, `output/sensitivity_analyses.csv`; aim 1: `output/aim1_publication_rate.csv`, `output/aim1_by_congress_year.csv`, `output/aim1_by_pub_type.csv`, `output/aim1_by_practice_type.csv`, `output/aim1_by_subspecialty.csv`, `output/aim1_by_category.csv` (only with a category column); aim 2: `output/aim2_time_to_pub.csv`, `output/aim2b_cox_regression.csv`, `output/aim2b_cox_regression_stratified.csv`, `output/aim2b_cox_regression_timevarying.csv`, `output/cox_ph_terms.csv`, `output/cox_ph_assumption.csv`, `output/cox_ph_remediation.csv`, `output/cox_ph_model_comparison.csv`, `output/cox_time_varying_hr.csv`; aims 3 to 5: `output/aim3_logistic_regression.csv`, `output/aim4_strategy_performance.csv`, `output/aim5_publication_bias.csv`; models in `data/processed/`: `km_fit.rds`, `cox_model.rds`, `cox_model_stratified.rds`, `cox_model_production.rds`, `cox_model_timevarying.rds`, `logistic_model.rds`
- **Needs:** a row in `linked_papers.csv` for every paper counted as published. `scripts/update_saved_inputs.R` adds the missing ones. The mysterycall package is optional
- **Run:** `Rscript R/06_analyze_results.R`

### Step 6a2: Model Stability

**`R/06d_model_stability.R`**: how much do the models depend on this sample?

- **Reads:** `config.yml`, `output/final_analytical_dataset.csv`, `output/model_variable_screen.csv`
- **Writes:** `output/model_predictor_stability.csv`, `output/model_leave_one_congress_out.csv`
- **Needs:** the mysterycall package. Without it the script does nothing and says so
- **Run:** `Rscript R/06d_model_stability.R`

### Step 6a3: Chances, Congress Year and Team Size

**`R/06e_publication_models.R`**: chances, the congress year and a curve for team size

- **Reads:** `output/final_analytical_dataset.csv`, `output/model_variable_screen.csv`
- **Writes:** `output/publication_chances.csv`, `output/congress_year_model.csv`, `output/author_count_curve.csv`, `output/results_sentences.csv`, `output/figures/chances_by_group.{png,pdf,tiff}`, `output/figures/chances_by_team_size.{png,pdf,tiff}`
- **Needs:** the packages marginaleffects, lme4 and rms. Stops without them
- **Run:** `Rscript R/06e_publication_models.R`

### Step 6a4: Where the Papers Were Found

**`R/06f_publication_sources.R`**: where the published papers were found

- **Reads:** `output/final_analytical_dataset.csv`, `data/saved_inputs/linked_papers.csv`, `data/saved_inputs/pubmed_search_hits.csv`, `data/processed/europmc_candidates.csv`, `data/processed/semantic_scholar_candidates.csv`, `data/processed/openalex_candidates.csv`, `data/processed/crossref_candidates.csv`, `data/processed/match_scores_detailed.rds`
- **Writes:** `output/publication_sources.csv`, `output/publication_source_combinations.csv`, `output/figures/publication_sources.{png,pdf,tiff}`
- **Needs:** a row in `pubmed_search_hits.csv` for every paper counted as published. `scripts/update_saved_inputs.R` adds the missing ones
- **Run:** `Rscript R/06f_publication_sources.R`

### Step 6a5: The Senior Author's Experience

**`R/06g_senior_author.R`**: publication by the senior author's experience

- **Reads:** `output/final_analytical_dataset.csv`, `output/model_variable_screen.csv`, `data/saved_inputs/senior_author_papers.csv`
- **Writes:** `output/senior_author_chances.csv`, `output/senior_author_checks.csv`, `output/senior_author_model.csv`, `output/figures/senior_author_experience.{png,pdf,tiff}`
- **Needs:** the packages marginaleffects and lme4. Stops without them
- **Run:** `Rscript R/06g_senior_author.R`

### Step 6b0: Missing-Data Analysis

**`R/06b_missingness.R`**: report missing data, and test the assumption behind the rate

- **Reads:** `output/final_analytical_dataset.csv`
- **Writes:** `output/missingness_by_variable.csv`, `output/missingness_mcar.csv`, `output/missingness_interpretation.txt`, `output/unresolved_vs_evaluated.csv`
- **Needs:** the mysterycall package for the test of randomness
- **Run:** `Rscript R/06b_missingness.R`

### Step 6b: Gold Standard Validation

**`R/validation_gold_standard.R`**: compare the matching with a second search

- **Reads:** `config.yml`, `data/validation/gold_standard.csv`, `data/processed/match_scores.csv`, `data/processed/abstracts_cleaned.csv`
- **Writes:** `output/validation_metrics.csv`, `data/validation/gold_standard_results.csv`, `output/validation_threshold_tuning.csv` (only below the target)
- **Run:** `Rscript R/validation_gold_standard.R`

### Step 6c: Interrater Agreement

**`R/10_interrater.R`**: measure how often two reviewers agree

- **Reads:** `output/manual_review_decisions.csv`, `data/processed/abstracts_cleaned.csv`
- **Writes:** `output/interrater_agreement.csv`
- **Needs:** the irr package for kappa. Without it kappa is NA
- **Run:** `Rscript R/10_interrater.R`

### Step 7: Tables

**`R/07_make_tables.R`**: make the manuscript's tables

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`, `output/aim3_logistic_regression.csv`, `output/aim4_strategy_performance.csv`, `data/processed/openalex_author_counts.csv`
- **Writes:** in `output/tables/`: `table1_characteristics.csv`, `table1_column_ns.csv`, `table2_pub_rate_subgroups.csv`, `table3_logistic_regression.csv`, `table4_search_strategies.csv`
- **Needs:** the mysterycall package for the full Table 1. Without it the table is shorter and has no p values
- **Run:** `Rscript R/07_make_tables.R`

### Step 8: Figures

**`R/08_make_figures.R`**: draw the manuscript's figures, except the flow chart

- **Reads:** `config.yml`, `data/processed/abstracts_parsed.csv`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`, `output/aim2b_cox_regression.csv`, `output/aim4_strategy_performance.csv`, `output/model_predictor_stability.csv`, `output/cox_time_varying_hr.csv`, `output/cox_ph_terms.csv`
- **Writes:** in `output/figures/`: `classification_tiers.{csv,png}`, `figure2_km_curve.{png,pdf}`, `figure3_km_by_year.{png,pdf}`, `figure4_subgroup_rates.{png,pdf}`, `figure5_cox_forest.{png,pdf}`, `figure6_time_to_pub.{png,pdf}`, `figure7_predictor_stability.{png,pdf}`, `figure8_timevarying_*.{png,pdf}`, `figureS1_pub_rate_by_year.{png,pdf}`, `figureS2_strategy_perf.{png,pdf}`, `figureS3_score_dist.{png,pdf}`, `figureS4_class_by_year.{png,pdf}`
- **Run:** `Rscript R/08_make_figures.R`

### Step 8b: STROBE Flow Chart

**`R/strobe_flowchart.R`**: draw Figure 1, the flow of abstracts through the study

- **Reads:** `data/processed/abstracts_parsed.csv`, `data/processed/abstracts_cleaned.csv`, `data/saved_inputs/video_presentations.csv`, `output/final_analytical_dataset.csv`
- **Writes:** `output/flow_counts.csv`, `output/figures/figure1_strobe_flowchart.{png,pdf}`
- **Run:** `Rscript R/strobe_flowchart.R`

### Step 9: Deploy Shiny App

**`shiny/adjudication_app/deploy.R`**: build the review app's data bundle, check it, and deploy it

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`, `output/manual_review_queue.csv`, `data/processed/abstracts_cleaned.csv`, `data/processed/match_scores.csv`, `data/processed/match_scores_detailed.rds`, `data/processed/pubmed_candidates.csv`
- **Writes:** `shiny/adjudication_app/bundle/`, `shiny/adjudication_app/bundle_manifest.csv`, and the app on shinyapps.io
- **Needs:** `pubmed_candidates.csv`, and a shinyapps.io account to deploy
- **Run:** `SHINY_DEPLOY=true Rscript shiny/adjudication_app/deploy.R`

### Step 10: Session Snapshot

**`R/06c_session_snapshot.R`**: record the R version and packages of a run

- **Reads:** `config.yml`
- **Writes:** `output/session_snapshot.txt`
- **Needs:** the mysterycall package
- **Run:** `Rscript R/06c_session_snapshot.R`

## The review app and its Google Sheet

Some of these change the sheet in which reviewers record their decisions.

**`scripts/backfill_congress_year.R`**: fill the congress year in the review sheet

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `shiny/adjudication_app/google_credentials.json`, the Google Sheet
- **Writes:** the Google Sheet, which reviewers use. It is rewritten in place
- **Needs:** network access to Google Sheets and the key file
- **Run:** `Rscript scripts/backfill_congress_year.R`

**`scripts/backfill_pub_type_and_authors.R`**: refresh the review sheet

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `shiny/adjudication_app/google_credentials.json`, the Google Sheet
- **Writes:** the Google Sheet, which reviewers use. It is rewritten in place
- **Needs:** network access to Google Sheets and the key file
- **Run:** `Rscript scripts/backfill_pub_type_and_authors.R`

**`scripts/backfill_sciencedirect_url.R`**: fill the article link in the sheet

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `shiny/adjudication_app/google_credentials.json`, the Google Sheet
- **Writes:** the Google Sheet, which reviewers use. It is rewritten in place
- **Needs:** network access to Google Sheets and the key file
- **Run:** `Rscript scripts/backfill_sciencedirect_url.R`

**`scripts/backfill_session_type.R`**: fill the session type in the review sheet

- **Reads:** `config.yml`, `data/processed/abstracts_cleaned.csv`, `shiny/adjudication_app/google_credentials.json`, the Google Sheet
- **Writes:** the Google Sheet, which reviewers use. It is rewritten in place
- **Needs:** network access to Google Sheets and the key file
- **Run:** `Rscript scripts/backfill_session_type.R`

**`scripts/cleanup_no_match_rows.R`**: clear the paper columns on "no match" rows

- **Reads:** `config.yml`, `shiny/adjudication_app/google_credentials.json`, the Google Sheet
- **Writes:** the Google Sheet, which reviewers use. It is rewritten in place
- **Needs:** network access to Google Sheets and the key file
- **Run:** `Rscript scripts/cleanup_no_match_rows.R`

**`scripts/prefill_algorithm_decisions.R`**: add the algorithm's decisions to the sheet

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `data/processed/abstracts_cleaned.csv`, `data/processed/pubmed_candidates.csv`, `shiny/adjudication_app/google_credentials.json`, the Google Sheet
- **Writes:** new rows in the Google Sheet, which reviewers use
- **Needs:** network access to Google Sheets and the key file
- **Run:** `Rscript scripts/prefill_algorithm_decisions.R`

**`deploy_shiny.R`**: build and deploy the review app, the older way

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_queue.csv`, `output/manual_review_decisions.csv`, `data/processed/pubmed_candidates.csv`, `data/processed/match_scores_detailed.rds`, `data/processed/abstracts_cleaned.csv`, `shiny/adjudication_app/google_credentials.json`
- **Writes:** `shiny/adjudication_app/bundle/`, and the app on shinyapps.io
- **Needs:** a shinyapps.io account set up with rsconnect::setAccountInfo(), and the key file
- **Run:** `Rscript deploy_shiny.R [app-name]`

**`shiny/adjudication_app/app.R`**: the app in which reviewers decide whether a paper is the abstract's

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`, `output/manual_review_decisions.csv`, `data/processed/abstracts_cleaned.csv`, `data/processed/pubmed_candidates.csv`, `data/processed/match_scores_detailed.rds`, each from bundle/ first; `google_credentials.json`; the Google Sheet
- **Writes:** the Google Sheet when it can be reached, and always `output/manual_review_decisions.csv`
- **Needs:** `google_credentials.json` (not in git) to reach the sheet. GOOGLE_SHEETS_ID replaces the sheet named in `config.yml`
- **Run:** `Rscript -e 'shiny::runApp("shiny/adjudication_app")', not shiny/adjudication_app/app.R alone`

## Checks, reports and repairs

**`reproduce.R`**: rebuild every result and compare it with the saved one

- **Reads:** `docs/pipeline_manifest.yml` for the list of results, and a copy of the whole project, from which the steps read. Two tables are rebuilt from an earlier version of themselves: `data/processed/abstracts_cleaned.csv` and `output/abstracts_with_matches.csv`. One is compared less strictly: `output/congress_year_model.csv`
- **Writes:** reproduction/ (not in git) and, with --accept, `data/processed/`, `data/validation/` and output/
- **Needs:** the packages in `renv.lock`. No network access
- **Run:** `Rscript reproduce.R`

**`R/10c_coauthor_triangulation.R`**: settle unclear NPI matches through coauthors

- **Reads:** `data/processed/npi_matches.csv`, `data/processed/abstracts_cleaned.csv`
- **Writes:** `data/processed/npi_matches.csv`, `data/processed/coauthor_triangulation.csv`
- **Needs:** network access to PubMed, and the ABOG-NPI list outside the repository (ABOG_NPI_PATH)
- **Run:** `Rscript R/10c_coauthor_triangulation.R`

**`R/generate_decisions_pending.R`**: write the list of open decisions

- **Reads:** `tests/expected_failures.yaml`
- **Writes:** `docs/DECISIONS_PENDING.md`
- **Run:** `Rscript R/generate_decisions_pending.R`

**`R/run_demographics.R`**: run every author-demographics step, then merge them

- **Reads:** what the steps below read
- **Writes:** what the steps below write
- **Needs:** what the steps below need. A step that fails is reported and skipped, so read the log before relying on the result
- **Run:** `Rscript R/run_demographics.R`

**`scripts/acquire_supplements.R`**: check and list the supplement PDFs saved by hand

- **Reads:** `data/raw/` (one PDF per congress), `data/raw/acquisition_manifest.csv`
- **Writes:** `data/raw/acquisition_manifest.csv`
- **Needs:** the supplement PDFs, which are not in the repository
- **Run:** `Rscript scripts/acquire_supplements.R`

**`scripts/audit_cohort_completeness.R`**: count how much of each supplement was read

- **Reads:** `data/processed/abstracts_parsed_web.csv`
- **Writes:** `output/cohort_completeness_audit.csv`
- **Needs:** network access to CrossRef. PIPELINE_EMAIL is sent when it is set
- **Run:** `Rscript scripts/audit_cohort_completeness.R`

**`scripts/build_candidate_index.R`**: the part of the candidate pool that fits in git

- **Reads:** `data/processed/pubmed_candidates.csv`
- **Writes:** `output/candidate_pool_index.csv`
- **Needs:** `pubmed_candidates.csv`, which is too large for git
- **Run:** `Rscript scripts/build_candidate_index.R`

**`scripts/build_docs_metadata.R`**: write the data inventory and the data dictionary

- **Reads:** `output/final_analytical_dataset.csv`, `docs/_meta/data_inventory_meta.csv`, `docs/_meta/data_dictionary_meta.csv`, `docs/_meta/data_dictionary_warnings.md`, and every file it measures, among them `data/Published_only.rds`, `data/cache/jmig_2017_abstracts.json` and `shiny/adjudication_app/bundle_manifest.csv`
- **Writes:** `docs/data_inventory.csv`, `docs/data_dictionary.csv`, `docs/DATA_DICTIONARY.md`
- **Needs:** git, and a checkout that holds the files left out of git. Elsewhere the inventory loses their sizes
- **Run:** `Rscript scripts/build_docs_metadata.R`

**`scripts/build_function_reference.R`**: write docs/FUNCTION_REFERENCE.md from the code

- **Reads:** the roxygen comments in R/, scripts/ and shiny/
- **Writes:** `docs/FUNCTION_REFERENCE.md`
- **Run:** `Rscript scripts/build_function_reference.R`

**`scripts/build_gold_standard.R`**: look up the papers of sampled abstracts

- **Reads:** `config.yml`, `output/abstracts_with_matches.csv`
- **Writes:** `data/validation/gold_standard.csv`. This replaces the list that the measures of the matching rest on
- **Needs:** network access to PubMed. ENTREZ_KEY makes it faster
- **Run:** `Rscript scripts/build_gold_standard.R`

**`scripts/build_lockfile.R`**: record the package versions in renv.lock

- **Reads:** the packages installed on this machine, and the code that uses them
- **Writes:** `renv.lock`
- **Needs:** every package the project uses, installed
- **Run:** `Rscript scripts/build_lockfile.R`

**`scripts/build_script_reference.R`**: write docs/SCRIPT_REFERENCE.md from the code

- **Reads:** the header of every script
- **Writes:** `docs/SCRIPT_REFERENCE.md`
- **Run:** `Rscript scripts/build_script_reference.R`

**`scripts/check_data_contract.R`**: check the tables against the data contract

- **Reads:** `config/data_contract.yml`, and the tables it names
- **Writes:** `output/data_contract_violations.csv`, `output/data_contract_reports/`
- **Needs:** the pointblank package
- **Run:** `Rscript scripts/check_data_contract.R`

**`scripts/cohort_coverage_by_year.R`**: how much of each congress programme we hold

- **Reads:** `data/processed/abstracts_parsed.csv`, `data/processed/abstracts_cleaned.csv`, `data/cache/crossref_supplements/`
- **Writes:** `output/cohort_coverage_by_year.csv`
- **Needs:** the cache that `scripts/audit_cohort_completeness.R` fills
- **Run:** `Rscript scripts/cohort_coverage_by_year.R`

**`scripts/cohort_frame_composition.R`**: compare the complete congresses with the cut-off ones

- **Reads:** `data/processed/abstracts_parsed.csv`, `output/final_analytical_dataset.csv`, `output/cohort_coverage_by_year.csv`
- **Writes:** `output/cohort_frame_composition.csv`, `output/figures/cohort_frame_composition.png`
- **Run:** `Rscript scripts/cohort_frame_composition.R`

**`scripts/cohort_truncation_bias.R`**: does the rate change with position in the supplement?

- **Reads:** `output/final_analytical_dataset.csv`, `data/processed/abstracts_parsed.csv`
- **Writes:** `output/cohort_truncation_bias.csv`
- **Run:** `Rscript scripts/cohort_truncation_bias.R`

**`scripts/compare_with_videos.R`**: what did leaving out the 149 videos change?

- **Reads:** `docs/results_with_videos/aim1_publication_rate.csv`, `docs/results_with_videos/aim2_time_to_pub.csv`, `docs/results_with_videos/publication_chances.csv`, `docs/results_before_rulings/aim1_publication_rate.csv`, `docs/results_before_rulings/aim2_time_to_pub.csv`, `docs/results_before_rulings/publication_chances.csv`
- **Writes:** `docs/results_with_videos/comparison.csv`
- **Run:** `Rscript scripts/compare_with_videos.R`

**`scripts/completion_report.R`**: print the state of the repository, from its files

- **Reads:** `README.md`, `output/final_analytical_dataset.csv`, `output/cox_ph_assumption.csv`, `output/cox_ph_remediation.csv`, `output/cox_ph_model_comparison.csv`, `output/supplement_session_boundaries.csv`, `data/raw/acquisition_manifest.csv`. Missing files are reported
- **Writes:** nothing. It prints
- **Needs:** git
- **Run:** `Rscript scripts/completion_report.R`

**`scripts/elsevier_api_probe.R`**: what can this Elsevier API key reach?

- **Reads:** nothing
- **Writes:** nothing. It prints
- **Needs:** network access to api.elsevier.com and ELSEVIER_API_KEY. ELSEVIER_INSTTOKEN is optional
- **Run:** `Rscript scripts/elsevier_api_probe.R`

**`scripts/estimand_drift_report.R`**: has the question being answered changed?

- **Reads:** `config.yml`, `output/final_analytical_dataset.csv`, `docs/estimand_baseline.yml`
- **Writes:** `output/estimand_current.yml`, `output/estimand_drift.csv`, and `docs/estimand_baseline.yml` with --update-baseline
- **Run:** `Rscript scripts/estimand_drift_report.R [--update-baseline]`

**`scripts/extract_session_boundaries.R`**: find the page where the oral abstracts end

- **Reads:** `data/raw/` (one PDF per congress)
- **Writes:** `output/supplement_session_boundaries.csv`
- **Needs:** the supplement PDFs, which are not in the repository
- **Run:** `Rscript scripts/extract_session_boundaries.R`

**`scripts/ingest_jmig_2017_json.R`**: add the abstract text recovered for 2017

- **Reads:** `data/cache/jmig_2017_abstracts.json`, `data/processed/abstracts_cleaned.csv`
- **Writes:** `data/processed/abstracts_cleaned.csv` (`abstract_text` only)
- **Needs:** the JSON file, which is not in git
- **Run:** `Rscript scripts/ingest_jmig_2017_json.R`

**`scripts/ph_diagnostics_figure.R`**: draw what repairing the Cox model did

- **Reads:** `output/cox_ph_model_comparison.csv`, `output/cox_ph_assumption.csv`
- **Writes:** `output/figures/ph_remediation.png`
- **Run:** `Rscript scripts/ph_diagnostics_figure.R`

**`scripts/ph_diagnostics_report.R`**: the numbers that justify the Cox model repair

- **Reads:** `config.yml`, `output/final_analytical_dataset.csv`, `output/model_variable_screen.csv`
- **Writes:** `output/cox_ph_support.csv`
- **Run:** `Rscript scripts/ph_diagnostics_report.R`

**`scripts/pre_congress_exclusions.R`**: list papers that appeared before their congress

- **Reads:** `output/final_analytical_dataset.csv`
- **Writes:** `output/excluded_pre_congress_publications.csv`
- **Run:** `Rscript scripts/pre_congress_exclusions.R`

**`scripts/rebuild_candidate_pool.R`**: restore the candidate pool that was scored

- **Reads:** `config.yml`, `data/processed/match_scores_detailed.rds`, `data/processed/match_scores.csv`, `data/processed/abstracts_parsed_web.csv`, `output/manual_review_decisions.csv`, `output/candidate_pool_index.csv`, `data/processed/pubmed_candidates.csv` (when there is one), `data/cache/checkpoints/candidate_pool_rebuild.rds`
- **Writes:** `data/processed/pubmed_candidates.csv`, `data/cache/checkpoints/candidate_pool_rebuild.rds`
- **Needs:** network access to PubMed. ENTREZ_KEY makes it faster
- **Run:** `Rscript scripts/rebuild_candidate_pool.R`

**`scripts/regen_ph_diagnostics.R`**: rebuild the Cox model checks without running step 6

- **Reads:** `config.yml`, `output/final_analytical_dataset.csv`, `output/cox_ph_terms.csv`
- **Writes:** `output/cox_ph_remediation.csv`, `output/cox_ph_model_comparison.csv`, `output/cox_ph_assumption.csv`, `data/processed/cox_model_production.rds`
- **Run:** `Rscript scripts/regen_ph_diagnostics.R`

**`scripts/rescue_2016.R`**: read the 2016 supplement, which the first run was refused

- **Reads:** `data/processed/abstracts_parsed_web.csv`
- **Writes:** `data/processed/abstracts_parsed_web.csv`, `data/processed/abstracts_parsed.csv`
- **Needs:** network access to sciencedirect.com, which now refuses it (HTTP 403)
- **Run:** `Rscript scripts/rescue_2016.R`

**`scripts/warm_sd_cache.R`**: download the article pages into the cache

- **Reads:** `data/processed/abstracts_parsed_web.csv`
- **Writes:** `data/cache/sd_html/<PII>.html`
- **Needs:** network access to sciencedirect.com, which now refuses it (HTTP 403)
- **Run:** `Rscript scripts/warm_sd_cache.R [--sleep 4] [--retries 5]`

## Files that only define functions

| File | What is in it |
|---|---|
| `R/utils_acog.R` | the ACOG district of a state or province |
| `R/utils_acquisition.R` | is this file actually the supplement it claims to be? |
| `R/utils_affiliation.R` | practice type, subspecialty and career stage |
| `R/utils_author_counts.R` | count all authors of an abstract, not the first five |
| `R/utils_candidate_merge.R` | add supplementary search hits to the candidate pool |
| `R/utils_chance_labels.R` | the words for each group in sentences and figures |
| `R/utils_chance_report.R` | sentences and figures for the Results section |
| `R/utils_classify.R` | study design, topic and procedure from the text |
| `R/utils_congresses.R` | the date of each congress |
| `R/utils_crossref.R` | search CrossRef, Europe PMC, OpenAlex and Semantic Scholar |
| `R/utils_data_contract.R` | check tables against the rules in the data contract |
| `R/utils_decisions.R` | decide whether an abstract was published |
| `R/utils_external_paths.R` | find data that is kept outside the repository |
| `R/utils_flow_chart.R` | draw the inclusion and exclusion flow chart |
| `R/utils_flow_counts.R` | the numbers in Figure 1, derived once |
| `R/utils_openalex_author.R` | search OpenAlex by author name |
| `R/utils_pdf.R` | read abstracts from a supplement PDF |
| `R/utils_pending_adjudications.R` | rulings the decision log does not hold yet |
| `R/utils_ph.R` | check and repair the proportional hazards assumption |
| `R/utils_positivity.R` | the direction of an abstract's result |
| `R/utils_pub_types.R` | one label for PubMed's publication types |
| `R/utils_publication_models.R` | three more views of the logistic model |
| `R/utils_pubmed.R` | build and run the PubMed searches |
| `R/utils_reproduction.R` | does a rerun give the saved results? |
| `R/utils_reviewer_ids.R` | pseudonyms for the reviewers |
| `R/utils_saved_inputs.R` | what came from outside, saved so that a rerun agrees |
| `R/utils_scoring.R` | score a candidate paper against an abstract |
| `R/utils_senior_author.R` | does the senior author's experience matter? |
| `R/utils_source_chart.R` | an UpSet chart of the searches that found the papers |
| `R/utils_states.R` | state and country from an affiliation |
| `R/utils_text.R` | clean titles and author names, and compare them |
| `R/utils_toc.R` | find where the oral block ends in a congress supplement |
| `R/utils_videos.R` | take videos out of the cohort |
| `scripts/function_docs_tools.R` | read, check and run the function documentation |
| `scripts/script_docs_tools.R` | read and check the header comment of every script |
