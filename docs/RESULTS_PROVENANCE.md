# Results Provenance

Where each number comes from: the file that holds it and the code that made it.

Two checks run on every change. `reproduce.R` rebuilds every table and compares it with
the one in git, and `tests/testthat/test-manuscript_claims.R` works out the numbers that
the documents quote. So this page does not have to say whether a number is current. It
says what to watch out for: ✅ use as it stands · ⚠️ correct, but easy to misread.

---

## 1. Headline results

| Claim | Current value | Source dataset | Code | Verification |
|---|---:|---|---|---|
| Total presentations parsed | 1,154 | `data/processed/abstracts_parsed_web.csv` | `R/01b_parse_web.R` | ✅ `nrow()` |
| Video presentations excluded | 48 | same | `R/02_clean_abstracts.R` | ✅ |
| **Analytical cohort** | **1,106** | `output/final_analytical_dataset.csv` | `R/02_clean_abstracts.R` | ✅ `nrow()` |
| Unresolved adjudication | 55 | same | `R/utils_decisions.R` | ✅ `sum(is.na(final_published))` |
| **Publication-rate denominator** | **1,051** | same | `R/06_analyze_results.R` | ✅ 1,106 − 55 |
| **Publications** | **170** | same | `R/utils_decisions.R` | ✅ `sum(final_published, na.rm=TRUE)`. 17 further matches await entry, appendix A27 |
| Not published | 881 | same | | ✅ 1,051 − 170 |
| **Publication rate** | **16.2%** (16.18%) | `output/aim1_publication_rate.csv` | `R/06_analyze_results.R` | ✅ 170/1,051; 17.8% once the pending matches are entered |
| 95% CI | 14.1% – 18.5% | same | `prop.test(170, 1051, correct = FALSE)` | ✅ reproduced |
| Median months to publication | **13.6** | `output/aim2_time_to_pub.csv` | `R/06_analyze_results.R` | ✅ on all 170; the 2022 congress date is 25 days early, appendix A28 |
| p25 | **5.7** | same | | ⚠️ would be 5.0 with the 2022 date corrected |
| p75 | **22.4** | same | | ✅ |
| RCT → time to publication | HR **2.090** (1.388–3.149), p < 0.001 | `output/aim2b_cox_regression_stratified.csv` | `coxph`, production model | ✅ 170 events |
| Academic → time to publication | HR **1.102** (0.787–1.544), p = 0.571 | same | | ✅ not significant; the earlier 0.621 was an artefact, appendix A21 |
| Male first author → time to publication | HR **0.729** (0.529–1.004), p = 0.053 | same | | ✅ not significant |
| Multicenter → time to publication | HR **1.222** (0.680–2.197), p = 0.502 | same | | ✅ not significant |
| US-based → time to publication | none | same | | ✅ stratified, so no hazard ratio. Original fit: 0.753 (0.549–1.033) |
| Author count → time to publication | HR **1.044** (0.984–1.108), p = 0.155 | `output/aim2b_cox_regression.csv` | original fit | ⚠️ **an average over follow-up, not a constant.** Violates proportional hazards (p = 0.016); do not quote it alone. Full counts since January 2027, appendix A30 |
| Author count, 3 months | HR **0.944** (0.851–1.047) | `output/cox_time_varying_hr.csv` | `coxph(+ tt())` | ✅ no detectable early effect |
| Author count, 12 months | HR **1.043** (0.984–1.105) | same | | ✅ |
| Author count, 24 months | HR **1.096** (1.027–1.168) | same | | ✅ |
| Cox PH global test | p = **0.025**, violated; **0.451** in the production model | `output/cox_ph_assumption.csv`, `output/cox_ph_terms.csv` | `cox.zph` | ✅ two violators, both remediated |
| RCT → publication | OR **2.532** (1.551–4.069), p < 0.001 | `output/aim3_logistic_regression.csv` | `glm` | ✅ n = 1,018 |
| Author count → publication | OR **1.056** (0.985–1.131), p = 0.121 | same | | ✅ not significant; the earlier 1.262 came from cut lists, appendix A30 |
| Multicenter → publication | OR **1.516** (0.779–2.806), p = 0.200 | same | | ✅ not significant |
| Chance of a paper, trials against other designs | 30.8% against 15.2% (difference 15.6 points, 6.1–25.2) | `output/publication_chances.csv` | `R/06e_publication_models.R` | ✅ the other predictors held equal |
| Trials, allowing for the congress year | OR **2.77** (1.68–4.57) | `output/congress_year_model.csv` | same | ✅ |
| Papers that PubMed found | 129 of 170 | `output/publication_sources.csv` | `R/06f_publication_sources.R` | ⚠️ the sources were not asked about the same abstracts |
| Gold-standard sensitivity, predictive value | 1.00, 0.50 | `output/validation_metrics.csv` | `R/validation_gold_standard.R` | ⚠️ **do not quote.** The list of 50 misses papers ([F26](FAILURE_MODES.md)) |
| Interrater agreement | 98.1% raw, κ = 0.994, over 519 abstracts | `output/interrater_agreement.csv` | `R/10_interrater.R` | ⚠️ reviewers saw the algorithm's answer, and κ rests almost only on R01 and R02 |
| Logistic-model N | 1,018 | `output/aim3_logistic_regression.csv` (`n_obs`) | `R/06_analyze_results.R` | ✅ 33 abstracts leave the model through complete-case deletion |
| Cox-model N / events | 1,018 / 170 | `output/cox_ph_support.csv` | `R/06_analyze_results.R` | ✅ |

---

## 2. Numbers in the README, RESULTS and LIMITATIONS

[`manuscript_claims.csv`](manuscript_claims.csv) lists each number that matters,
with its value, the file it comes from, the expression that computes it, and the
documents that quote it (column `appears_in`).
`tests/testthat/test-manuscript_claims.R` computes every one again on each push and
fails when a value has moved. `test-docs_drift.R` and `test-figure1_flow_contract.R`
check the headline and Figure 1 in the README itself.

One description is looser than the code: the score is said to have ten components,
and the one for keywords is 0 for every abstract. Repairing it would change every
score and with it the basis of the human review.

---

## 3. Numbers in the manuscript

`docs/abstract_results_section.Rmd` and `docs/aagl_abstract_programmatic.Rmd` contain no
typed results. Each figure is read from the result files when the document is rendered,
and the sentences on chances come whole from `output/results_sentences.csv`. What can
still go wrong is the wording around a number.
`tests/testthat/test-cycle07_manuscript_consistency.R` checks the sentences that were
once wrong.

`CHANGELOG.md` and `NEWS.md` quote the numbers of their day. For the ones that should no
longer be used, see
[METHODOLOGICAL_HISTORY.md](METHODOLOGICAL_HISTORY.md#5-numbers-that-should-no-longer-be-quoted).

---

## 4. Tables and figures

| Result | Made by | Note |
|---|---|---|
| `output/tables/table1`–`table4` | `R/07_make_tables.R` | ✅ |
| `figure1_strobe_flowchart` | `R/strobe_flowchart.R` | ✅ stops when its boxes do not add up |
| `figure2`–`figure8`, `figureS1`–`figureS4`, `classification_tiers` | `R/08_make_figures.R` | `figure4` mixes in the two tables of section 5 |
| `chances_by_group`, `chances_by_team_size` | `R/06e_publication_models.R` | ✅ |
| `publication_sources` | `R/06f_publication_sources.R` | ✅ |
| `cohort_frame_composition` | `scripts/cohort_frame_composition.R` | run by hand |
| `ph_remediation` | `scripts/ph_diagnostics_figure.R` | run by hand |
| `output/aim4_strategy_performance.csv`, `table4` | `R/06_analyze_results.R` | ⚠️ which search found which paper comes from searches repeated on 2027-01-01 |
| `output/search_strategy_efficacy.csv` | `R/03_search_pubmed.R` | ⚠️ measured before the title search was repaired. Do not quote |

The figures are drawn again by `reproduce.R` but not compared, because fonts differ
between computers.

---

## 5. Two subgroup tables that must not be read as publication rates

`output/aim1_by_practice_type.csv` reports 86.5% for academic centers, and
`output/aim1_by_subspecialty.csv` 88.5% for general OB/GYN and 100% for FPMRS. These are
**not** publication rates.

`practice_type` and `subspecialty` are read from the **matched paper's** affiliation in
PubMed, so they hardly exist for an abstract without one:

| | published | not published |
|---|---:|---:|
| `practice_type` known | 143 | 23 |
| `practice_type` not known | 27 | 858 |
| `subspecialty` known | 136 | 19 |
| `subspecialty` not known | 34 | 862 |

Conditioning the rate on a variable that is itself a near-deterministic function
of the outcome gives about 90% in every large group, whatever the truth is.

`figure4_subgroup_rates.png` plots these panels alongside genuinely
outcome-independent strata (study design, gender), which invites the reader to
compare them.

`subspecialty_unified` and `state_unified` also draw on the NPI, which does not need a
paper. They are better, and still known more often for published abstracts.

**The tables say so themselves.** `subgroup_rate()` in
`R/06_analyze_results.R` attaches the availability split and an
`outcome_conditional_stratifier` column to every row, and warns at run time. The
rate is still emitted because it is the correct conditional quantity and the
manuscript reads these files. `figure4_subgroup_rates.png` still plots these
panels beside outcome-independent strata; whether to drop them is a
presentation decision.

---

## 6. Which conflicting file wins

[SOURCE_OF_TRUTH.md](SOURCE_OF_TRUTH.md) names the file that wins. Between a result file
and a sentence in a document, the result file wins. The exceptions are the two tables in
section 5 and `search_strategy_efficacy.csv`, marked above.
