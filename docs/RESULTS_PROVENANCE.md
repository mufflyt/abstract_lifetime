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
| Videos left out | 197 | same, and `data/saved_inputs/video_presentations.csv` | `R/02_clean_abstracts.R` | ✅ 48 by the journal's heading, 149 by two reviewers |
| Every box of Figure 1 | see the chart | `output/flow_counts.csv` | `R/strobe_flowchart.R` | ✅ stops when the boxes do not add up |
| **Analytical cohort** | **957** | `output/final_analytical_dataset.csv` | `R/02_clean_abstracts.R` | ✅ `nrow()` |
| Unresolved adjudication | 24 | same | `R/utils_decisions.R` | ✅ `sum(is.na(final_published))` |
| **Publication-rate denominator** | **933** | same | `R/06_analyze_results.R` | ✅ 957 − 24 |
| **Publications** | **162** | same | `R/utils_decisions.R` | ✅ `sum(final_published, na.rm=TRUE)`. 17 further matches await entry, appendix A27 |
| Not published | 771 | same | | ✅ 933 − 162 |
| **Publication rate** | **17.4%** (17.36%) | `output/aim1_publication_rate.csv` | `R/06_analyze_results.R` | ✅ 162/933; 19.2% once the pending matches are entered |
| 95% CI | 15.1% – 19.9% | same | `prop.test(162, 933, correct = FALSE)` | ✅ reproduced |
| Median months to publication | **13.7** | `output/aim2_time_to_pub.csv` | `R/06_analyze_results.R` | ✅ on all 162; the 2022 congress date is 25 days early, appendix A28 |
| p25 | **5.0** | same | | ⚠️ would be 4.8 with the 2022 date corrected |
| p75 | **22.6** | same | | ✅ |
| RCT → time to publication | HR **1.934** (1.282–2.918), p = 0.002 | `output/aim2b_cox_regression_stratified.csv` | `coxph`, production model | ✅ 162 events |
| Academic → time to publication | HR **1.191** (0.838–1.694), p = 0.330 | same | | ✅ not significant; the earlier 0.621 was an artefact, appendix A21 |
| Male first author → time to publication | HR **0.686** (0.493–0.953), p = 0.025 | same | | ⚠️ 0.729, p = 0.053, while the videos were counted; gender is mostly guessed from a name |
| Multicenter → time to publication | HR **1.143** (0.636–2.054), p = 0.655 | same | | ✅ not significant |
| US-based → time to publication | none | same | | ✅ stratified, so no hazard ratio. Original fit: 0.702 (0.509–0.969) |
| Author count → time to publication | HR **1.035** (0.975–1.099), p = 0.256 | `output/aim2b_cox_regression.csv` | original fit | ⚠️ **an average over follow-up, not a constant.** Violates proportional hazards (p = 0.018); do not quote it alone. Full counts since January 2027, appendix A30 |
| Author count, 3 months | HR **0.932** (0.839–1.036) | `output/cox_time_varying_hr.csv` | `coxph(+ tt())` | ✅ no detectable early effect |
| Author count, 12 months | HR **1.033** (0.974–1.095) | same | | ✅ |
| Author count, 24 months | HR **1.087** (1.019–1.159) | same | | ✅ |
| Cox PH global test | p = **0.042**, violated; **0.602** in the production model | `output/cox_ph_assumption.csv`, `output/cox_ph_terms.csv` | `cox.zph` | ✅ two violators, both remediated |
| RCT → publication | OR **2.320** (1.418–3.736), p = 0.001 | `output/aim3_logistic_regression.csv` | `glm` | ✅ n = 901 |
| Author count → publication | OR **1.046** (0.974–1.121), p = 0.212 | same | | ✅ not significant; the earlier 1.262 came from cut lists, appendix A30 |
| Multicenter → publication | OR **1.402** (0.720–2.595), p = 0.299 | same | | ✅ not significant |
| Chance of a paper, trials against other designs | 30.8% against 16.4% (difference 14.5 points, 4.9–24.0) | `output/publication_chances.csv` | `R/06e_publication_models.R` | ✅ the other predictors held equal |
| Chance of a paper, US against other countries | 15.2% against 21.5% (difference −6.3 points, −11.5 to −1.0), p = 0.020 | same | same | ⚠️ p = 0.051 while the videos were counted; 14 US abstracts are coded as foreign (F22) |
| Chance of a paper, male against female first author | 15.2% against 20.6% (difference −5.4 points, −10.4 to −0.4), p = 0.034 | same | same | ⚠️ p = 0.068 while the videos were counted, and 0.12 with a level per congress |
| Trials, allowing for the congress year | OR **2.51** (1.52–4.14) | `output/congress_year_model.csv` | same | ✅ |
| Papers that PubMed found | 124 of 162 | `output/publication_sources.csv` | `R/06f_publication_sources.R` | ⚠️ the sources were not asked about the same abstracts |
| Gold-standard sensitivity, predictive value | 1.00, 0.48 | `output/validation_metrics.csv` | `R/validation_gold_standard.R` | ⚠️ **do not quote.** The list of 50 misses papers ([F26](FAILURE_MODES.md)) |
| Interrater agreement | 97.3% raw, κ = 0.987, over 370 abstracts | `output/interrater_agreement.csv` | `R/10_interrater.R` | ⚠️ reviewers saw the algorithm's answer, and κ rests almost only on R01 and R02 |
| Logistic-model N | 901 | `output/aim3_logistic_regression.csv` (`n_obs`) | `R/06_analyze_results.R` | ✅ 32 abstracts leave the model through complete-case deletion |
| Cox-model N / events | 901 / 162 | `output/cox_ph_support.csv` | `R/06_analyze_results.R` | ✅ |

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
