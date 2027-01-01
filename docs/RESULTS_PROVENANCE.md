# Results Provenance

Every number that appears in the README, the manuscript drafts, the technical
appendix, the generated tables or the figures, mapped to the file and the code
that produced it, with a verification status.

Section 1 was re-verified against the committed outputs on 2026-12-26. Sections 3
to 5 are the record of the 2026-09-03 audit and describe the repository as it
stood after the remediation pass in [FAILURE_MODES.md](FAILURE_MODES.md); their
"current value" column means current on that date. **Status key**: ✅ current and correct · ⚠️ correct but easy to
misread · ❌ stale or wrong.

---

## 1. Headline results

| Claim | Current value | Source dataset | Code | Verification |
|---|---:|---|---|---|
| Total presentations parsed | 1,154 | `data/processed/abstracts_parsed_web.csv` | `R/01b_parse_web.R` | ✅ `nrow()` |
| Video presentations excluded | 48 | same | `R/02_clean_abstracts.R:51-56` | ✅ |
| **Analytical cohort** | **1,106** | `output/final_analytical_dataset.csv` | `R/02_clean_abstracts.R` | ✅ `nrow()` |
| Unresolved adjudication | 55 | same | `R/utils_decisions.R:164-170` | ✅ `sum(is.na(final_published))` |
| **Publication-rate denominator** | **1,051** | same | `R/06_analyze_results.R:399` | ✅ 1,106 − 55 |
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
| Gold-standard sensitivity | 1.00 | `output/validation_metrics.csv` | `R/validation_gold_standard.R` | ⚠️ n = 50, of which **49 classified** (`n_classified`); PPV is **0.50** and accuracy 0.735 |
| Interrater agreement | 98.1% raw, κ = 0.994, over 519 abstracts | `output/interrater_agreement.csv` | `R/10_interrater.R` | ⚠️ reviewers were not blinded to the algorithm's answer |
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

## 3. Numbers in `CHANGELOG.md` and `NEWS.md`

| Claim | Status | Current value |
|---|---|---|
| "`output/final_analytical_dataset.csv` — unified **1,067 × 90**" | ❌ | 1,106 × 90 |
| "`gender_conflicts.csv` — **277** cross-source gender disagreements" | ❌ | 228 |
| "`gender_from_openalex.csv` — 157 resolutions" | ✅ | 157 rows |
| "`gender_from_open_payments.csv` — 16 resolutions" | ✅ | 16 rows |
| "Publication rate 17.2% → 16.9%; cohort 1,067 → 1,106; published 174 → 178" | ✅ | end state verified |
| "`10e_merge_demographics.R` is the **sole writer** to `abstracts_with_matches.csv`" | ✅ corrected in CHANGELOG | **six** writers: `01d`, `05`, `09b`, `09d`, `09e`, `10e`, plus an inline block in `00_run_all.R`. `05` no longer destroys the others' columns (F10). |
| "`10g_second_author_triangulation.R` returns zero rows" | ✅ | 0 rows |
| "Three `test-pipeline_semantics.R` failures … remain" | ❌ | `test-pipeline_semantics.R` now passes in full; the single remaining failure is `test-shiny_app.R:458` (stale deploy bundle) |
| "1,106 vs 1,067 row mismatch between `abstracts_cleaned.csv` and `abstracts_with_matches.csv`" | ❌ | both are 1,106; the mismatch was resolved by the denominator fix |
| "NPI … 60,846 board-certified OB/GYNs" | — | unverifiable — the ABOG file is absent |

---

## 4. Numbers in the manuscript drafts

`docs/abstract_results_section.Rmd` and `docs/aagl_abstract_programmatic.Rmd`
are **fully programmatic** — every figure is an inline `r` expression reading
the pipeline CSVs. There are therefore no stale *numbers* in them. There are
stale *sentences*:

| Location | Problem | Status |
|---|---|---|
| `aagl_abstract_programmatic.Rmd`, Results | "Multicenter studies were **also significantly more likely** to reach full publication (OR `r multi_or` …)" — the inline values it prints are OR 1.88, CI 0.86–3.88, p = 0.096 | ❌ the prose asserts significance that the numbers it prints contradict |
| `aagl_abstract_programmatic.Rmd`, Interventions | "All probable algorithmic matches were confirmed via **blinded** human adjudication" | ❌ review is not blinded: the app displays the classification tier and every score component and pre-selects the algorithm's answer (`shiny/adjudication_app/app.R:1133-1140`) |
| `aagl_abstract_programmatic.Rmd`, Results | "RCTs … more likely to be published than **observational studies**" | ❌ the reference category is `is_rct == FALSE`, i.e. every non-RCT design |
| `aagl_abstract_programmatic.Rmd`, Interventions | "6-strategy search across … (PubMed, CrossRef, Europe PMC, OpenAlex)" | ⚠️ omits Semantic Scholar and the DOI chain; "6-strategy" describes PubMed alone |
| `abstract_results_section.Rmd:46-47` | `n_community <- prac$n[prac$practice_type == "community"]` | ❌ **renders empty.** `classify_practice_type()` no longer emits a `community` level; `aim1_by_practice_type.csv` has `academic`, `military_va`, `private_practice`, `research_institute`. The inline `r n_community` on line 184 produces `numeric(0)`. |
| `abstract_results_section.Rmd:130` | describes practice type as "academic, community, military/VA, research institute, or private practice" | ❌ five levels described, four produced |
| `technical_appendix.Rmd` A8.3 | static table giving 97 abstracts per year and 2017 coverage 0% | ❌ current values are 93–98 per year and 2017 = 1/97 = 1.0%. The **adjacent code chunk computes the correct table**, so the rendered document contradicts itself. |
| `technical_appendix.Rmd` A8.1 | "667 of 1,106 abstracts (60%) had no recoverable abstract text" | ⚠️ 667 is the count *before* recovery; after recovery 184 have no `abstract_text`. The sentence is about the initial state and is correct as written but reads as a final figure. |

---

## 5. Numbers in tables and figures

| Artefact | Generated | Consistent with the current analysis? |
|---|---|---|
| `output/figures/classification_tiers.csv` | 2026-09-01 22:16 | ✅ 1,154 / 48 / 1,106 / 131 / 81 / 142 / 39 / 713 |
| `classification_tiers.png` | 2026-09-01 22:16 | ✅ |
| `figure1_strobe_flowchart.{png,pdf}` | 2026-09-03 14:56 | ✅ asserts its own arithmetic with `stopifnot()` |
| `figure2`–`figure6`, `figureS1`–`figureS4` | 2026-09-01 22:16 | ⚠️ one analysis run behind. `06_analyze_results.R` was re-run 2026-09-03 15:27; the model outputs are **byte-identical** to the 2026-09-01 versions (verified against commit `e288259`), so the figures are numerically current, but a future re-run will silently desynchronise them. |
| `output/tables/table1`–`table4` | 2026-09-01 22:16 | ⚠️ same |
| `output/aim1_by_practice_type.csv` | 2026-09-03 | ⚠️ now carries `availability_among_published` (81.5%) vs `availability_among_unpublished` (2.4%) and an `outcome_conditional_stratifier` flag. Still not a publication rate — see §6. |
| `output/aim1_by_subspecialty.csv` | 2026-09-03 | ⚠️ same (77.5% vs 1.9%) |
| `output/aim5_publication_bias.csv` | 2026-09-03 | ✅ regenerated; `result_positivity` restored to `05`'s select |
| `output/search_strategy_efficacy.csv` | 2026-04-19 | ❌ **still stale** — a pre-correction measurement. Regenerating it requires re-running the search layer. |
| `output/aim4_strategy_performance.csv` / `table4` | 2027-01-01 | ✅ the saved searches were repeated for the 170 published papers, because the original record was lost |
| `output/publication_sources.csv` | 2027-01-01 | ✅ one row per published abstract, one column per source |
| `output/figures/strobe_flow.{png,pdf,svg}` | removed 2026-09-05 | ❌ deleted with `R/strobe_flow_diagram.R`; superseded by `figure1_strobe_flowchart` |

---

## 6. Two subgroup tables that must not be read as publication rates

`output/aim1_by_practice_type.csv` reports 87.3% for academic centres, 100% for
military/VA and 100% for research institutes.
`output/aim1_by_subspecialty.csv` reports 90.4% for general OB/GYN and 100% for
FPMRS, REI, obstetrics and surgery_other. These are **not** publication rates.

`practice_type` and `subspecialty` are parsed from the **matched publication's**
PubMed affiliation string. They can only exist for an abstract that has a
matched publication:

| | published | not published |
|---|---:|---:|
| `practice_type` present | 145 | 21 |
| `practice_type` absent | 33 | 852 |

Conditioning the rate on a variable that is itself a near-deterministic function
of the outcome produces ~90% in every stratum by construction. The same holds
for `subspecialty` (138 published vs 17 unpublished have a value).

`figure4_subgroup_rates.png` plots these panels alongside genuinely
outcome-independent strata (study design, gender), which invites the reader to
compare them.

`subspecialty_unified` and `state_unified` are partly rescued by their NPI
component, which does not depend on a match (206 unpublished abstracts have a
`subspecialty_unified`), but they are still strongly outcome-associated and
carry the mixed-vocabulary problem described in
[AUTHOR_ENRICHMENT.md](AUTHOR_ENRICHMENT.md) §5.

**The tables now flag themselves.** `subgroup_rate()` in
`R/06_analyze_results.R` attaches the availability split and an
`outcome_conditional_stratifier` column to every row, and warns at run time. The
rate is still emitted because it is the correct conditional quantity and the
manuscript reads these files. `figure4_subgroup_rates.png` still plots these
panels beside outcome-independent strata; whether to drop them is a
presentation decision.

---

## 7. Which conflicting file wins

Where two files disagree, the authoritative one is named in
[SOURCE_OF_TRUTH.md](SOURCE_OF_TRUTH.md). In every case above the generated
output is right and the prose is stale, with two exceptions: the two subgroup
CSVs in §6, where the generated output is arithmetically correct and
scientifically misleading, and `aim5_publication_bias.csv` /
`search_strategy_efficacy.csv`, where the generated output is simply old.
