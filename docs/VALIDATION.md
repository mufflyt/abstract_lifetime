# Tests and Validation

Inventory of the test suite, plus an audit of which scientific claims are and
are not protected by a test.

- To run the tests: `Rscript tests/run_suite_gate.R`.
- What counts as green, and why some tests fail on purpose:
  [TEST_GOVERNANCE.md](TEST_GOVERNANCE.md).
- Which decisions the failing tests wait for:
  [DECISIONS_PENDING.md](DECISIONS_PENDING.md).

**Current status**: the checks on the newest pull request show it. Every failing
test is **deliberately left red**: each marks a decision that
belongs to the author rather than to code.

`test-cycle03_model_contracts.R:57` — which asserts that no reported odds ratio
spans a 100-fold interval — now passes, because the `has_funding` interval
narrowed from 0.117–29.04 to 0.293–11.345 when the event count rose from 104 to
171. The underlying concern has not gone away: `has_funding` is TRUE for **7 of
1,106** abstracts (it was 3 before `02d` re-derived the predictors from the
backfilled text), and an estimate from seven events is not interpretable
whatever its interval width. It should be reported as not estimable, or
dropped — `mysterycall_remove_near_zero()` identifies it automatically at a
frequency ratio of 1044:7, above the conventional 19:1 cutoff.

The registered failures are **not listed here.** They live in
[DECISIONS_PENDING.md](DECISIONS_PENDING.md), generated from
`tests/expected_failures.yaml` by `Rscript R/generate_decisions_pending.R`.

This document and the README both used to carry their own hand-maintained copy
of that table. Both drifted to three rows while the manifest grew to
<!--manifest-count-->20<!--/manifest-count-->, which is the same failure the
manifest gate exists to prevent — a description of the truth kept next to the
truth, updated separately, and wrong. There is one copy now, it is generated,
and `tests/testthat/test-decision_registry.R` fails if these counts stop
matching the manifests or if a duplicate table reappears.

<!--skip-count-->14<!--/skip-count--> tests are registered as skipping on
purpose, in `tests/expected_skips.yaml`. That is the number of *registrations*,
not the number that skip in any given run: an approved skip that manages to run
is not an error, so the observed count is usually lower. A skipped test asserts
nothing, so the gate fails on unapproved skips.

**Resolved and removed from the manifest, 2026-09-04.** The Cox
proportional-hazards entry (`test-pipeline_semantics.R::PH assumption holds`,
global p = 0.043) is gone. Per-term Schoenfeld tests attributed the whole
violation to `n_authors` (p = 0.002; every other term p ≥ 0.13), which is now
fitted with a log-time interaction; stratifying on it instead restores the
global test to p = 0.688 without moving any other hazard ratio more than 2%.
The assertion that replaced it is stronger, not weaker: a violation must be
attributed per term, named in a remedy, and the remedy must demonstrably restore
the assumption. See appendix A16 and
[STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md#proportional-hazards).

`tests/run_suite_gate.R` also now fails on a manifest entry naming a test that
never ran, which is the failure this rename would otherwise have introduced.

Fixed during this pass, each having been a genuine failure: the stale deploy
bundle (F11 — bundle refreshed; **the live shinyapps.io app is still stale and
needs `SHINY_DEPLOY=true Rscript shiny/adjudication_app/deploy.R`, which is an
outward-facing publish and is left to the author**), the gold-standard confusion
cells summing to 49 against a stated n = 50, `cohens_kappa` silently `NA`
because `irr` was not installed (now 0.994), `technical_appendix.Rmd` failing to
knit after `sensitivity_analyses.csv` gained a column, and an outdated
assertion in `test-cycle02_survival_estimand.R` that no confirmed publication
may carry a negative interval.

**Note on the deploy-bundle tests.** They measure whether `bundle/` matches the
analysis, not whether the *deployed* application does. A green result means the
next deploy will ship current data; it does not mean reviewers are seeing it.

**And most of them do not run in CI.** `bundle/` is gitignored, so eight of the
eleven tests in `test-shiny_bundle_currency.R` skip on a fresh checkout — the
guard against the defect that actually happened had no CI protection at all.
`shiny/adjudication_app/bundle_manifest.csv` closes that: `deploy.R` writes the
checksum of every source at build time, the file is tracked, and three tests
compare the recorded checksums against the current tracked sources. Those three
(9 assertions) run everywhere. They answer the question that matters — *have the
sources moved since the last deploy?* — without needing the bundle itself.
`pubmed_candidates.csv` is ~130 MB and gitignored, so its row is recorded but
unverifiable in CI; a third test asserts that it is the *only* such row, so a
new unverifiable source cannot slip in unnoticed.
The pre-existing check in `test-shiny_app.R:458` compared modification times,
which a `touch` satisfies; `test-shiny_bundle_currency.R` compares content and
adds functional completeness checks. Nothing in the suite can reach
shinyapps.io.

---

## 1. Test-file inventory

| File | `test_that` blocks | Kind | Runs in CI | Can skip | Requires | Scientific invariant protected |
|---|---:|---|---|---|---|---|
| `test-decision_precedence_bva.R` | 33 | unit + contract, boundary-value | **CI gate 1** | Only the last two blocks, on missing output files | `R/utils_decisions.R`; `output/final_analytical_dataset.csv` and `aim1_publication_rate.csv` for the last two | AUTO-vs-human precedence; the four-branch outcome cascade; denominator arithmetic; that the exported rate is reconstructible |
| `test-decision_mutation.R` | 3 (drives 10+ planted mutants) | mutation | **CI gate 2** | No | `R/utils_decisions.R` | That the BVA battery still *detects* each defect it was written for. A surviving mutant fails the build. |
| `test-cycle01_thresholds_contracts.R` | 10 | unit + contract | Gate 5 | No | `utils_scoring.R`, `utils_congresses.R`, `utils_decisions.R`, `config.yml` | Threshold inclusivity at the cutoff; `Inf`/`NA` handling; cohort sizes 0 and 1; pre-conference short-circuit; date-vector length; order-invariance of dedup; every congress year has a config date |
| `test-pipeline_semantics.R` | 25 | semantic / integration | Gate 5 | Yes — every block guards on file existence | `abstracts_cleaned.csv`, `abstracts_with_matches.csv`, model RDS, `validation_metrics.csv`, `sensitivity_analyses.csv` | Row counts and years; no videos downstream; unique IDs; ID naming; classification vocabulary; score-to-class consistency; plausibility bounds against Cochrane MR000005; coverage floors; Cox validity; PH assumption; gold-standard sensitivity and NPV; cohort ID equality; pre-conference retention; sensitivity monotonicity |
| `test-shiny_app.R` | 27 | integration | Gate 5 | Yes — gitignored artefacts guarded by `skip_if_no_file()` | `shiny/adjudication_app/app.R`, the deploy bundle, `pubmed_candidates.csv` | App parses; required files exist; column contracts; abstract-text coverage by era; reactive behaviour; bundle freshness |
| `test-shiny_e2e.R` | 17, plus 1 that always runs | end-to-end (browser) | Gate 5 | **Opt-in: off unless `RUN_SHINY_E2E=true`** | `shinytest2`, Chrome, `pubmed_candidates.csv` | Full reviewer workflow. Excluded from CI by decision, not by accident: installing `shinytest2` on the runner would launch a browser against an app with no candidate pool to render, producing failures rather than coverage. The exclusion is registered in `tests/expected_skips.yaml`, and a floor assertion inside the file runs in every environment and fails if that entry is removed, so the gap cannot go unrecorded. |
| `test-utils_classify.R` | 32 | unit | Gate 5 | No | `R/utils_classify.R` | Study-design, research-category and procedure classifier behaviour |
| `test-utils_affiliation.R` | 26 | unit | Gate 5 | No | `R/utils_affiliation.R`, `teaching_hospital_names.txt` | Practice type, subspecialty, career stage, teaching-hospital match |
| `test-utils_states.R` | 10 | unit | Gate 5 | No | `R/utils_states.R` | US state and country parsing from affiliations |
| `test-utils_pub_types.R` | 8 | unit | Gate 5 | No | `R/utils_pub_types.R` | Publication-type canonicalisation priority |
| `test-utils_acog.R` | 7 | unit | Gate 5 | No | `R/utils_acog.R` | State → ACOG district mapping |
| `test-utils_scoring.R` | 6 | unit | Gate 5 | No | `R/utils_scoring.R` | Component scoring and `classify_match()` |
| `test-utils_congresses.R` | 6 | unit | Gate 5 | No | `R/utils_congresses.R`, `config.yml` | Congress date lookup |
| `test-utils_text.R` | 5 | unit | Gate 5 | No | `R/utils_text.R` | Title/author normalisation, Jaccard, keyword extraction |
| `test-utils_positivity.R` | 5 | unit | Gate 5 | No | `R/utils_positivity.R` | Result-direction classification |
| `test-utils_crossref.R` | 2 | unit | Gate 5 | No | `R/utils_crossref.R` | Query construction only — no network |
| `test-candidate_merge.R` *(added 2026-12-31)* | 14 | unit + regression | Gate 5 | No | `R/utils_candidate_merge.R`, `is_supplement_article()`, `fixtures/dropped_publications_hall_of_shame.csv` | The 27 papers the merge used to discard reach the pool, the 2015 supplement does not, and no copy of either old filter returns — no network |
| `test-openalex_author_search.R` *(added 2026-12-31)* | 11 | unit | Gate 5 | No | `R/utils_openalex_author.R` | The surname goes to the author field; a refused request stops and is retried on the next run, never recorded as no result — no network, and `openalexR` need not be installed |
| `test-cycle02_survival_estimand.R` | 10 | BVA + semantic + adversarial | Gate 5 | Partially | `final_analytical_dataset.csv`, `km_fit.rds` | Kaplan–Meier set construction; the time-to-publication estimand and its population; per-year denominators; the join that builds the analytical dataset (found and fixed a missing duplicate-`abstract_id` guard in `assign_final_published()`) |
| `test-cycle03_model_contracts.R` | 10 | BVA + semantic + adversarial | Gate 5 | Partially | model RDS, `aim2b`/`aim3` CSVs | Logistic and Cox output contracts; the ≥50%-missing exclusion rule; complete-case attrition; determinism; artefact vintage. Added `n_obs` to `aim3_logistic_regression.csv` (1,010 against a denominator of 1,051 — 41 abstracts leave through complete-case deletion, previously invisible). |
| `test-cycle04_validation_sensitivity.R` | 10 | semantic + adversarial | Gate 5 | Partially | `validation_metrics.csv`, `sensitivity_analyses.csv`, `interrater_agreement.csv`, `search_strategy_efficacy.csv` | Gold-standard confusion-cell partition; sensitivity-scenario denominator consistency; interrater completeness; search-efficacy vintage |
| `test-docs_drift.R` *(added by this pass)* | 15 | contract | Gate 5 | Partially | `docs/*.csv`, the analytical outputs | Documentation-to-data agreement; see §4 |
| `test-model_stability.R` *(added 2026-09-04)* | 7 | contract | Gate 5 | Partially | `model_variable_screen.csv`, the stability outputs, the fitted models | That the screen records a reason for every candidate; that its kept set is exactly what the models were fitted on; that a near-zero-variance term is excluded by that named rule; that a never-present candidate is recorded rather than vanishing; that stability is reported for every fitted term and its label follows its number; that every congress is dropped for every term; and that `is_rct` survives dropping any single congress, and `n_authors` keeps its direction without being significant |
| `test-mysterycall_integrations.R` *(added 2026-09-04)* | 9 | contract | Gate 5 | Partially | Table 1 outputs, `10e` helpers, the missingness outputs, the session snapshot | The four borrowed functions: Table 1 is stratified and its stratum sizes reconcile with the cohort; `safe_join()` blocks a duplicated sidecar key, preserves row count, and still creates columns from an empty-but-typed sidecar; missingness counts match the dataset; the MCAR row records what it did not test; `best_score` is labelled definitional; the snapshot records version, platform and seed |
| `test-gender_nppes_tier.R` *(added 2026-09-04)* | 6 | contract | Gate 5 | Partially | `gender_from_nppes.csv`, `npi_matches.csv`, `gender_resolution_policy.csv`, `abstracts_with_matches.csv` | The NPPES registry tier: population identity with the high-confidence NPI set, vocabulary, resolution rate, NPPES/ABOG agreement floor, that the policy file puts NPPES first and matches the coalesce order in the code, and that every row labelled `nppes` carries the sidecar's value |
| `test-shiny_bundle_currency.R` *(added by this pass)* | 12 | contract + end-to-end | Gate 5 | Yes — the bundle is gitignored | `shiny/adjudication_app/bundle/**`, `abstracts_cleaned.csv`, `match_scores.csv`, `pubmed_candidates.csv` | Whether the adjudication app serves the data the analysis was run on: md5 equality for the five verbatim files, cohort identity, no abstract under-served candidates, every winning PMID displayable, the candidate-to-score join resolves, and `deploy.R` gates publication behind `SHINY_DEPLOY`. Two tests drive the real server through `shiny::testServer()`. |
| `test-remediation_invariants.R` *(added by this pass)* | 10 | contract | Gate 5 | Partially | `abstracts_cleaned.csv`, `final_analytical_dataset.csv`, `pubmed_candidates.csv`, the aim CSVs | The defects fixed on 2026-09-03: no scraper footnote in `abstract_text`; no covariate structurally zero across a congress outside 2017–2018; `abstract_word_count` nonzero wherever text exists; the enrichment block survives a step-5 re-run; one subspecialty vocabulary; subgroup tables carry their availability split; sensitivity scenarios name their denominator; every winning PMID resolves; every published abstract carries a date; pre-congress publications are confined and excluded from Aim 2 |

### The other test files

**The cohort and the source**

| File | Protects |
|---|---|
| `test-cycle16_session_type.R` | The split into oral and video presentations, which sets the cohort of 1,106 |
| `test-cycle21_id_integrity.R` | `abstract_id`, the key that joins every file |
| `test-cycle11_authors_and_queue.R` | Author lists cut at five names, and the list of abstracts to review |
| `test-author_counts.R` | The full author counts from OpenAlex, and that they replace only the lists that were cut |
| `test-cycle15_backfill_contract.R` | The step that fetches missing abstract text from PubMed |
| `test-utils_acquisition.R` | That a supplement PDF is the right file before it is used |
| `test-utils_toc.R` | Reading where the orals end from a table of contents |
| `test-congress_dates.R` | The congress dates against the real meetings. Fails on purpose for 2022 |
| `test-cycle19_congress_dates.R` | How a congress date is looked up and used |

**Searching, scoring and the decisions**

| File | Protects |
|---|---|
| `test-cycle17_search_layer.R` | The PubMed queries and the candidates they give |
| `test-candidate_pool_index.R` | That `candidate_pool_index.csv` is a true extract of the full candidate pool |
| `test-cycle10_score_component_rules.R` | Each rule of the score at its threshold |
| `test-publication_date_basis.R` | That the date of the printed issue is the publication date |
| `test-cycle22_decision_log.R` | The 2,372 rows of the decision log |
| `test-pending_adjudications.R` | The rulings not yet in the log, and the rate they would give |
| `test-cycle23_validation_fidelity.R` | The gold-standard measures and the comparison of abstract and paper |

**Covariates, models and figures**

| File | Protects |
|---|---|
| `test-cycle12_covariate_integrity.R` | That each model variable holds what its name says |
| `test-cycle13_enrichment_quality.R` | The author details added from other sources |
| `test-cycle14_text_flags_and_tables.R` | The yes/no variables read from the abstract text |
| `test-cycle20_gender_resolution.R` | The order of the eleven gender sources |
| `test-multicenter_semantics.R` | That `is_multicenter` is what the abstract claims, not a count of affiliations |
| `test-cycle18_missingness_stability.R` | The checks of missing data and model stability |
| `test-publication_models.R` | Chances, the model with a level per congress, and the curve for team size |
| `test-chance_report.R` | That the sentences and figures for the Results say what the tables say |
| `test-source_chart.R` | Which searches found each published paper, and the UpSet chart of it |
| `test-saved_inputs.R` | That every paper and text the results need is saved, and that a missing date stops the run |
| `test-reproduction.R` | That the comparison after a rerun notices every change and accepts rounding |
| `test-utils_ph.R` | The remedy for effects that change over time, and its labels |
| `test-cycle05_flow_fidelity_tables.R` | The flow-chart numbers and the derived tables |
| `test-figure1_flow_contract.R` | Every number in Figure 1 and in its description in the README |

**Agreement between text, files and results**

| File | Protects |
|---|---|
| `test-data_contract.R` | Every row of the final table against `config/` rules |
| `test-estimand_drift.R` | That the question, such as who is in the denominator, has not changed unnoticed |
| `test-manuscript_claims.R` | That every number in `manuscript_claims.csv` can be computed again |
| `test-cycle07_manuscript_consistency.R` | The sentences of the manuscript against the results |
| `test-decisions_pending_current.R` | That `DECISIONS_PENDING.md` matches the list it is made from |
| `test-function_docs.R` | That every function is documented, and that its examples are true |
| `test-script_docs.R` | That every script header, `pipeline_manifest.yml` and this list match the code |

**The project itself**

| File | Protects |
|---|---|
| `test-ci_contract.R` | That `config/ci_contract.yml` describes the checks that run |
| `test-gate_rules.R` | The rules that decide between green and red |
| `test-gate_skip_report.R` | The report on skipped tests |
| `test-skip_guard.R` | Which skipped tests are allowed |
| `test-cycle24_governance_coherence.R` | That these rules do not contradict each other |
| `test-deidentification_guard.R` | That no reviewer can be identified from the repository |
| `test-operator_identity.R` | That no name or path of a machine is committed |
| `test-dependency_lockfile.R` | That `renv.lock` lists every package the code uses |
| `test-cycle08_reproducibility_contracts.R` | The order of the pipeline, and that the documents render |
| `test-cycle09_encoding_locale_seed.R` | Accents, language settings and random seeds |
| `test-yaml_reader_consistency.R` | That settings files are read in one way |

### When they run

`.github/workflows/tests.yaml` runs on every push and pull request, and every
night. It has five gates, in the order given in
[TEST_GOVERNANCE.md](TEST_GOVERNANCE.md#the-gates-in-order): the decision
rules, the mutation tests, two identity guards, then the full suite. The mutation
tests are unusual and worth keeping. They fail when the suite stops detecting a
planted fault, which a passing run cannot show.
`.github/workflows/R-CMD-check.yaml` runs the full suite again under the same
rules.

**No network test exists.** Every API wrapper is tested on query construction
only. A live-API contract test would have caught the Europe PMC over-exclusion
described in [PUBLICATION_SEARCH.md](PUBLICATION_SEARCH.md) §1.

---

## 2. Scientific invariants

| Scientific invariant | Test exists? | Test file | Strength |
|---|---|---|---|
| No unexplained abstract loss between cleaned and analytical | **Yes** | `test-pipeline_semantics.R:276` — `expect_setequal(ids1, ids2)` | **Strong.** Full set equality, the assertion that was weakened while the denominator defect was live. |
| Unique abstract IDs | Yes | `test-pipeline_semantics.R:39` | Strong |
| ID naming convention | Yes | `test-pipeline_semantics.R:47` | Moderate — regex only |
| No videos downstream | Yes | `test-pipeline_semantics.R:29` | Strong |
| Publication cannot precede the congress unless explicitly classified | Yes | `test-pipeline_semantics.R:90, 139, 292` | **Moderate.** Asserts `excluded` rows have negative `date_pts` and that no *published* abstract has a negative `months_to_pub`. Does not catch the coarse-date misdating in F14. |
| One authoritative classification per abstract | Yes | `test-pipeline_semantics.R:59` (vocabulary) + `:39` (uniqueness) | Strong |
| Denominator reconciliation (cohort − pending = evaluated; published + not = evaluated) | **Yes** | `test-decision_precedence_bva.R:164, 208` | **Strong.** Asserted on synthetic boundary cases *and* on the shipped outputs. |
| Exported rate is reconstructible from exported counts | Yes | `test-decision_precedence_bva.R:223` | Strong — this is the test that forced `n_evaluated` into `aim1_publication_rate.csv` |
| Candidate score in range | Partial | `test-pipeline_semantics.R:68, 79` | Moderate — asserts definite ≥ 7 and no_match < 3; no explicit `[-5, 14]` bound |
| Publication-date validity | Partial | `test-pipeline_semantics.R:129, 139` | Moderate — bounds the median at 6–36 months and forbids negative times among the published |
| Missing-data mechanism | **Yes** | `test-mysterycall_integrations.R`, `R/06b_missingness.R` | Moderate. Little's MCAR is run and recorded, and the 55 unresolved are compared against the evaluated on every model covariate. Two substantive differences found. |
| Human-adjudication completeness | **No** | — | **GAP.** Nothing asserts that every cohort abstract has a decision, nor that decisions with no matching abstract are accounted for (47 video orphans). |
| One publication per abstract | **Yes** | `test-cycle06_scoring_composite.R:116` | **Strong, and currently violated by design** — 2 PMIDs are credited to 4 abstracts. Surfaced in `final_pmid_shared`. F17. |
| Final dataset grain | Partial | `test-pipeline_semantics.R:18` | Moderate — row count and year set, on `abstracts_with_matches.csv` |
| Model specification is recorded, not inferred | **Yes** | `test-model_stability.R` | **Strong.** `output/model_variable_screen.csv` gives a decision and a reason for every candidate, and the test asserts the kept set equals the fitted terms. |
| Regression findings are sample- and congress-robust | **Yes** | `test-model_stability.R` | Moderate. 500 bootstrap refits and 84 leave-one-congress-out refits; the test pins the two robust terms. |
| Model cohort reconciliation | **Yes** | `test-cycle03_model_contracts.R`, `test-remediation_invariants.R` | Moderate. `aim3_logistic_regression.csv` now exports `n_obs` (1,010 against a denominator of 1,051), and publication-date coverage among the published is asserted at ≥ 95% — it is now 170 of 170. |
| Manuscript numbers match generated output | Partial → **now yes** | `test-docs_drift.R` | Moderate — see §4 |
| Every congress year has a config date | Yes | `test-cycle01_thresholds_contracts.R:175` | Strong |
| Classifier boundary behaviour | Yes | `test-cycle01_thresholds_contracts.R:24, 41, 90` | Strong |
| Dedup is order-invariant | Yes | `test-cycle01_thresholds_contracts.R:151` | Strong |
| **Candidate pool matches what was scored** | **Yes** | `test-remediation_invariants.R`, `test-docs_drift.R` | **Strong, and now satisfied.** Every winning PMID resolves; cohort pairs 64,728 against 64,718 scored. Fixed by `scripts/rebuild_candidate_pool.R`. |
| **Cohort completeness against the source supplement** | **No** | — | **GAP — and it is currently violated.** Nothing compares the captured DOI set against Crossref. F1. |
| **Predictor derivation postdates the text backfill** | **Yes** | `test-remediation_invariants.R` | **Strong.** Asserts no text-derived covariate is 0% across a whole congress outside 2017–2018, and that no scraper footnote sits in `abstract_text`. Fixed by `R/02d_rederive_predictors.R`. |
| **Subgroup variables are not outcome-conditional** | **Partly** | `test-remediation_invariants.R` | Moderate. The rate is still emitted, but every row now carries the availability split and an `outcome_conditional_stratifier` flag, and the test asserts those columns exist. |
| **The demographics merge ran** | **Partly** | `test-remediation_invariants.R` | Moderate. The enrichment block's presence in `abstracts_with_matches.csv` is asserted, and `00_run_all.R` now calls `10e`. The automatic variable screen in `06` still drops an absent term silently. |
| Search failure is distinguishable from a zero result | **No** | — | **GAP.** No status is recorded, so no test is possible without a code change. F5. |
| Gender inference quality | Partial | `test-pipeline_semantics.R:156` (coverage ≥ 60%) | **Weak.** Coverage is not accuracy. Nothing tests the 282 conflicts or the 179 values from an initial. |

---

## 3. Two coverage thresholds that were re-pointed

`test-pipeline_semantics.R:168` (`practice_type`) and `:184` (citation counts)
previously asserted ≥ 80% and ≥ 90%. Both were unsatisfiable rather than unmet:
`practice_type` can only exist for abstracts with a matched publication (17.5%
achieved), and a citation count only exists for a matched publication. They are
now regression floors against the achieved level. That is the right call, but it
means neither test can detect a *degradation* larger than the floor's slack.

---

## 4. The documentation-drift test added by this pass

`tests/testthat/test-docs_drift.R` asserts, against the live files:

1. Every script path named in `docs/pipeline_manifest.yml` exists.
2. Every file marked `authoritative` in `docs/data_inventory.csv` exists.
3. `output/final_analytical_dataset.csv` has exactly the documented dimensions
   (1,106 × 93).
4. The `classification` levels in the data are exactly the six documented.
5. `manual_decision` levels are exactly `match`/`no_match`/`skip`.
6. Every column of the final dataset appears in `docs/data_dictionary.csv`
   (no undocumented column).
7. Every variable in `docs/data_dictionary.csv` appears in the final dataset
   (no documented column has disappeared).
8. Every variable used in the fitted Cox and logistic models appears in the
   data dictionary.
9. The documented numerator and denominator (170 / 1,051) agree with
   `output/final_analytical_dataset.csv` and with
   `output/aim1_publication_rate.csv`.
10. The README headline agrees with the generated result.
11. `07`/`08`'s inline decision logic still agrees with
    `R/utils_decisions.R` on every row (guards F9).
12. The two known-violated invariants (F2's candidate-pool shortfall and F1's
    per-congress capture ceiling) are pinned at their **current** values, so
    they fail if they get worse *and* fail if they are fixed without updating
    the documentation.

Point 12 is deliberate. A test that simply asserted the correct invariant would
fail today and be muted; a test pinned to the current value keeps the defect
visible in every run and forces the documentation to be updated when it is
fixed.


---

## 5. The gold-standard confusion matrix

`output/validation_metrics.csv` reported `n = 50` while
`true_positives (13) + false_positives (13) + false_negatives (0) +
true_negatives (23) = 49`, and `accuracy` divided a numerator measured on the 49
classified rows by a denominator of 50. The 50th abstract carries `NA` in
`truth` or `predicted` and is dropped from all four cells by `na.rm`.

Fixed on 2026-09-03 in the parallel test workstream:
`R/validation_gold_standard.R` now exports `n_classified` alongside `n`, and
accuracy divides by `n_classified` (0.720 → **0.735**).

The remaining point to carry into the manuscript is **PPV = 0.50**: before human
adjudication, half the algorithm's positive calls are wrong. That is the
justification for the review step, and it belongs alongside the sensitivity
figure of 1.00 rather than behind it. `n = 50` is also small enough that every
metric has a wide interval; no interval is currently reported.
