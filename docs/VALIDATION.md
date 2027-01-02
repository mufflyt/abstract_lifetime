# Tests and Validation

What the automated tests protect, and what they do not.

- To run them: `Rscript tests/run_suite_gate.R`.
- What counts as green, and why some tests fail on purpose:
  [TEST_GOVERNANCE.md](TEST_GOVERNANCE.md).
- Which decisions the failing tests wait for:
  [DECISIONS_PENDING.md](DECISIONS_PENDING.md).

<!--manifest-count-->20<!--/manifest-count--> tests fail on purpose, each marking a
decision that a person has to make. <!--skip-count-->14<!--/skip-count--> may be skipped,
because they need something that GitHub does not have, such as a browser. Any other
failure or skip turns the run red.

**Two checks go beyond the tests.** `reproduce.R` rebuilds every result table from a
fresh copy and compares it with the saved one. The tests cannot do that: they read the
saved tables, and would not notice if the code no longer produced them.

---

## 1. Is the matching any good?

**This has not been measured properly yet.** `output/validation_metrics.csv` compares the
algorithm with a list of 50 abstracts, the "gold standard". Six of them were videos and are
left out. Of the 44 others:

| | The list has a paper | The list has none |
|---|---:|---:|
| **Algorithm says yes** | 11 | 12 |
| **Algorithm says no** | 0 | 21 |

That gives a sensitivity of 1.00 and a positive predictive value of 0.48. Don't quote
either. The list was made by a computer search, and it misses papers: 10 of the 12
"false" matches have a credited paper, and a reviewer confirmed 7 of those. So the
algorithm is better than 0.48, and by how much is not known
([FAILURE_MODES.md](FAILURE_MODES.md) F26).

What is known comes from the reviewers, who saw the algorithm's answer when they decided:

| Class | People confirmed | People rejected |
|---|---:|---:|
| `definite` | 60 | 1 |
| `probable` | 25 | 5 |
| `possible` | 11 | 34 |

Two reviewers of the same abstract agreed 97.3% of the time, on 370 abstracts.

---

## 2. What is protected, and what is not

| What has to be true | Tested? | Where |
|---|---|---|
| No abstract is lost between cleaning and analysis | yes | `test-pipeline_semantics.R` |
| Each abstract has one ID, and no video is counted | yes | `test-pipeline_semantics.R`, `test-cycle21_id_integrity.R` |
| The cohort, the denominator and the rate add up | yes | `test-decision_precedence_bva.R` |
| A person's decision goes before the algorithm's | yes | `test-decision_precedence_bva.R`, `test-decision_mutation.R` |
| A paper older than its congress never counts | yes | `test-decision_precedence_bva.R`, `test-publication_date_basis.R` |
| Every published abstract has a date | yes | `test-saved_inputs.R`, `test-remediation_invariants.R` |
| The class of a match fits its score | yes | `test-pipeline_semantics.R`, `test-cycle01_thresholds_contracts.R` |
| Every chosen paper is in the candidate pool | yes | `test-remediation_invariants.R`, `test-candidate_pool_index.R` |
| The models say which variables they left out, and why | yes | `test-model_stability.R` |
| The findings hold when a congress is left out | yes | `test-model_stability.R` |
| The numbers in the documents match the results | yes | `test-manuscript_claims.R`, `test-docs_drift.R` |
| Every result can be made again | yes | `reproduce.R`, on each change |
| Each paper belongs to one abstract | tested, and fails on purpose: two papers are shared | `test-cycle06_scoring_composite.R` |
| Every queued abstract was seen by a person | tested, and fails on purpose: 156 of 243 were not | `test-cycle22_decision_log.R` |
| **The whole supplement was read** | **no.** It was not (F1). The shortfall is pinned, so a change is noticed | `test-manuscript_sections.R` | That the manuscript has all its sections, that every reference is cited and can be looked up, and that corrected claims stay out |
| `test-docs_drift.R` |
| **A failed search is told apart from an empty one** | **no.** The older searches do not record it (F5) | |
| **Gender guessed from a name is right** | **no.** Only how many were resolved is tested | |
| **The live services still answer as expected** | **no.** No test uses the network | |
| **The matching finds the right paper** | **no.** The gold standard misses papers (F26) | |

The tags F1, F5 and F26 refer to [FAILURE_MODES.md](FAILURE_MODES.md).

---

## 3. Every test file

### The cohort and the source

| File | Protects |
|---|---|
| `test-pipeline_semantics.R` | The main data files: row counts, years, IDs, classes, plausible ranges |
| `test-cycle16_session_type.R` | The split into oral and video presentations by the journal's headings |
| `test-video_exclusion.R` | That the 149 abstracts marked as videos are left out everywhere, which sets the cohort of 957, and that the flow chart adds up |
| `test-cycle21_id_integrity.R` | `abstract_id`, the key that joins every file |
| `test-cycle11_authors_and_queue.R` | Author lists cut at five names, and the list of abstracts to review |
| `test-senior_author.R` | That only papers from before the congress count, that an unknown author is not counted as inexperienced, and that the sentence names every check that does not support it |
| `test-author_counts.R` | The full author counts from OpenAlex, and that they replace only the lists that were cut |
| `test-cycle15_backfill_contract.R` | The step that fetches missing abstract text from PubMed |
| `test-utils_acquisition.R` | That a supplement PDF is the right file before it is used |
| `test-utils_toc.R` | Reading where the orals end from a table of contents |
| `test-utils_congresses.R`, `test-cycle19_congress_dates.R` | How a congress date is looked up and used |
| `test-congress_dates.R` | The congress dates against the real meetings. Fails on purpose for 2022 |

### Searching and scoring

| File | Protects |
|---|---|
| `test-cycle17_search_layer.R` | The PubMed queries and the candidates they give |
| `test-utils_crossref.R` | The queries to the other indexes |
| `test-openalex_author_search.R` | The search by author, and that a refused request is tried again |
| `test-candidate_merge.R` | That the 27 papers once dropped between search and scoring are kept |
| `test-candidate_pool_index.R` | That `candidate_pool_index.csv` is a true extract of the full candidate pool |
| `test-utils_text.R`, `test-utils_scoring.R` | Comparing titles and names, and adding up a score |
| `test-cycle01_thresholds_contracts.R`, `test-cycle10_score_component_rules.R` | Each rule of the score at its threshold |
| `test-cycle06_scoring_composite.R` | The score as a whole. Two tests fail on purpose |
| `test-publication_date_basis.R` | That the date of the printed issue is the publication date |
| `test-cycle04_validation_sensitivity.R`, `test-cycle23_validation_fidelity.R` | The arithmetic of the gold standard, the sensitivity analyses, and the comparison of abstract and paper |

### The decisions

| File | Protects |
|---|---|
| `test-decision_precedence_bva.R` | The rules that turn scores and decisions into the outcome, at every edge |
| `test-decision_mutation.R` | That the tests above still notice planted faults |
| `test-cycle22_decision_log.R` | The 2,389 rows of the decision log |
| `test-pending_adjudications.R` | That the PI's rulings are in the log, and that they stay out of the agreement between reviewers |

### Variables, models and figures

| File | Protects |
|---|---|
| `test-utils_classify.R`, `test-utils_positivity.R`, `test-utils_pub_types.R` | Reading design, direction of the result and type of paper |
| `test-utils_affiliation.R`, `test-utils_states.R`, `test-utils_acog.R` | Reading practice type, country, state and district from an affiliation |
| `test-cycle12_covariate_integrity.R` | That each model variable holds what its name says |
| `test-cycle13_enrichment_quality.R` | The author details added from other sources |
| `test-cycle14_text_flags_and_tables.R` | The yes/no variables read from the abstract text |
| `test-multicenter_semantics.R` | That `is_multicenter` is what the abstract claims, not a count of affiliations |
| `test-cycle20_gender_resolution.R`, `test-gender_nppes_tier.R` | The order of the eleven gender sources, and the registry as the first |
| `test-cycle02_survival_estimand.R`, `test-cycle03_model_contracts.R` | Who enters the survival curve and the models, and what they report |
| `test-utils_ph.R` | The remedy for effects that change over time, and its labels |
| `test-model_stability.R`, `test-cycle18_missingness_stability.R` | The checks of missing data and of other samples |
| `test-publication_models.R` | Chances, the model with a level per congress, and the curve for team size |
| `test-chance_report.R` | That the sentences and figures for the Results say what the tables say |
| `test-source_chart.R` | Which searches found each published paper, and the UpSet chart of it |
| `test-mysterycall_integrations.R` | Table 1, safe joins, missing data and the record of the R version |
| `test-cycle05_flow_fidelity_tables.R` | The flow-chart numbers and the derived tables |
| `test-figure1_flow_contract.R` | Every number in Figure 1 and in its description in the README |

### Agreement between text, files and results

| File | Protects |
|---|---|
| `test-saved_inputs.R` | That every paper and text the results need is saved, and that a missing date stops the run |
| `test-reproduction.R` | That the comparison after a rebuild notices every change and accepts rounding |
| `test-data_contract.R` | Every row of the final table against `config/` rules |
| `test-remediation_invariants.R` | The faults repaired on 2026-09-03 |
| `test-estimand_drift.R` | That the question, such as who is in the denominator, has not changed unnoticed |
| `test-manuscript_claims.R` | That every number in `manuscript_claims.csv` can be computed again |
| `test-cycle07_manuscript_consistency.R` | The sentences of the manuscript against the results |
| `test-docs_drift.R` | Sizes, column names, links and lists in the documents. Two known shortfalls are pinned at their present size, so a repair has to update the documents too |
| `test-decision_registry.R`, `test-decisions_pending_current.R` | That `DECISIONS_PENDING.md` matches the list it is made from |
| `test-function_docs.R` | That every function is documented, and that its examples are true |
| `test-script_docs.R` | That every script header, `pipeline_manifest.yml` and this list match the code |

### The review app

| File | Protects |
|---|---|
| `test-shiny_app.R` | That the app starts, finds its files and reacts |
| `test-shiny_bundle_currency.R` | That the app's data are those of the analysis. Most of it runs only where the app's data folder exists. It cannot see the live app |
| `test-shiny_e2e.R` | The whole work of a reviewer, in a browser. Runs only with `RUN_SHINY_E2E=true` |

### The project itself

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

---

## 4. When they run

| Workflow | Runs | On |
|---|---|---|
| `tests.yaml` | the decision rules, the planted faults, two checks for names, then everything | every push and pull request, and every night |
| `R-CMD-check.yaml` | everything again | pull requests and `main` |
| `manuscript.yaml` | renders the manuscript and the appendix | every push and pull request |
| `reproduce.yaml` | rebuilds every result and compares | every push and pull request |
