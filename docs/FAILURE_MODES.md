# What has gone wrong, and what still could

Places where a run can give a result that looks right and is not. Each entry says what
fails, how to notice it, and what prevents it. Entries are never deleted, so the record
of a repaired fault stays.

🔴 changes a reported number · 🟠 changes how to read one · 🟡 has not reached a result

| | | What happens | State |
|---|---|---|---|
| [F1](#f1--the-supplement-listing-is-truncated-at-100-items-per-congress--has-occurred) | 🔴 | Only the first 100 or so items of each supplement were read | **Open.** ScienceDirect no longer answers |
| [F2](#f2--pubmed_candidatescsv-is-stale-relative-to-match_scorescsv--fixed-2026-09-03) | 🔴 | The candidate file was older than the scores | Fixed 2026-09-03 |
| [F3](#f3--study-characteristics-were-derived-before-the-abstract-text-existed--fixed-2026-09-03) | 🔴 | Study characteristics were read before the abstract text was there | Fixed 2026-09-03 |
| [F4](#f4--two-subgroup-tables-condition-on-the-outcome--fixed-2026-09-03) | 🟠 | Two tables look like publication rates and are not | Fixed 2026-09-03: the tables say so |
| [F5](#f5--a-failed-api-call-is-indistinguishable-from-a-genuine-zero-result--latent-may-already-have-occurred) | 🟠 | A failed search looks like an empty one | **Open** for the older searches |
| [F6](#f6--checkpoints-resume-but-never-invalidate--has-occurred) | 🟠 | A changed query is not run again for finished abstracts | **Open** |
| [F7](#f7--search-stage-short-circuits-skip-silently--has-occurred) | 🟠 | Steps are skipped without a word | **Open** |
| [F8](#f8--00_run_allr-never-runs-the-demographics-merge--fixed-2026-09-03) | 🔴 | The full run left out the author demographics | Fixed 2026-09-03 |
| [F9](#f9--three-copies-of-the-decision-logic--fixed-2026-09-03) | 🟡 | The decision rules existed three times | Fixed 2026-09-03 |
| [F10](#f10--05_adjudicater-recreates-the-accumulator--fixed-2026-09-03) | 🟡 | Running step 5 alone deleted later columns | Fixed 2026-09-03 |
| [F11](#f11--the-shiny-deploy-bundle-is-135-days-stale--fixed-2026-09-03-bundle-live-app-awaiting-a-deploy) | 🟠 | The review app showed old data | Data fixed 2026-09-03. **The live app waits for a deploy** |
| [F12](#f12--publication-metadata-is-not-refreshed-when-a-reviewer-supplies-a-pmid--fixed-2026-09-03) | 🟡 | A reviewer's paper kept the algorithm's date | Fixed 2026-09-03 |
| [F13](#f13--a-missing-decisions-file-changes-the-headline-silently) | 🟡 | Without the decision log the rate changes silently | **Open** |
| [F14](#f14--coarse-pubmed-dates-are-silently-resolved-to-1-january) | 🟡 | A date with only a year counts as 1 January | **Open** |
| [F15](#f15--stale-generated-artefacts-that-no-longer-have-a-producer--partly-fixed-2026-09-03) | 🟡 | Result files that no script makes | Fixed, except for one table of search yields |
| [F16](#f16--external-absolute-paths-outside-the-repository--fixed-2026-09-03) | 🟡 | Paths that only worked on one computer | Fixed 2026-09-03 |
| [F17](#f17--one-publication-credited-to-two-abstracts--surfaced-2026-09-03-narrowed-2026-09-05) | 🟠 | Two papers are each credited to two abstracts | **Needs a ruling** |
| [F18](#f18--06-counts-two-pre-congress-papers-when-the-candidate-pool-is-absent--fixed-2027-01-01-committed-results-unaffected) | 🔴 | A fresh copy counted 172 instead of 170 | Fixed 2027-01-01 |
| [F19](#f19--the-2022-congress-is-dated-25-days-early--has-occurred-unfixed) | 🟠 | The 2022 congress is dated 25 days early | **Open.** Needs a yes to correct it |
| [F20](#f20--the-supplementary-searches-found-papers-that-the-merge-then-discarded--code-fixed-2026-12-31-committed-results-not-yet-re-run) | 🔴 | Papers were found and then dropped before scoring | Code fixed 2026-12-31. **The new candidates wait for rulings** |
| [F21](#f21--the-pubmed-date-filter-keeps-the-letters-and-drops-the-papers--fixed-2027-01-01-committed-results-unaffected) | 🔴 | The PubMed filter would have kept only letters | Fixed 2027-01-01. Never reached a result |
| [F22](#f22--us-hospitals-named-after-other-countries-count-as-foreign--has-occurred-unfixed) | 🟡 | 14 US hospitals count as foreign | **Open** |
| [F23](#f23--the-unused-sheet-clean-up-could-damage-the-decision-log--latent-never-run-from-the-code) | 🟡 | An unused clean-up could damage the decision log | **Open.** Nothing calls it |
| [F24](#f24--a-source-that-answers-nothing-looks-like-a-source-that-finds-nothing--has-occurred-abstracts-searched-again) | 🟠 | OpenAlex answered nothing for two congresses | Searched again. **What it found waits for rulings** |
| [F25](#f25--a-paper-without-a-year-in-the-first-row-stopped-the-analysis--fixed-2027-01-01-never-reached-a-result) | 🟡 | A paper without a year stopped the analysis | Fixed 2027-01-01. Never reached a result |
| [F26](#f26--the-gold-standard-is-a-computers-list-and-it-misses-papers--has-occurred-unfixed) | 🟠 | The gold standard misses papers, so the matching looks worse than it is | **Open.** Needs a check by hand |
| [F27](#f27--two-reviewers-marked-149-cohort-abstracts-as-videos--fixed-2027-01-01-for-what-people-have-seen) | 🔴 | 149 abstracts in the cohort of orals were videos, said two reviewers | Left out 2027-01-01. **2012 to 2017 is unchecked** |

An entry that is fixed describes the code and the numbers **as they were then**.

---

## F1 🔴 The supplement listing is truncated at ~100 items per congress — **has occurred**

**Failure.** `R/01b_parse_web.R` fetches one issue-listing page per congress.
Offset pagination is attempted only when the first page returns exactly 100
items, and ScienceDirect returns the same page for every offset, so the loop
breaks immediately. The result is 93–100 presentations captured per
congress against 392–852 supplement items deposited in Crossref. In 2012–2021
the captured window ends while still inside the Oral block, so an unknown number
of oral presentations were never ingested. Every downstream number is correct
*for the abstracts that were captured*; the cohort definition is what is wrong.

**Detection.** Compare each congress's captured DOI set against Crossref:
`api.crossref.org/journals/1553-4650/works?filter=from-pub-date:<Y>-11-01,until-pub-date:<Y>-11-30`,
counting records with `S`-prefixed pagination. A capture that stops at 93–100
in every year, with no `Video` or `Poster` row in ten of twelve years, is the
signature. Full evidence in [COHORT_ASSEMBLY.md](COHORT_ASSEMBLY.md) §5.

**Prevention.** Enumerate the supplement from Crossref (which is complete and
unauthenticated) rather than from the ScienceDirect listing, and use
ScienceDirect only to fetch each article page. Add a test that asserts the
captured DOI count per congress equals the Crossref supplement count, or fails
loudly with the shortfall. Failing that, log the raw listing item count per
congress so the ceiling is visible in the run log.

---

## F2 🔴 ~~`pubmed_candidates.csv` is stale relative to `match_scores.csv`~~ — **FIXED 2026-09-03**

**Failure.** `R/03b_search_crossref.R` rewrites `pubmed_candidates.csv` in
place at the end of every supplementary-search run. On 2026-04-19,
`04_score_matches.R` ran at 09:21 and `03b` rewrote the candidate file at 09:47.
The file now on disk is a **strict subset** of the pool that was scored:

| | value |
|---|---:|
| Candidate pairs scored (`sum(n_candidates)`, and `match_scores_detailed.rds`) | 64,718 |
| Rows in `pubmed_candidates.csv` | 48,984 |
| Winning PMIDs (`best_pmid`) absent from the file | **283 of 1,102 (25.7%)** |
| `abstract_id` values in the file that are not in the cohort | 610 (from the superseded 686-row 2023 scrape, `AAGL2023_099`–`AAGL2023_686`) |

`R/05_adjudicate.R` joins publication metadata onto `best_pmid` from this
file. For the 283 unresolvable PMIDs the join yields `NA`, so `pub_title`,
`pub_journal`, `pub_year`, `pub_doi`, `pub_first_author` and `months_to_pub` are
blank **even for `definite` matches**.

Consequences in the shipped results:

- Only 137 of 1,106 rows carry publication metadata.
- **74 of the 178 published abstracts have no publication date.**
- Aim 2's median (13.8 months, IQR 6.3–25.0) is computed on 104 events.
- The Kaplan–Meier fit has n = 977 and 104 events instead of 1,051 and 178; the
  74 dateless events are dropped, not censored, so the curve understates
  cumulative publication.
- The Cox model has 104 events.
- Aim 4's strategy attribution joins the same file and is understated.

`data/processed/match_scores_detailed.rds` still holds all 64,718 scored pairs
with their PMIDs and component scores — the publication *metadata* is what was
lost, and it is recoverable by refetching those 283 PMIDs from PubMed.

**Detection.**
```r
sc   <- readr::read_csv("data/processed/match_scores.csv")
cand <- readr::read_csv("data/processed/pubmed_candidates.csv")
stopifnot(sum(sc$n_candidates) == nrow(cand))
stopifnot(all(na.omit(as.character(sc$best_pmid)) %in% cand$pmid))
```
Both failed at the time. `tests/testthat/test-docs_drift.R` asserts them now.

**Fix applied.** `scripts/rebuild_candidate_pool.R` takes every
(abstract_id, pmid) pair recorded in `match_scores_detailed.rds` — the surviving
record of what was scored — plus every reviewer-supplied `manual_pmid`, refetches
the missing metadata from PubMed in batches of 100, and rebuilds the file. It is
resumable and drops rows keyed to `abstract_id`s outside the 1,154 parsed
presentations. Recovered rows are tagged `strategies = "unrecovered"`, because
the strategy provenance lived only in the overwritten file and cannot be
restored; Aim 4 can therefore exclude them rather than miscount them.

**Result.**

| | before | after |
|---|---:|---:|
| Rows in the pool | 48,984 | 65,697 |
| Cohort pairs vs `sum(n_candidates)` | 48,984 vs 64,718 | **64,728 vs 64,718** |
| Winning PMIDs unresolvable | 283 | **0** |
| Published abstracts with a publication date | 104 / 178 | **178 / 178** |
| Aim 2 median time to publication | 13.8 mo (IQR 6.3–25.0) on 104 | **13.7 mo (IQR 5.7–22.6) on 171** |
| Kaplan–Meier events | 104 | **171** |
| Cox events | 104 | **171** |

`R/06_analyze_results.R` now also re-joins the publication fields on
`final_pmid` rather than inheriting `05`'s join on `best_pmid`, which is what
fixes F12 at the same time.

**Remaining prevention.** `03b` still rewrites the pool in place. Making it
append to a separate file, or recording the pool's hash beside
`match_scores.csv`, would stop the defect recurring.
`tests/testthat/test-docs_drift.R` and
`tests/testthat/test-remediation_invariants.R` both now assert that every
winning PMID resolves.

---

## F3 🔴 ~~Study characteristics were derived before the abstract text existed~~ — **FIXED 2026-09-03**

**Failure.** `R/02_clean_abstracts.R` derives ~20 predictor variables by regex
over `search_text = coalesce(abstract_full_text, abstract_text, title)`. For
congress years 2012–2018 all abstract text was paywalled at scrape time, so
`search_text` was **the title alone**. The text is recovered afterwards by
`02b_backfill_abstract_text.R` and
`scripts/backfill_sciencedirect_snippets.R`, which patch `abstract_text` **and
nothing else**. The predictors are never recomputed, and the structured section
columns (`abstract_objective`, `abstract_measurements`, `abstract_conclusion`, …)
are never filled at all.

The result is a step change at 2018/2019 in every text-derived variable:

| Variable | 2012–2018 | 2019–2023 |
|---|---:|---:|
| `has_numeric_results` TRUE | **0.0%** in all seven years | 46.9 – 88.9% |
| `is_us_based` TRUE | 31.2 – 44.8% | 96.9 – 100% |
| `is_academic` TRUE | 0.0 – 4.2% | 22.4 – 46.7% |
| `sample_size` present | 4.2 – 12.9% | 65.6 – 77.1% |
| `study_design == "other"` | 78.9 – 86.6% | 8.9 – 53.1% |
| `has_irb_statement` TRUE | 0.0% | 0.0 – 5.0% |
| `has_trial_registration` TRUE | 0.0% | 1.0 – 3.3% |
| `abstract_word_count` | **0 in every row** | 237 – 282 |

The outcome varies across the same boundary (5.6–27.4% in 2012–2018 versus
13.8–33.3% in 2019–2023), and **congress year is in neither model**. Every
coefficient in the Cox and logistic models is therefore confounded by congress
year through measurement, not only through follow-up time. `is_us_based`
(HR 1.71, p = 0.019) and `is_academic` are the most exposed; `is_rct` less so,
because randomisation is usually stated in the title.

**Detection.** Cross-tabulate every derived flag by `congress_year` and look for
a discontinuity that coincides with the text-availability boundary. A flag that
is exactly 0.0% for seven consecutive years is definitional, not empirical.

**Fix applied.** `R/02d_rederive_predictors.R` works the predictors out after the text has
arrived. What remains concerns 2017 and 2018, which have no text at all. A model that
allows for the congress year gives the same answer for randomized trials (appendix A31).

---

## F4 🟠 ~~Two subgroup tables condition on the outcome~~ — **FIXED 2026-09-03**

**Failure.** `practice_type` and `subspecialty` are parsed from the *matched
publication's* affiliation, so they exist almost only for published abstracts
(145 of 178 published versus 21 of 873 unpublished have a `practice_type`).
`output/aim1_by_practice_type.csv` and `output/aim1_by_subspecialty.csv`
therefore report ~90–100% "publication rates" in every stratum, and
`figure4_subgroup_rates.png` plots them beside genuinely outcome-independent
strata.

**Detection.** For any stratifying variable, tabulate presence against the
outcome. A variable present for 81% of the published and 2% of the unpublished
cannot support a rate.

**Fix applied.** `subgroup_rate()` in `R/06_analyze_results.R` computes the
availability of the stratifier separately among the published and the
unpublished, attaches both to every row of the output, sets an
`outcome_conditional_stratifier` flag when the ratio exceeds 3, and warns at run
time. `aim1_by_practice_type.csv` now carries
`availability_among_published = 81.5` against
`availability_among_unpublished = 2.4`, so the artefact is unmissable in the
file itself. The rate is still emitted, because it is the correct conditional
quantity and the manuscript reads these files.

**Still outstanding.** `figure4_subgroup_rates.png` still plots these panels
beside outcome-independent strata. Whether to drop them is a presentation
decision for the author.

---

## F17 🟠 One publication credited to two abstracts — **surfaced 2026-09-03, narrowed 2026-09-05**

**Failure.** Two PMIDs are each credited to two abstracts counted as published,
so four of the 179 numerator rows rest on two publications: the numerator covers
177 distinct papers, not 179. Found by
`tests/testthat/test-cycle06_scoring_composite.R`.

| PMID | abstracts | what it is |
|---|---|---|
| 32604198 | `AAGL2019_036`, `AAGL2019_081` | Two companion systematic reviews of occult uterine malignancy presented at the same congress, both reviewer-confirmed to one paper. Plausibly a genuine merge. |
| 39490893 | `AAGL2022_081`, `AAGL2023_027` | `AAGL2022_081` is about intrauterine anaesthesia and is matched to a paper on retained products of conception, which `AAGL2023_027` matches exactly. It looks like a reviewer error on a `possible` candidate. |

**A third case resolved itself.** 38906210 was credited to both `AAGL2021_030`
and `AAGL2023_023`. When the PI ruled that a reviewer `no_match` supersedes a
machine `definite`, `AAGL2021_030` left the numerator and the PMID is now
credited to `AAGL2023_023` alone. That case is no longer a sharing conflict, and
the branch-order asymmetry it demonstrated is fixed rather than outstanding.

**Detection.** `R/06_analyze_results.R` computes `final_pmid_shared` for every
published abstract whose credited publication is also credited to another, warns
at run time, and writes the evidence to
`output/shared_publication_matches.csv`.

**Why the numerator is not deduplicated.** The publication rate is a
per-abstract quantity, and two abstracts from one group can legitimately resolve
to one paper — companion analyses merged before submission. Cochrane MR000005
counts these per abstract. Deciding which abstract owns each PMID is
adjudication, not code, so 179 stands and the flag makes the exposure visible.

**Not to be confused with the AUTO prefills.** Four abstracts carry
`classification == "definite"` alongside `manual_decision == "no_match"`, and
three of them are still counted published. Those three
(`AAGL2013_050`, `AAGL2014_053`, `AAGL2015_029`) have no human review row at
all: the `no_match` is an `AUTO` prefill written by the algorithm, not a
reviewer's verdict, so the human-precedence rule does not reach them. Only
`AAGL2021_030` carried named reviewers, and only it flipped. A machine's own
prefill is not a human disagreement, and reading all four as reviewer overrides
overstates the disagreement rate by a factor of four.

---

## F5 🟠 A failed API call is indistinguishable from a genuine zero result — **latent, may already have occurred**

**Failure.** `rate_limited_search()` catches every error, warns, and returns
`NULL`; `search_abstract()` treats `NULL` exactly like
an empty hit list; `03_search_pubmed.R` records `n_results = 0` and marks the
abstract complete in the checkpoint. No retry, no error column, no way to tell
afterwards. `search_semantic_scholar()` retries once on HTTP 429 and then gives
up silently. A transient NCBI outage during a run leaves permanently
under-searched abstracts that the checkpoint will never revisit.

**Detection.** None available retrospectively. Prospectively: an abstract with
zero candidates from *every* strategy including `author_broad` is suspicious —
`author_broad` yields hits for 93% of abstracts.

**Prevention.** Return a sentinel distinct from an empty result, record a
per-strategy status column, retry with exponential backoff, and do not mark an
abstract complete unless every strategy returned a definite status.

---

## F6 🟠 Checkpoints resume but never invalidate — **has occurred**

**Failure.** Each search script skips any `abstract_id` in `completed_ids`.
Editing a search strategy does not invalidate the checkpoint, so the edited
strategy never runs for an already-completed abstract. The April 2026 matching
corrections only took effect because the 35 MB
`pubmed_search_checkpoint.rds` was deleted by hand.

**Detection.** Compare the checkpoint's modification time against
`R/utils_pubmed.R` and `R/02_clean_abstracts.R`. A checkpoint older than the
code that builds the queries is stale.

**Prevention.** Store a hash of the strategy-generating code in the checkpoint
and drop `completed_ids` when it changes.

---

## F7 🟠 Search-stage short-circuits skip silently — **has occurred**

**Failure.** `R/01b_parse_web.R` skips the scrape entirely whenever the
existing CSV has ≥ 80 rows per configured congress. The scrape has not run since
2026-04-19 and will not run again while that file exists — which is how F1
persists. Likewise `00_run_all.R` runs the PDF fallback only if
`abstracts_parsed.csv` is missing, and `01c_compare_sources.R` runs only if a
file that has never existed is present.

**Detection.** The run log says "skipping scrape". Nothing downstream flags it.

**Prevention.** Make the short-circuit opt-in
(`SKIP_SCRAPE=1`) rather than automatic, and print the per-congress item counts
it is trusting.

---

## F8 🔴 ~~`00_run_all.R` never runs the demographics merge~~ — **FIXED 2026-09-03**

**Failure.** `R/10e_merge_demographics.R` is not sourced by `00_run_all.R`, and
neither are `10b`, `10d`, `10f`, `10g` or `run_demographics.R`. A clean run of
the master pipeline therefore produces an `abstracts_with_matches.csv` with no
`gender_unified`, no `npi_*`, no `state_unified` and no `subspecialty_unified`.
`06_analyze_results.R` selects model terms with
`intersect(candidate_vars, names(km_data))`, so it drops those predictors
**without warning** and fits a smaller model that still writes to
`aim2b_cox_regression.csv` and `aim3_logistic_regression.csv`. The output looks
normal; the specification has silently changed.

`R/run_demographics.R` also wraps each of its twelve steps in `tryCatch()` and
only warns, so a partial merge is equally silent.

**Detection.** Assert the expected model terms after fitting, rather than
selecting them. Compare `names(read_csv("output/abstracts_with_matches.csv"))`
against the documented 86.

**Fix applied.** `00_run_all.R` now sources `10b`, `10d`, `10f`, `10g` and
`10e_merge_demographics.R` as step 5h8, before the fidelity checks. A clean run
of the master pipeline now produces the full demographics block.

**Still outstanding.** The variable screen in `06` leaves out an absent term
without failing, and `run_demographics.R` still wraps each step in `tryCatch()`
and only warns.

---

## F9 🟡 ~~Three copies of the decision logic~~ — **FIXED 2026-09-03**

**Failure.** `07_make_tables.R` and `08_make_figures.R` each re-derive
`final_published` with an inline `case_when`, and their dedup keeps the latest
timestamp per abstract **without** the human-outranks-AUTO rule that
`dedup_decisions_for_analysis()` applies. The Shiny app has a fourth
implementation. They agree today only because the `AUTO` prefill happened before
human review, so timestamp order and precedence order coincide. Re-running
`scripts/prefill_algorithm_decisions.R` after human review would make the tables
and figures disagree with the analysis, silently.

**Detection.** Recompute both and compare — verified equal on all 1,106 rows on
2026-09-03. `tests/testthat/test-docs_drift.R` now asserts this equality.

**Fix applied.** `R/07_make_tables.R` and `R/08_make_figures.R` now source
`R/utils_decisions.R` and call `dedup_decisions_for_analysis()` and
`assign_final_published()`; their inline copies are gone. The Shiny app keeps
its own `dedup_decisions()` because it deduplicates for display per
(abstract, reviewer) rather than for analysis, which is a different operation.
`tests/testthat/test-docs_drift.R` asserts the two agree on every row.

---

## F10 🟡 ~~`05_adjudicate.R` recreates the accumulator~~ — **FIXED 2026-09-03**

**Failure.** `R/05_adjudicate.R` writes `output/abstracts_with_matches.csv`
from scratch with 45 columns. Six pieces of code later add columns to the same
file in place. Re-running step 5 alone — the obvious thing to do after changing
a threshold — destroys every enrichment column and every demographic variable.

**Detection.** Column count. 45 means only step 5 has run; 86 is the complete
set.

**Fix applied.** `R/05_adjudicate.R` now reads any existing
`output/abstracts_with_matches.csv`, and re-joins on `abstract_id` every column
it does not itself produce, reporting how many it carried forward. Re-running
step 5 alone preserved all 41 enrichment columns in test.
`tests/testthat/test-remediation_invariants.R` asserts the enrichment block
survives.

**Still outstanding.** The file remains an accumulator six writers mutate.
Splitting it into a `05` output plus a separate enrichment table would be the
structural fix.

---

## F11 🟠 ~~The Shiny deploy bundle is 135 days stale~~ — **FIXED 2026-09-03 (bundle), live app awaiting a deploy**

**Failure.** `shiny/adjudication_app/bundle/` holds copies of
`abstracts_cleaned.csv`, `match_scores_detailed.rds`, `pubmed_candidates.csv`,
`abstracts_with_matches.csv` and the decision files, dated 2026-04-19. The live
app at `mufflyt.shinyapps.io/aagl-adjudication` is therefore showing reviewers
data from before the denominator fix. Any decision recorded against the deployed
app is made against a superseded classification.

**Detection.** A test in `tests/testthat/test-shiny_app.R` asserts that the bundle is
within 24 hours of the main CSV. It failed with a gap of 135 days.

**Fix applied.** Three changes:

1. The bundle is refreshed and now byte-identical to every source it copies.
   Verified by content hash, not modification time.
2. `deploy.R` gained a **verification step that runs before anything can be
   published** and `stop()`s the script if the bundle is not the data the
   analysis was run on. It checks md5 equality for the five verbatim files, that
   every winning PMID is present in the slimmed candidate pool, and that no
   abstract has fewer candidates in the bundle than were scored. Both failure
   paths were exercised: removing a source file and removing 40 winning
   candidates each abort the deploy with exit code 1.
   Steps 2 and 3 previously only emitted `cli_alert_warning()` and carried on,
   which is how the staleness survived unnoticed.
3. Deployment is now opt-in behind `SHINY_DEPLOY=true`, so refreshing the bundle
   in CI or a test run cannot publish to a live application reviewers are using.

**Verified end to end.** The app was started locally, served HTTP 200, and
rendered all twelve congress years. `tests/testthat/test-shiny_bundle_currency.R`
(48 assertions) drives the real server through `shiny::testServer()` and asserts
that the loaded cohort equals `abstracts_cleaned.csv`, that no abstract is served
fewer candidates than were scored, that every winning PMID is displayable, and
that the candidate-to-score join resolves. The last of those matters: before the
pool was rebuilt the app showed 26 candidates for `AAGL2012_001` where 35 had
been scored.

**CI coverage added 2026-09-04.** `bundle/` is gitignored, so the tests above
skip on a fresh checkout and this failure mode had no CI protection.
`deploy.R` now also writes `shiny/adjudication_app/bundle_manifest.csv`, which
is tracked and records each source's checksum at build time. Three tests compare
it against the current tracked sources and fail with "the deployed app is
serving older data than the analysis", naming the files that moved. Verified
both ways: appending one byte to a source makes them fail, and hiding `bundle/`
leaves them running (9 assertions) while the rest skip.

**Still outstanding — needs the author.** A verified bundle is not a deployed
one. Until `SHINY_DEPLOY=true Rscript shiny/adjudication_app/deploy.R` is run,
reviewers on shinyapps.io continue to see the April data. That is an
outward-facing publish to a shared application and has deliberately not been
done automatically.

---

## F12 🟡 ~~Publication metadata is not refreshed when a reviewer supplies a PMID~~ — **FIXED 2026-09-03**

**Failure.** `final_pmid = coalesce(manual_pmid, best_pmid)`, but `pub_title`,
`pub_journal`, `pub_year` and `months_to_pub` are joined on `best_pmid` in
`05_adjudicate.R`, which runs *before* the decisions are read. Where a reviewer
chose a different PMID (9 of the 178 published), the publication metadata and
`months_to_pub` describe the algorithm's candidate, not the reviewer's.

**Detection.** `sum(final_pmid != best_pmid, na.rm = TRUE)` among published rows
= 9.

**Fix applied.** `R/06_analyze_results.R` re-joins the publication fields on
`final_pmid` after `assign_final_published()` has run, filling them only where
the outcome is TRUE so a rejected candidate's metadata never appears on an
abstract counted unpublished. `scripts/rebuild_candidate_pool.R` was extended to
carry reviewer-supplied `manual_pmid` values so the join can resolve them — six
2018 abstracts had a reviewer PMID the search never returned and consequently no
date at all.

This also surfaced a related point: **seven confirmed publications appeared
before their congress** (four are `excluded` candidates a reviewer confirmed
anyway, one is a `definite` online-first paper two weeks ahead of the 2015
meeting, two are newly resolved 2018 reviewer PMIDs). They belong in the
numerator, because a reviewer ruled they are the abstract's publication, but a
negative interval is not a time to publication. Aim 2 now reports
`n_published`, `n_with_dates`, `n_pre_congress` and `n_undated` and computes the
median on post-congress publications only.

---

## F13 🟡 A missing decisions file changes the headline silently

**Failure.** In `R/06_analyze_results.R`, with no
`output/manual_review_decisions.csv`, `final_published` becomes
`classification == "definite"`, nothing is `NA`, and the reported rate becomes
123/957 = 12.9% on a denominator of 957. Only a `cli` warning distinguishes
this from a normal run, and warnings do not reach the output files.

**Detection.** `aim1_publication_rate.csv` with `pending_review == 0`.

**Prevention.** Write the decision-source provenance into
`aim1_publication_rate.csv`, or `stop()` rather than warn.

---

## F14 🟡 Coarse PubMed dates are silently resolved to 1 January

**Failure.** `parse_pubmed_xml()` defaults a missing month and day to `"01"`, so
a record with a year-only `PubDate` is dated 1 January of that year. Combined
with the pre-conference short-circuit in `classify_match()`, a paper published
in, say, November 2017 but carrying only `2017` is dated 2017-01-01, falls before
the 2017-11-12 congress, and is classified `excluded` — counted unpublished.
Technical appendix A13.6 identifies at least two such cases among the 39
`excluded` abstracts, and notes that 11 of the 39 carry year-only dates.

**Detection.** `pub_month` missing in the candidate XML while `ArticleDate` is
present.

**Prevention.** Prefer `.//ArticleDate` when present, and treat a year-only date
as an interval rather than a point.

---

## F15 🟡 ~~Stale generated artefacts that no longer have a producer~~ — **PARTLY FIXED 2026-09-03**

**Fixed.** `result_positivity` was silently missing from `R/05_adjudicate.R`'s
`select()`, which gated off the Aim 5 publication-bias block from 2026-04-17
onward. It is restored, the block runs again, and
`output/aim5_publication_bias.csv` was current: 31.2% of negative-result
abstracts published against 20.2% of positive-result ones (OR 0.56 positive vs
negative), on 415 classifiable abstracts.

**Still outstanding.** `output/search_strategy_efficacy.csv` remains the
pre-correction measurement and will stay stale until the search layer is re-run;
`tests/testthat/test-cycle04_validation_sensitivity.R` holds it visible.
`output/excluded_pre_congress_publications.csv` had no producer until 2026-09-05, when
`scripts/pre_congress_exclusions.R` was written. Three other orphans were closed on 2026-09-04:
`docs/data_inventory.csv`, `docs/data_dictionary.csv` and
`docs/DATA_DICTIONARY.md` now come from `scripts/build_docs_metadata.R`, and the
cohort-truncation evidence behind appendix A14 from
`scripts/audit_cohort_completeness.R`.

---

## F16 🟡 ~~External absolute paths outside the repository~~ — **FIXED 2026-09-03**

`R/10_npi_matching.R` hard-coded two absolute paths outside the repository.
Both now come from `config.yml: external_data` and are overridable with
`ABOG_NPI_PATH` and `NPPES_DUCKDB_PATH`.

Three further problems surfaced while fixing this, and the earlier audit note
that "neither path exists" was **wrong** — both files exist:

1. The missing-file guard called `invisible(NULL)`, which does **not** stop a
   sourced script. Execution fell straight through to `read_csv()` and the whole
   pipeline aborted at this step. The remainder of the script is now wrapped in
   `if (npi_pool_ok)`.
2. The ABOG `LATEST` symlink has been repointed upstream since the shipped
   `npi_matches.csv` was built. It now targets an ABOG *workforce* export:
   79,400 rows using `first`/`last`/`middle`/`subspecialty_name` instead of
   `first_name`/`last_name`/`middle_name`/`subspecialty`, **no gender column at
   all**, and an NPI on only **411 of 79,400 rows**. The loader now maps the
   renamed columns and names any it cannot find, so an upstream rename degrades
   rather than halting.
3. Running against that export yields 1 NPI and no gender, against 265 NPIs and
   256 genders in the shipped sidecar. The script now **refuses to overwrite a
   richer sidecar with a poorer one**, writing `npi_matches_nogender.csv` and
   explaining why.

**Gender no longer depends on that file (2026-09-04).** The ABOG gender column
was tier 1 of the waterfall, so its disappearance made a quarter of the gender
variable unreproducible. `R/09k_gender_from_nppes.R` now reads registrant-
reported sex from the NPPES registry keyed on the NPI that `10_npi_matching.R`
resolved, and it is the new tier 1; ABOG is tier 2 and still covers the four
abstracts NPPES leaves blank. NPPES resolves 263 of the 265 high-confidence
NPIs and agrees with ABOG on 251 of 252 (99.6%). The remaining ABOG dependency
is for `npi_state` and `npi_subspecialty`, neither of which is a model term.
See [AUTHOR_ENRICHMENT.md](AUTHOR_ENRICHMENT.md) §4.

The NPPES mirror is present at `$NPPES_DUCKDB_PATH` (84 GB); the
configured path lacks the volume suffix macOS assigns when more than one copy of
the drive is mounted, so the taxonomy fallback is skipped with a warning rather
than failing.

---

## F18 🔴 ~~`06` counts two pre-congress papers when the candidate pool is absent~~ — **FIXED 2027-01-01, committed results unaffected**

**Failure.** `R/06_analyze_results.R` dated reviewer-supplied PMIDs from
`data/processed/pubmed_candidates.csv`, which is gitignored. On a clean clone the
look-up returned nothing, 18 published abstracts lost their dates, and the
pre-congress rule, which reads a missing date as "not early", could not exclude
AAGL2018_002 and AAGL2018_019. The run finished normally and reported 172 of 1,051
(16.4%).

**Detection.** Compare `n_with_dates` with `n_published` in
`output/aim2_time_to_pub.csv`. They are equal (170) in a correct run and read 154
and 172 without the pool. `scripts/completion_report.R` says which case applies.

**Prevention.** The details of every linked paper are in
`data/saved_inputs/linked_papers.csv`, and `06` stops when a credited paper has no
date. `reproduce.R` rebuilds all results from a clean checkout on every push. See
appendix A32.

---

## F19 🟠 The 2022 congress is dated 25 days early — **has occurred, unfixed**

**Failure.** `config.yml` has 2022-11-06 and the meeting opened on 2022-12-01.
Every 2022 interval is about 0.8 months too long. No abstract changes outcome. The
overall median stays at 13.6 months, and the lower quartile would move from 5.7
to 5.0.

**Detection.** `tests/testthat/test-congress_dates.R` compares the configured
dates with the meetings checked against a source, so far 2022 and 2023. The
failing assertion is registered in `tests/expected_failures.yaml`.

**Prevention.** Check the other ten dates, correct the configuration once, and
re-run the analysis. See appendix A28.

---

## F20 🔴 The supplementary searches found papers that the merge then discarded — **code FIXED 2026-12-31, committed results not yet re-run**

**Failure.** `R/03b_search_crossref.R` dropped candidates in two ways before
anything scored them:

1. **By volume.** Any JMIG paper sharing a volume and year with a congress
   supplement was treated as the supplement. The volumes cover 2012 to 2023, so
   that is every regular JMIG paper of those years. The same rule sat in
   `search_openalex()`, `search_europmc()` and `search_semantic_scholar()`.
2. **By PMID alone.** A paper was skipped when it was already a candidate for a
   *different* abstract, so it was never offered to the abstract it belongs to.

**Size.** Reviewers have linked papers to 32 abstracts that the pipeline left
unmatched. For 27 of them the paper was already in a saved search file: 17 were
lost to the first rule and 10 to the second. None of the 27 is in
`output/candidate_pool_index.csv`. The direction is downward, towards too few
publications.

**A second gap, found while fixing the first.** `is_supplement_article()` looked
for the text `suppl`, but PubMed writes the 2015 supplement as issue `6S`.
Without the old over-broad rule those records would have entered the pool as
perfect matches to themselves, so the function now recognises both forms.

**Detection.** `tests/testthat/test-candidate_merge.R`, with the 27 pairs kept in
`tests/testthat/fixtures/dropped_publications_hall_of_shame.csv`.

**Prevention.** One merge function, `merge_candidate_source()`, compares pairs of
abstract and PMID, applies the one supplement rule, and warns when PubMed does
not return a paper.

**Still to do.** Re-run `03b`, `04` and the later stages, and have new candidates
reviewed. Until then the committed figures carry the loss.

---

## F21 🔴 ~~The PubMed date filter keeps the letters and drops the papers~~ — **FIXED 2027-01-01, committed results unaffected**

**Failure.** `build_date_filter()` ended in `AND NOT ("Letter"[PT] OR ...)`.
PubMed's operator is `NOT`. When it follows `AND`, PubMed ignores it and reports
`NOT` among the ignored words, so the query asked for letters, comments,
editorials and errata only. All six strategies carry the filter.

**Size.** On 2026-12-31, `myomectomy[TI] AND 2019[PDAT]` returned 122 records.
With `NOT "Letter"[PT]` it returned 112, and with `AND NOT "Letter"[PT]` the 10
letters. A new run of `R/03_search_pubmed.R` would have lost nearly every PubMed
candidate.

**Committed results.** The committed pool was not searched this way. In a sample
of 14 abstracts, the pool holds ordinary papers by the first author for 13, and
the last has none in PubMed. The search has not been re-run.

**Correction.** The clause is now joined with `NOT`. Checked against PubMed on
2027-01-01: for one author search, 187 records without the clause, 183 with it,
and the 4 left out are the letters, comments, editorials and errata.

**Detection.** `test-cycle17_search_layer.R` now asserts the exact clause, and
that all six queries end in it. The older check only looked for the names of the
publication types, which the faulty clause also had. The fault was found by
running the documentation examples.

**Left as it is.** `"Retraction of Publication"[PT]` matches nothing in PubMed
today. The type is now called `Retraction Notice`, so retraction notices are not
left out.

---

## F22 🟡 US hospitals named after other countries count as foreign — **has occurred, unfixed**

**Failure.** `R/02d_rederive_predictors.R` calls an abstract US-based when a US
state appears and no other country does. "Israel" is found in "Beth Israel",
"Lebanon" in "Bronx Lebanon", and "Mexico" in "New Mexico".
`is_us_affiliation()` in `R/utils_states.R` shares the fault, but nothing calls
it.

**Size.** 14 abstracts have only US affiliations and `is_us_based` FALSE: 12 name
Beth Israel, one Bronx Lebanon and one New Mexico. At least one more, AAGL2012_088 from
Pittsburgh, is missed because the state is misspelled in the program. The committed split is 525
TRUE, 418 FALSE and 14 missing. The covariate is stratified in the Cox model. The
publication rate does not use it. The chance of a paper is not clearly different for US
abstracts (3.6 points lower, p = 0.20), and correcting the 14 does not change that: the
difference would be 3.7 points, p = 0.18.

**Detection.** None.

**Prevention.** Remove those names before looking for a country, then re-run
`02d` and the models.

---

## F23 🟡 The unused sheet clean-up could damage the decision log — **latent, never run from the code**

**Failure.** `gs_dedup_sheet()` in `shiny/adjudication_app/app.R` is meant to
leave one row per abstract and reviewer in the Google Sheet. It clears columns A
to Z and writes the remaining rows back. The sheet can hold more columns than
that: the committed export has 56. Cells from column AA onward would stay where
they are, beside rows they do not belong to. The rows it writes back hold only
the 24 columns the app knows, so the rest would be lost for good.

**Detection.** None. Nothing calls the function today.

**Prevention.** Do not call it. Remove duplicates when reading, as
`dedup_decisions_for_analysis()` does, and leave the log as it is.

---

## F24 🟠 A source that answers nothing looks like a source that finds nothing — **has occurred, abstracts searched again**

**Failure.** `data/processed/openalex_candidates.csv` has no paper for any of the 96
abstracts of 2016 or the 52 of 2020, and only for 12 of the 52 of 2019. In the other
years OpenAlex offered papers for 747 of 757. The search of April 2026 took refused
requests for empty answers and recorded those abstracts as done.

**Size.** OpenAlex found the paper of 55 of the 179 published abstracts. Papers of those three
years that only OpenAlex would have found were missed. `search_openalex_by_author()` has
covered all abstracts since 2026-12-31, and what it found waits for rulings.

**Detection.** Count the abstracts with a candidate by congress year and source. No
test does this. `output/figures/publication_sources.png` says so beside OpenAlex.

**Prevention.** The author search stops on a refused request (F20). The three older
supplementary searches still record a failure as an empty answer.

---

## F25 🟡 ~~A paper without a year in the first row stopped the analysis~~ — **FIXED 2027-01-01, never reached a result**

**Failure.** `as.Date()` guesses the date format from the first value. `05` and `06`
gave it "NA-01-01" when the first paper had no year, and stopped. Whether that
happened depended on the order of the rows.

**Prevention.** `publication_date()` in `R/utils_saved_inputs.R` names the format.
The case is a fixture in `tests/testthat/test-saved_inputs.R`.

---

## F26 🟠 The gold standard is a computer's list, and it misses papers — **has occurred, unfixed**

**Failure.** `scripts/build_gold_standard.R` looked up 50 abstracts in PubMed and called
an abstract published when a paper's title was at least half the same. Nothing in the
repository shows that a person checked the list afterwards. Until 2027-01-01 the manuscript
called it "manually curated" and "manually verified". It no longer uses the list. The list misses papers that changed their
title or that its searches did not return.

**Size.** The list says "no paper" for 10 abstracts of the study with the class `definite`. All 10
have a credited paper, 3 of them with the very same title, and a reviewer confirmed 7.
They are counted as errors of the algorithm in `output/validation_metrics.csv`, which
gives a positive predictive value of 0.48 and a specificity of 0.64. Both are too low.
The sensitivity of 1.00 is measured against the same incomplete list, so it says little.

**Detection.** Compare `data/validation/gold_standard.csv` with the decision log.

**Prevention.** Have a person look up the 50 abstracts without seeing the algorithm's
answer, then run `R/validation_gold_standard.R` again. Until then, don't quote these
measures.

---

## F27 🔴 Two reviewers marked 149 cohort abstracts as videos — **fixed 2027-01-01 for what people have seen**

**Failure.** Videos were left out of the study by the section heading in ScienceDirect's
list. For 2012 to 2021 every captured item stands under an oral heading. But two
reviewers each wrote "video" beside 149 of these abstracts and chose "Skip / Unsure" for
all but one: 5 of 2018, 44 of 2019, 43 of 2020 and 57 of 2021. Nothing read the notes, so the
abstracts stayed in.

**Size.** 8 of the 149 counted as published, 110 as not published, and 31 had no outcome.
With them the rate was 170 of 1,051, 16.2%. Without them it was 162 of 933, **17.4%** (95% CI
15.1 to 19.9), before the 17 rulings of appendix A27 were entered.

**What was done.** On 2027-01-01 the principal investigator ruled that they are left out.
`data/saved_inputs/video_presentations.csv` names them, `exclude_videos()` in
`R/utils_videos.R` removes them in `R/02_clean_abstracts.R`, and everything after it was run
again. The results with the videos are kept in `docs/results_with_videos/`, and
[RESULTS.md](RESULTS.md#what-leaving-out-the-videos-changed) says what changed.

**What is still open.** Of the 572 abstracts of 2012 to 2017, a person has decided on 9. Any
videos of those years would not have been noticed, and the title of AAGL2012_063 suggests
one. The notes of the two reviewers agree word for word, so the 149 rest on one look.

**Detection.** `tests/testthat/test-video_exclusion.R` compares the list with the notes in
the decision log, and fails when a marked abstract is in a result.

**Prevention.** Look through 2012 to 2017. A button "This is a video" in the app would record
it properly.
