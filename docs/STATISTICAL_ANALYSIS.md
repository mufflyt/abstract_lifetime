# Statistical Analysis

Which models were fitted, on which abstracts, and what they gave. The formulas are read
from the fitted models in `data/processed/*.rds`, so they are what really ran. For the
findings in plain words, see [RESULTS.md](RESULTS.md).

| Question | Method | Script |
|---|---|---|
| [1. How many abstracts are published?](#aim-1--publication-proportion) | proportion with a Wilson interval | `R/06_analyze_results.R` |
| [2. How long does it take?](#aim-2--time-to-publication) | Kaplan-Meier curve, Cox model | same |
| [3. Which abstracts are published?](#aim-3--predictors-of-publication-logistic-regression) | logistic regression, chances from it, a level per congress, a curve for team size, the senior author's experience | same, `R/06e_publication_models.R` and `R/06g_senior_author.R` |
| [4. Which searches find the papers?](#aim-4--search-strategy-performance) | counts, UpSet chart | `R/06_analyze_results.R`, `R/06f_publication_sources.R` |
| [5. Are positive results published more?](#aim-5--publication-bias-by-result-direction) | rates by direction of the result | `R/06_analyze_results.R` |
| [Would other samples say the same?](#model-stability) | bootstrap, leaving out one congress at a time | `R/06d_model_stability.R` |
| [What is missing, and does it matter?](#missing-data) | counts, Little's test, unresolved against evaluated | `R/06b_missingness.R` |

All models are fitted on `output/abstracts_with_matches.csv` joined to
`output/manual_review_decisions.csv`; the joined frame is exported unchanged as
`output/final_analytical_dataset.csv` **before** any analysis.

---

## 0. Common definitions

| Term | Value |
|---|---|
| **Cohort** | 957 oral presentations. Videos are left out since 2027-01-01 ([COHORT_ASSEMBLY.md](COHORT_ASSEMBLY.md)) |
| **Denominator (evaluated)** | 933 = cohort − 24 with `final_published == NA` |
| **Outcome** | `final_published`, see [OUTCOME_DEFINITION.md](OUTCOME_DEFINITION.md) |
| **Origin date** | `conference_date_for(congress_year, cfg)` — the congress start date in `config.yml` (2012-11-06 … 2023-11-07) |
| **Administrative censoring date** | `cfg$pubmed$date_end` = **2026-04-01**, the end of the PubMed search window |
| **Time scale** | months, days ÷ 30.44 |
| **Missing-data handling** | complete-case throughout. No imputation anywhere in the pipeline. Missingness is now *reported* rather than only stated — see the section below. |
| **Seed** | 42, set inside the one analysis step that draws at random, the bootstrap of `R/06d_model_stability.R`. |

---

## Aim 1 — Publication proportion

**Estimand.** The proportion of AAGL oral presentations, 2012–2023, that reached
full peer-reviewed publication by 2026-04-01, among presentations whose
publication status could be determined.

**Population.** The 933 abstracts with a non-`NA` `final_published`.

**Numerator.** `sum(results$final_published, na.rm = TRUE)` = **179**.
**Denominator.** `n_evaluated <- n_total - n_pending` = 957 − 24 = **933**.

**Point estimate.** 179 / 933 = **19.19%**, reported as **19.2%**.

**Interval.** `prop.test(179, 933, correct = FALSE)` — the **Wilson score
interval without continuity correction**, not an exact binomial interval.
**95% CI 16.8% – 21.8%.**

Seventeen of the 179 are rulings of the PI of 2026-12-25, entered on 2027-01-01. Before
them the rate was 162 / 933 = 17.4% (15.1–19.9). See appendix A27.

The first analysis still counted 149 videos and gave 170 / 1,051 = 16.2%. It is saved in
[results_with_videos](results_with_videos/comparison.csv), and
[RESULTS.md](RESULTS.md#what-leaving-out-the-videos-changed) says what changed.

**The 24 excluded from the denominator** are all `probable` or `possible`, and nobody has
reviewed them. Removing them is an available-case analysis that assumes they
are missing at random with respect to publication. Bounding: 179/957 = 18.7%
if all were unpublished, 203/957 = 21.2% if all were published.

**Stratified outputs** (all restricted to `!is.na(final_published)`):
`aim1_by_congress_year.csv`, `aim1_by_practice_type.csv`,
`aim1_by_subspecialty.csv`. `aim1_by_pub_type.csv` counts publication types
among the published only. Each is written only if the stratifying column exists
in the input — if `10e_merge_demographics.R` has not run, the practice-type and
subspecialty files are silently not produced.

---

## Aim 2 — Time to publication

**Estimand.** Time from congress presentation to full publication.

**Origin.** Congress start date.
**Event date.** First day of the matched publication's PubMed issue month
(see [MATCHING_ALGORITHM.md](MATCHING_ALGORITHM.md) §5).
**Event time.** `months_to_pub`.
**Censoring date.** 2026-04-01; `censor_time = (2026-04-01 − congress_date)/30.44`,
which ranges from 28.9 months (2023) to 160.9 months (2012).

### Descriptive statistics (`output/aim2_time_to_pub.csv`)

Computed on `published |> filter(!is.na(months_to_pub))` — an unweighted
empirical median, **not** a Kaplan–Meier median:

| metric | value |
|---|---:|
| n_published | 179 |
| n_with_dates | **179** |
| n_pre_congress | 0 |
| n_undated | 0 |
| median_months | **13.6** |
| q1_months | 5.7 |
| q3_months | 21.8 |
| mean_months | 16.5 |
| min_months | 0.5 |
| max_months | 149.8 |

**All 179 published abstracts carry a publication date** (104 of 178 did until
2026-09-03, when `scripts/rebuild_candidate_pool.R` repaired the candidate pool
— [FAILURE_MODES.md](FAILURE_MODES.md) F2 — and `06` began re-joining on
`final_pmid` rather than `best_pmid`, F12). The dates are in git, in
`data/saved_inputs/linked_papers.csv`, and the analysis stops when one is missing.

`n_pre_congress` is zero by construction. Since 2026-09-05 an abstract whose
paper precedes its congress is counted as unpublished, so no negative interval
can reach this summary. The four counts above partition the published set
exactly, which `tests/testthat/test-remediation_invariants.R` asserts.

The 2022 congress is dated 25 days early in `config.yml`, which makes that year's
intervals about 0.8 months too long. See appendix A28.

### Kaplan–Meier

```r
km_data <- results |>
  filter(!is.na(final_published)) |>
  mutate(
    censor_time = (as.Date("2026/04/01") - conference_date_for(congress_year)) / 30.44,
    time = case_when(
      final_published & !is.na(months_to_pub) ~ months_to_pub,   # event
      !final_published                        ~ censor_time,      # censored
      TRUE                                    ~ NA_real_          # dropped
    ),
    event = as.integer(final_published)
  ) |>
  filter(!is.na(time), time > 0)

km_fit <- survfit(Surv(time, event) ~ 1, data = km_data)
```

**Fitted object**: n = **933**, events = **179**.

Right censoring is necessary because the congresses have unequal follow-up: a
2023 abstract has had 28.9 months to publish and a 2012 abstract 160.9. Treating
"not yet published" as "will never publish" would confound the publication rate
with congress recency, which is exactly the artefact visible in the crude rate
by year.

**The exclusion that used to matter no longer bites.** The code drops published
abstracts with no event time rather than censoring them, on the grounds that they
are known events. That removed 74 of 178 events until the candidate pool was
repaired; it now removes none. `filter(time > 0)` removes none either, because
pre-congress papers are no longer counted as published.

`survfit` uses the Kaplan–Meier product-limit estimator with the default
`conf.type = "log"`.

### Cox proportional hazards

Variables are selected **automatically at run time**, by `screen_model_vars()`, from the
candidate set

```
is_rct, log_sample_size, is_academic, is_us_based, session_type,
n_authors, gender_unified, practice_type, is_multicenter, has_funding
```

keeping only those that (a) exist as a column in `km_data`, (b) have < 50%
missing, and (c) have ≥ 2 distinct non-missing values. The model is fitted only
if ≥ 2 variables survive and ≥ 30 complete cases remain.

**This is a data-dependent specification**, and since 2026-09-04 it is at least
a *recorded* one. `screen_model_vars()` in `R/06_analyze_results.R` applies one
rule to both models and writes every decision to
`output/model_variable_screen.csv`, so the specification can be reconstructed
from the outputs alone rather than inferred from the code plus the data.

Three criteria, in order: more than 50% missing; fewer than 2 distinct values;
**near-zero variance** (the conventional rule — frequency ratio of the most to
second-most common value above 19, and distinct values below 10% of rows).
A candidate that does not exist in the model frame is recorded as `absent`
rather than silently removed.

| model | variable | kept | reason |
|---|---|---|---|
| cox | `is_rct`, `is_academic`, `is_us_based`, `n_authors`, `gender_unified`, `is_multicenter` | ✅ | kept |
| cox | `log_sample_size` | ❌ | **absent from the model frame** — listed as a Cox candidate but only ever created inside the Aim 3 block, so it has never entered the Cox model |
| cox | `session_type` | ❌ | fewer than 2 distinct values |
| cox | `practice_type` | ❌ | 83.0% missing |
| cox | `has_funding` | ❌ | **near-zero variance** |
| logistic | `n_authors`, `gender_unified`, `is_multicenter` | ✅ | kept |
| logistic | `session_type`, `practice_type` (83.0%), `subspecialty` (84.1%), `has_funding` | ❌ | as above |

The near-zero-variance criterion is new and it changed both models:
`has_funding` is TRUE for 7 of the 933 evaluated abstracts, a frequency ratio of
about 132:1, and is now excluded by rule rather than reported with an interval
spanning an order of magnitude. Every other coefficient moved by less than 0.03
(Cox `is_rct` 2.205 → 2.227; logistic `is_rct` 2.552 → 2.563).

> **Historical, 2026-09-04.** The two paragraphs above record what the
> near-zero-variance screen did on the day it was introduced. The coefficients
> quoted are the values of that moment, not the current fit — every model term
> moved again on 2026-09-05 when the author-gender waterfall was corrected. The
> current numbers are in the results table below.

**One consequence to note.** The Cox proportional-hazards global test moved from
p = 0.056 to **p = 0.043** when the term was dropped, so the assumption became
formally violated at α = 0.05. That was an open question until 2026-09-04 and
is now resolved: the violation is confined to `n_authors` and is modelled
explicitly. See *Proportional hazards* below.

**The formula that actually ran** (read back from
`data/processed/cox_model.rds`):

```r
Surv(time, event) ~ is_rct + is_academic + is_us_based + n_authors +
                    gender_unified + is_multicenter
```

`has_funding` is no longer a term: the near-zero-variance screen above removes
it before the formula is built. (This document listed it here until 2026-09-04,
which contradicted the screen table two sections up. The formula shown is now
the one read back from `data/processed/cox_model.rds`.)

`cox_data <- km_data |> drop_na(all_of(cox_formula_parts))` → **n = 901,
events = 179**. Reference categories are the `FALSE` level for each logical and
`female` for `gender_unified` (alphabetical, R default). `n_authors` enters as a
continuous count of **all** authors. The ScienceDirect listing cuts a list at
five names, so `use_full_author_counts()` takes the count from OpenAlex for
316 of the 317 lists it cut (appendix A30).

Results, `output/aim2b_cox_regression.csv`, exponentiated with profile-likelihood
confidence intervals from `broom::tidy(exponentiate = TRUE, conf.int = TRUE)`:

| term | HR | 95% CI | p |
|---|---:|---|---:|
| `is_rctTRUE` | 1.962 | 1.339 – 2.874 | 0.001 |
| `is_academicTRUE` | 1.239 | 0.888 – 1.727 | 0.207 |
| `is_us_basedTRUE` | 0.850 | 0.626 – 1.155 | 0.300 |
| `n_authors` | 1.052 | 0.995 – 1.112 | 0.076 |
| `gender_unifiedmale` | 0.666 | 0.490 – 0.905 | 0.009 |
| `is_multicenterTRUE`&nbsp;† | 1.348 | 0.805 – 2.255 | 0.256 |

† `is_multicenter` records whether the abstract *describes* the study as
multicentre, not a verified design fact. It is TRUE for 65 of 957, while
555 abstracts name more than one affiliation; the two agree where the text is
explicit and diverge where it is silent. Retained as the design claim by PI
decision on 2026-09-05 rather than redefined as affiliation count, which
would measure collaboration breadth. It under-counts, and it is unavailable
for 2017-2018 where no abstract text survives. See appendix A22.

`gender_unified` fell below 0.05 when the videos were left out (it was at 0.066). So did
`is_us_based` (0.031), which the 17 rulings then took back to 0.300. The
[stability checks](#model-stability) say how far each can be trusted.

Until January 2027 `n_authors` stood at HR 1.218 (p = 0.006). That estimate used
lists cut at five names, and it does not hold with the full counts.

The `n_authors` row is a hazard ratio **averaged over follow-up** and should not
be quoted on its own; that term violates proportional hazards and the effect it
summarises is not constant. The time-specific estimates are below.

`is_academic` was reported at HR 0.62 (p = 0.007) between 2026-09-03 and
2026-09-05. That was an artefact of reading academic status from abstract text,
and it disappeared once affiliations were used (appendix A21).

### Proportional hazards

**Resolved 2026-09-04.** This was an open methodological decision, recorded as a
preserved failing test, from 2026-09-03 until the diagnosis below was run.

The global Schoenfeld test is significant (`cox.zph`, global χ² = 12.72 on 6 df,
**p = 0.048**), but a global test cannot say which covariate is responsible and
the remedy depends entirely on that answer. `R/06_analyze_results.R` now writes
the per-term tests to `output/cox_ph_terms.csv`:

| term | χ² | df | p |
|---|---:|---:|---:|
| `is_rct` | 1.112 | 1 | 0.292 |
| `is_academic` | 2.788 | 1 | 0.095 |
| **`is_us_based`** | 8.159 | 1 | 0.004 |
| **`n_authors`** | 4.163 | 1 | 0.041 |
| `gender_unified` | 0.100 | 1 | 0.751 |
| `is_multicenter` | 0.022 | 1 | 0.883 |
| GLOBAL | 12.718 | 6 | 0.048 |

Two terms violate: `n_authors` and `is_us_based`. The Schoenfeld residuals for
`n_authors` correlate positively with time (Spearman ρ = +0.16): the effect of
team size *grows* over follow-up rather than being constant.

**What was chosen, and why.** Three responses were available and all three were
fitted before choosing.

| option | global p after | consequence |
|---|---:|---|
| Report the HRs as averages over follow-up | 0.048 (unchanged) | Honest but uninformative — it names the problem without measuring it, and leaves `n_authors` = 1.052 to be read as a constant anyway |
| Stratify on both violators (production model since 2026-09-09) | 0.613 | Restores the assumption, and gives up the estimate for both stratified terms |
| **Time-varying coefficient** (reported beside it) | — | Keeps the term and estimates its drift. AIC 2368.9 vs 2371.7 for the PH fit |

The AIC of the stratified model (1355.1) cannot be set against the other two. A
stratified model compares each publication only with abstracts in its own stratum,
so its likelihood is on a different scale.

The model is `coxph(..., + tt(n_authors), tt = function(x, t, ...) x * log(t))`,
written to `data/processed/cox_model_timevarying.rds` and
`output/aim2b_cox_regression_timevarying.csv`. The log-time form was chosen
because it is the transform the Schoenfeld residuals are plotted against by
default in `cox.zph`, so the remedy tests the same alternative the diagnostic
raised, rather than a different one chosen after the fact.

**What the constant hazard ratio was hiding**
(`output/cox_time_varying_hr.csv`, HR per additional author):

| follow-up | HR | 95% CI |
|---:|---:|---|
| 3 months | 0.932 | 0.839 – 1.036 |
| 6 months | 0.981 | 0.909 – 1.059 |
| 12 months | 1.033 | 0.974 – 1.095 |
| 24 months | 1.087 | 1.019 – 1.159 |
| 36 months | 1.120 | 1.036 – 1.209 |
| 48 months | 1.144 | 1.047 – 1.250 |

Team size has **no detectable effect in the first year** and a small one from
about two years on: 9% per additional author at 24 months, 14% at 48. The
interaction term is significant (p = 0.010). The abstracts of larger teams are not
published sooner, but a few more of them are still becoming papers later. Read it
as a small, late association and not as a main finding: averaged over the whole
follow-up there is no clear effect.

**The production model.** `output/aim2b_cox_regression_stratified.csv` stratifies
on both violators, which restores the assumption (global p = 0.602) and lets the
other four hazard ratios be read as constants. They barely move from the original
fit, and this is the model the manuscript quotes:

| term | original | production | time-varying |
|---|---:|---:|---:|
| `is_rctTRUE` | 1.932 | 1.934 | 1.953 |
| `is_academicTRUE` | 1.230 | 1.191 | 1.241 |
| `is_us_basedTRUE` | 0.702 | stratified | 0.703 |
| `gender_unifiedmale` | 0.710 | 0.686 | 0.715 |
| `is_multicenterTRUE` | 1.273 | 1.143 | 1.263 |

So the reported covariate effects do not depend on how `n_authors` is handled.
`tests/testthat/test-pipeline_semantics.R` asserts this as a contract: any
non-violating hazard ratio that moved by more than 15% under stratification, or
changed direction, fails the suite.

**What the cut lists had done.** Until January 2027 `n_authors` stopped at five,
and 499 of the 1,018 abstracts then in the model frame (49.0%) sat there. This page
said that the cut pulled the effect toward zero. The full counts show the
opposite: with five, six and fifteen authors all recorded as five, the model read
the gap between small teams and all the others as a steady gain per author. The
publication rate does rise from small teams, and then it levels off:

| authors | abstracts | published |
|---|---:|---:|
| 1 to 3 | 314 | 36 (11.5%) |
| 4 or 5 | 307 | 64 (20.8%) |
| 6 or 7 | 214 | 44 (20.6%) |
| 8 or more | 94 | 18 (19.1%) |

These are raw rates over the 929 evaluated abstracts with an author count, and
the grouping was chosen after seeing the data. They describe the pattern, they do
not test it. Full account in appendix A30.

---

## Aim 3 — Predictors of publication (logistic regression)

**Population.** `results |> filter(!is.na(final_published))`, then
`drop_na()` on the model terms → **n = 901** (reported as `n_obs` in the
output file since 2026-09-03). Thirty-two of the 933 evaluated abstracts leave
through complete-case deletion.

**Outcome.** `published_int = as.integer(final_published)`.

**Specification.** A fixed core (`is_rct + log_sample_size + is_academic +
is_us_based`) plus any of `session_type, n_authors, gender_unified,
practice_type, is_multicenter, has_funding, subspecialty` that pass the same
< 50% missing and ≥ 2 levels screen. **The formula that actually ran** (read
back from `data/processed/logistic_model.rds`):

```r
published_int ~ is_rct + log_sample_size + is_academic + is_us_based +
                n_authors + gender_unified + is_multicenter
```

`family = binomial(link = "logit")`. `log_sample_size = log1p(coalesce(sample_size, 0))`
— **note that a missing sample size is coalesced to 0, not dropped**, so the 356 of
957 abstracts with no extractable sample size contribute `log1p(0) = 0` and are pooled with genuine
zero-size studies. That is an implicit and undeclared imputation.

Results, `output/aim3_logistic_regression.csv` (odds ratios, profile-likelihood
CIs):

| term | OR | 95% CI | p |
|---|---:|---|---:|
| `(Intercept)` | 0.206 | 0.121 – 0.345 | <0.001 |
| `is_rctTRUE` | 2.373 | 1.471 – 3.784 | <0.001 |
| `log_sample_size` | 0.959 | 0.899 – 1.023 | 0.208 |
| `is_academicTRUE` | 1.306 | 0.906 – 1.901 | 0.158 |
| `is_us_basedTRUE` | 0.794 | 0.560 – 1.127 | 0.195 |
| `n_authors` | 1.067 | 0.997 – 1.142 | 0.060 |
| `gender_unifiedmale` | 0.631 | 0.444 – 0.892 | 0.010 |
| `is_multicenterTRUE` | 1.488 | 0.788 – 2.697 | 0.203 |

`gender_unified` is below 0.05 here. Report it with caution:

- The bootstrap keeps it in 73.8% of resamples. `is_rct` is kept in 94.0%.
- It stays below 0.05 whichever congress is left out, and not with a level for each congress.
- Most genders are guessed from a name.
- It depends on who is counted. With the videos in it was at 0.070.

`is_us_based` was below 0.05 for a few hours, after the videos were left out (0.018) and before
the 17 rulings were entered (0.195).

### Three further views of this model

Added in January 2027 by `R/06e_publication_models.R`, with the same predictors.

1. **Chances** (`output/publication_chances.csv`, package `marginaleffects`). Every
   abstract is given each value of a predictor in turn while the rest stays as it
   is, and the predicted chances are averaged. The intervals use the delta method.
2. **Congress year** (`output/congress_year_model.csv`, package `lme4`). A random
   intercept per congress. Its standard deviation is 0.60 on the log-odds scale
   (likelihood-ratio p < 0.001). `is_rctTRUE` has OR 2.75 (1.67–4.53) and
   `n_authors` OR 1.03 (0.96–1.11). `gender_unified` does not stay below 0.05
   (p = 0.057).
3. **Team size as a curve** (`output/author_count_curve.csv`, package `rms`). A
   restricted cubic spline with four knots at the default quantiles. Any
   association: p = 0.024. More than a straight line: p = 0.036. The form was chosen
   after the grouped rates in Aim 2b had been seen.

| group | chance | compared with | chance | difference in points (95% CI) | p |
|---|---:|---|---:|---:|---:|
| randomized trials | 34.0% | all other designs | 18.1% | 15.8 (6.0 to 25.7) | 0.002 |
| male first author | 16.3% | female first author | 23.2% | −7.0 (−12.2 to −1.8) | 0.008 |
| academic center | 21.2% | other institutions | 17.2% | 4.0 (−1.4 to 9.4) | 0.148 |
| United States | 18.3% | other countries | 21.8% | −3.6 (−9.0 to 1.9) | 0.198 |
| multicenter | 26.0% | all other abstracts | 19.4% | 6.7 (−4.5 to 17.8) | 0.240 |

The second row was at 0.068 while the videos were still in. The reasons for caution above
hold here too.

### The senior author's experience

Added on 2027-01-02 by `R/06g_senior_author.R`, after the results were known. It stands
beside the model above and does not change it. The idea is from a study of four societies,
which found more papers when the last author had a higher h-index (Arch Gynecol Obstet
2025;311:723). An h-index of today holds what was written after the congress, even the paper
itself. So this counts the last author's articles and reviews in PubMed from the years
before the congress, as OpenAlex lists them.

The model holds `log2(1 + papers)`, so its odds ratio is for about twice as many papers.
It covers 852 of the 933 evaluated abstracts. Left out are 53 whose senior author's earlier
papers are unknown, and 28 more without the first author's gender (19) or an affiliation (9),
which the main model needs too.

| Check | odds ratio (95% CI) | p | n |
|---|---:|---:|---:|
| All talks | 1.10 (1.02–1.19) | 0.013 | 852 |
| A level for each congress | 1.12 (1.03–1.21) | 0.006 | 852 |
| Only senior authors with earlier papers | 1.08 (0.98–1.20) | 0.14 | 679 |
| Congresses of 2012 to 2017 | 1.15 (1.02–1.30) | 0.023 | 498 |
| Congresses of 2018 to 2023 | 1.05 (0.95–1.16) | 0.35 | 354 |

| Papers before the congress | chance (95% CI) | n |
|---|---:|---:|
| none | 13.8% (8.5–19.1) | 173 |
| 1 to 5 | 13.0% (7.6–18.4) | 154 |
| 6 to 20 | 24.4% (18.7–30.1) | 212 |
| 21 to 60 | 23.0% (16.3–29.6) | 148 |
| more than 60 | 22.5% (15.9–29.0) | 165 |

Three cautions. The last two checks are not clear, and the last one is for the congresses
that people looked through. OpenAlex can split one person into two, so some of the 173
without papers may have had some. And the papers of a prolific author may be easier to find,
because the search uses the last author's name.

The other predictors barely move on the same 852 abstracts: randomized trials 2.31 to 2.37,
academic center 1.23 to 1.17, male first author 0.66 to 0.64
(`output/senior_author_model.csv`).

`broom::tidy(conf.int = TRUE)` is wrapped in `tryCatch`; if the profile
likelihood fails the script silently falls back to point estimates without
intervals. It did not fail here.

---

## Aim 4 — Search-strategy performance

For each PubMed strategy: `n_searched`, `n_with_hits`, `yield_pct` from
`pubmed_strategy_results.csv`; and `n_found_correct` from
`data/saved_inputs/pubmed_search_hits.csv`. The original record of which search found
which paper was lost (F2), so each saved search was repeated on 2027-01-01 and the
paper looked for among the first 100 results, as many as the pipeline kept. For the
four supplementary sources `n_with_hits` is the number of abstracts with any
candidate, and a paper counts as found by its PubMed number or its DOI.

`n_searched` and `n_with_hits` count the abstracts of the cohort only. Until 2027-01-01 the
PubMed rows also held abstracts of an older cohort and exceeded it. CrossRef was asked only about abstracts with
few PubMed results, and OpenAlex failed for 2016, 2020 and most of 2019 (F24), so their
percentages cannot be compared with the others.

`R/06f_publication_sources.R` shows the overlap between the sources as an UpSet chart:
PubMed returned the paper of 133 of the 179, and 46 came from the other sources or from reviewers.

---

## Aim 5 — Publication bias by result direction

`result_positivity` was silently absent from `R/05_adjudicate.R`'s `select()`,
so this block was gated off from 2026-04-17 until 2026-09-03. It now runs.

| result_positivity | n | n_published | rate |
|---|---:|---:|---:|
| negative | 48 | 15 | 31.2% |
| neutral | 93 | 19 | 20.4% |
| positive | 233 | 51 | 21.9% |
| **positive vs negative, OR** | 281 | — | **0.616** |

The direction is the opposite of the classic file-drawer prediction: abstracts
classified as reporting a negative result published at a *higher* rate than
positive ones. Read it with care — `classify_result_positivity()` returns
`unclear` for 572 of the 957 abstracts, so this table covers the 374 others that were evaluated, and
the classifier operates on whatever text is available, which is much less for
the earlier congresses.

---

## Sensitivity analyses

`output/sensitivity_analyses.csv`:

| scenario | denominator | n | n_published | rate |
|---|---|---:|---:|---:|
| Definite only | cohort | 957 | 123 | 12.9% |
| Definite + probable | cohort | 957 | 194 | 20.3% |
| Definite + reviewer-confirmed | evaluated | 933 | 179 | 19.2% |
| Published within 12 months | evaluated with sufficient follow-up | 933 | 78 | 8.4% |
| Published within 24 months | evaluated with sufficient follow-up | 933 | 139 | 14.9% |
| Published within 36 months | evaluated with sufficient follow-up | 873 | 142 | 16.3% |
| Published within 48 months | evaluated with sufficient follow-up | 783 | 119 | 15.2% |

The `denominator` column was added on 2026-09-03: rows 1–2 are decidable without
a reviewer and divide by the cohort, row 3 onward require an adjudicated outcome
and divide by the evaluated set. A reader comparing 12.9% with 19.2% was
otherwise comparing two different populations with nothing in the file to say so.

The follow-up-window rows also moved sharply (12 months 4.1% → 7.1%, 24 months
7.3% → 12.7%) because they counted only publications with a known date and
therefore inherited the 104-of-178 problem. The apparent decline from 36 to 48
months is now much smaller and reflects the shrinking denominator rather than
missing dates.

Two choices have no row of their own. Counting the 24 unresolved abstracts as
unpublished or as published gives 18.7% or 21.2%. And 36 `definite` abstracts count as
published although their decision is `skip`
([ADJUDICATION.md](ADJUDICATION.md#6-from-the-sheet-to-the-analysis)).

---

## Model stability

`R/06d_model_stability.R`. Neither model previously carried any influence,
leave-one-out or stability diagnostic, and `is_academic` was described as
"provisional" on the strength of a judgement rather than a number.

### Bootstrap predictor retention

500 resamples of the logistic model's complete-case frame (n = 901), counting
how often each term is retained at p < 0.05
(`output/model_predictor_stability.csv`):

| predictor | retained | reading |
|---|---:|---|
| `is_rct` | **90.8%** | robust |
| `is_us_based` | 66.6% | unstable |
| `gender_unified` | 53.2% | unstable |
| `is_multicenter` | 23.2% | unstable |
| `log_sample_size` | 22.8% | unstable |
| `is_academic` | 22.8% | unstable |
| `n_authors` | 22.8% | unstable |

**Only the trial design holds up under resampling.** `n_authors` was kept in
88.6% while the lists were cut at five names.

### Leave-one-congress-out

The model refitted twelve times, dropping each congress in turn, for all seven
terms — 84 refits, all converged
(`output/model_leave_one_congress_out.csv`):

| term | ratio range | significant in |
|---|---|---:|
| `is_rctTRUE` | 1.99 – 2.87 | 12 / 12 |
| `is_us_basedTRUE` | 0.56 – 0.82 | 9 / 12 |
| `gender_unifiedmale` | 0.62 – 0.75 | 8 / 12 |
| `log_sample_size` | 0.93 – 0.98 | 1 / 12 |
| `n_authors` | 1.04 – 1.07 | 0 / 12 |
| `is_multicenterTRUE` | 1.24 – 1.74 | 0 / 12 |
| `is_academicTRUE` | 1.18 – 1.44 | 0 / 12 |

No term changes direction when a congress is dropped. This matters
specifically because 2017 and 2018 have no recoverable abstract text, so their
covariates are near-constant; a finding resting on either would be an artefact.
None does.

### Reading the two together

They agree. `is_academic` is significant in none of the leave-one-congress-out
refits and in 22.8% of bootstrap resamples, so there is no evidence of an
association. An earlier version of this section found the two in conflict,
because it was written before academic status was read from affiliations
(appendix A21).

Only `is_rct` passes both.

---

## Missing data

`R/06b_missingness.R` produces what the Methods previously asserted without
evidence.

**Item-level missingness** (`output/missingness_by_variable.csv`), highest first:

| variable | % missing |
|---|---:|
| `subspecialty` | 83.1 |
| `practice_type` | 81.6 |
| `cited_by_count`, `journal_impact_proxy` | 80.4 |
| `first_author_first` | 79.8 |
| `months_to_pub` | 73.8 |
| `state_unified` | 72.6 |
| `subspecialty_unified` | 67.3 |
| `sample_size` | 37.2 |
| `gender_unified` | 2.4 |

Most of these are structural rather than accidental: a citation count or a
practice type can only exist for an abstract with a matched publication.

**Little's MCAR test** (`output/missingness_mcar.csv`): chi-square 25.3, df 7,
**p = 0.00066** — MCAR is rejected. Two caveats travel with that number and are
recorded in the output file rather than left implicit. It covers only the
**numeric block** (`sample_size`, `months_to_pub`, `cited_by_count`,
`journal_impact_proxy`); the six categorical variables were described but not
tested. And at N = 957 the test is highly powered and rejects on minor
deviations, so rejection here is consistent with weak, non-systematic item
missingness rather than evidence of substantial bias.

### The assumption the denominator rests on

The publication rate divides by the 933 evaluated abstracts and drops the 24
whose adjudication never resolved. That is an available-case analysis assuming
the 24 do not differ systematically. `output/unresolved_vs_evaluated.csv` tests
it across every model covariate:

| covariate | unresolved | evaluated | p | reading |
|---|---:|---:|---:|---|
| `best_score` | 5.17 | 3.36 | <0.001 | **definitional** — the unresolved are the mid-score band by construction, and the comparison group contains 599 `no_match` abstracts |
| `congress_year` | 2015.0 | 2016.9 | 0.009 | **substantive** |
| `abstract_word_count` | 125 | 175 | 0.077 | ns |
| `gender_unified` | — | — | 0.11 | ns |
| `n_candidates` | 134.4 | 57.8 | 0.15 | definitional |
| `is_us_based` | 43.5% | 56.0% | 0.23 | ns |
| `study_design` | — | — | 0.30 | ns |
| everything else | | | > 0.6 | ns |

**The 24 are not missing completely at random.** They come from earlier congresses than
the evaluated abstracts. With only 24 of them, a difference in the other rows would be
hard to see. Dropping them therefore assumes missing-at-random *given the observed data*,
which cannot be tested. The bounds in [COHORT_ASSEMBLY.md](COHORT_ASSEMBLY.md) §8 —
16.9% if all were unpublished, 19.4% if all were published — are the range to quote with
the rate.

While the videos were still in, 55 abstracts were unresolved, and they also differed in
study design and author count. Neither difference is left now that the 31 videos among them
are out.

`output/missingness_interpretation.txt` carries a generated paragraph suitable
for adaptation into Methods.

---

## Diagnostics

| Check | Implemented | Result |
|---|---|---|
| Proportional hazards | `cox.zph(cox_model)`; global test and remediation in `output/cox_ph_assumption.csv`, per-term tests in `output/cox_ph_terms.csv` | global p = **0.042**, violated by two terms. **Diagnosed and remediated**: the violators are `n_authors` (p = 0.018) and `is_us_based` (p = 0.008). The production model stratifies on both, which restores global p = **0.602** and barely moves the other HRs. See *Proportional hazards* under Aim 2b. |
| Collinearity | **not implemented** | — |
| Predictor stability | `R/06d_model_stability.R`, 500 bootstrap refits | `is_rct` (90.8%) is robust; next are `is_us_based` (66.6%) and `gender_unified` (53.2%) |
| Leave-one-congress-out | `R/06d_model_stability.R`, 84 refits | No term changes direction; `is_academic` and `n_authors` significant in 0 of 12, `gender_unified` in 8 and `is_us_based` in 9 |
| Goodness of fit (Hosmer–Lemeshow, calibration, AUC) | **not implemented** | — |
| Sparse-category handling | **Explicit** since 2026-09-04: `screen_model_vars()` applies a near-zero-variance rule and records every decision to `output/model_variable_screen.csv`. | `has_funding` is TRUE for 7 of 957 abstracts, so it is left out of both models by that rule |
| Influence / outliers | partially — leave-one-congress-out covers group-level influence | no single-observation diagnostic |
| Overdispersion | not applicable (binomial with n = 1 trials) | — |

`is_multicenter` is TRUE for only 65 abstracts. It passes the screen, and its estimate is
unstable: the interval of its odds ratio runs from 0.72 to 2.60.

---

## Known threats to these estimates

1. **Residual differential predictor ascertainment, now confined to 2017–2018.**
   The covariates are re-derived from the backfilled text by
   `R/02d_rederive_predictors.R`, which removed the step change at 2018/2019.
   What remains is real: none of the 97 abstracts of 2017 and the 90 of 2018 has a
   recoverable text, so every text-derived covariate is near
   zero for those two years. Congress year is **not** in either main model, so
   those two congresses still act as a measurement-driven stratum. The model in
   `output/congress_year_model.csv` allows for it. See
   [FAILURE_MODES.md](FAILURE_MODES.md) F3.
2. **The author-count result depends on the full lists.** With lists cut at five
   names `n_authors` looked like the second-strongest predictor. With full counts
   it shows no clear overall effect (appendix A30).
3. **`gender_unified` is only partly a registry value.** 203 of 934 come from
   NPPES or ABOG; the remaining 731 are inferred from a name, 155 of them from a
   single first initial. 228 abstracts carry a cross-source disagreement. Adding
   the NPPES tier on 2026-09-04 moved the Cox estimate from HR 0.783 (p = 0.120)
   to 0.811 (p = 0.181), later corrections to 0.746 (p = 0.066), leaving out the
   videos to 0.710 (p = 0.036), and the 17 rulings to 0.666 (p = 0.009). It is sensitive to the gender source and to the cohort.
4. **Proportional hazards fails in the original fit** (global p = 0.048). Quote
   the production model, and the time-varying fit for author count.
5. **`is_academic` has changed direction and significance with each change of
   instrument**, most recently when it was read from affiliations (now 601 TRUE).
   The current estimate is null.
6. **The published set is about to change.** The repaired search found likely matches
   that wait for a ruling (F20), and the 2022 congress date needs correcting
   (appendix A28). Every estimate here has to be regenerated after that.
