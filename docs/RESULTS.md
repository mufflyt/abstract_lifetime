# Results in detail

Every figure of the study, with what it shows and how far it can be trusted. For
the short answer, see the [README](../README.md). For the file and the code
behind each number, see [RESULTS_PROVENANCE.md](RESULTS_PROVENANCE.md).

All of it describes the committed data: 170 of 1,051 abstracts published, 16.2%.

## How 1,154 presentations became 1,051

![STROBE participant-flow chart: 1,154 presentations parsed from the AAGL congress supplements, 48 video presentations excluded leaving a cohort of 1,106 oral presentations, 55 excluded for unresolved adjudication leaving 1,051 evaluated, splitting into 170 published and 881 not published. The not-published arm is broken down further into 839 with no qualifying publication identified and 42 whose matched publication predates the congress.](../output/figures/figure1_strobe_flowchart.png)

**This is Figure 1.** It is drawn by
`R/strobe_flowchart.R`, which derives every count from the pipeline files and
asserts the arithmetic with `stopifnot()` before drawing, so the diagram cannot
drift from the data. `tests/testthat/test-figure1_flow_contract.R` re-derives
every box on each push and checks these numbers against this alt text.

The companion below is **not** a second Figure 1. It is a different cut of the
same cohort -- the algorithmic classification tiers, which the STROBE chart does
not show -- and it carries no figure number because it is not a numbered figure
in the manuscript. It comes from `R/08_make_figures.R` and, unlike the chart
above, asserts nothing about its own arithmetic beyond the tier partition
checked in `test-cycle05_flow_fidelity_tables.R`.

![Classification-tier breakdown of the same cohort: 131 definite, 81 probable, 142 possible, 39 whose top candidate was scored as pre-conference, 713 no match or no candidates.](../output/figures/classification_tiers.png)

## The cohort is two sampling frames

The chart above treats all twelve congresses alike. They are not alike. Session
labels are read from real section headings, so every captured record carries an
observed label, and in 2022 and 2023 the capture ran **past** the end of the
oral block into Video. A capture that reaches Video has exhausted the orals
before it, so those two congresses hold **all** of their oral presentations. In
2012–2021 no Video record exists at all, which means ingestion stopped while
still inside the oral block.

![Two-panel bar chart by congress year. Upper panel, reported publication rate: ten front-truncated congresses from 2012 to 2021 range from 5.6 to 25.3 percent, while the two census congresses 2022 and 2023 reach 31.1 and 30.0 percent. Lower panel, share of the supplement captured: front-truncated years range from 11.2 to 21.0 percent and the census years 20.1 and 25.0 percent.](../output/figures/cohort_frame_composition.png)

| frame | congresses | evaluated | published | rate |
|---|---|---|---|---|
| Census of orals | 2 | 150 | 46 | **30.7%** |
| Front-truncated | 10 | 901 | 124 | **13.8%** |
| Pooled | 12 | 1,051 | 170 | 16.2% |

The headline 16.2% is a weighted average of two incompatible frames, so it does
not estimate a well-defined population quantity. Because publication rate falls
with position in the programme, completing the truncated frames would push their
13.8% **down**, widening the gap rather than closing it — the difference is a
lower bound. Full reasoning, including the competing explanation that the census
congresses are simply the two smallest and most selective meetings, is in
[technical appendix A25](technical_appendix.Rmd).

Recovering the ten missing boundaries is an acquisition problem, not a modelling
one: `scripts/acquire_supplements.R` gates the raw PDFs and
`scripts/extract_session_boundaries.R` reads the oral/video boundary out of each
supplement's table of contents, validating itself against 2022 and 2023 where
the answer is already known.

Two counts of "pre-conference" appear in these figures and they are not the
same. The scorer flags **39** abstracts whose *top candidate* predates the
congress, which is the classification tier above. The outcome rule is applied to
the publication actually credited to each abstract, and finds **42**. The 39 are
a strict subset; the extra three are two abstracts where a reviewer supplied a
PMID other than the top candidate, and one scored `definite` whose paper
predates its congress by two weeks. See
[docs/OUTCOME_DEFINITION.md](OUTCOME_DEFINITION.md) and appendix A19.

## Cumulative publication over time

![Kaplan-Meier curve of cumulative publication against months since conference, rising steeply through the first 24 months and flattening thereafter.](../output/figures/figure2_km_curve.png)

Publication is overwhelmingly an early event. Abstracts that have not appeared
within roughly three years of the congress rarely publish at all.

## Publication trajectory by congress year

![Kaplan-Meier curves stratified by congress year, 2012 through 2023.](../output/figures/figure3_km_by_year.png)

Recent congresses carry less follow-up and are right-censored. Note that the
crude rate *rises* with congress recency, the opposite of what censoring alone
predicts:

![Bar chart of publication rate by congress year from 2012 to 2023, with a low of 5.6 percent in 2017 and a peak of 31.1 percent in 2022, followed by 30.0 percent in 2023.](../output/figures/figureS1_pub_rate_by_year.png)

Two congresses drive much of that shape. 2017 and 2018 have no recoverable
abstract text (1 of 97 and 0 of 95), so every text-derived covariate is near
zero for them — see [Known limitations](LIMITATIONS.md).

## Predictors of time to publication

![Cox proportional hazards forest plot showing hazard ratios with 95% confidence intervals for randomized design, academic affiliation, US location, author count, inferred male first author and multicenter conduct.](../output/figures/figure5_cox_forest.png)

Two covariates violate proportional hazards -- US-based affiliation and author
count. The forest plot above draws the **original** fit, with all six terms. The
estimates quoted below, and in the manuscript, come from the **remediated**
model. Each violator is remediated there by a rule keyed on its type, and a
stratified covariate has no constant hazard ratio, so neither of the two has an
estimate in that model.

![Two-panel bar chart comparing four Cox models. Upper panel, global Schoenfeld p: the original fit is 0.010, below the 0.05 threshold; the production model reaches 0.607; dropping both violators reaches 0.263; the time-varying fit has no bar, annotated as not defined because cox.zph rejects tt() terms. Lower panel, change in AIC against the original: production is 617.8 lower, dropping violators is 8.4 higher, time-varying is 7.4 lower.](../output/figures/ph_remediation.png)

Dropping the violators is kept only as a diagnostic: it fits worse and recovers
proportional hazards less convincingly than remediating them. The time-varying
fit has no Schoenfeld p at all, because `survival::cox.zph()` refuses to run on
models containing `tt()` terms -- absent for a reason rather than a failure.
Full reasoning in [technical appendix A26](technical_appendix.Rmd).

Randomized design (HR 1.99, 95% CI 1.33–2.98, p = 0.001) is associated with
faster publication. **Academic affiliation is not** (HR 1.10, 0.79–1.54,
p = 0.57): the apparent protective effect reported earlier was an artefact of
deriving academic status from abstract body text rather than from the author's
affiliation, and it disappears once the affiliation is read (appendix A21). Male
first authorship (HR 0.75, 0.55–1.02, p = 0.069) and multicenter conduct
(HR 1.33, 0.77–2.30, p = 0.30) are not statistically distinguishable from no
effect. US location is stratified, so it has no hazard ratio here; the original
fit gave 0.79 (0.57–1.08). `has_funding` is not a term in this model — the
near-zero-variance screen removes it (TRUE for 7 of 1,051).

Author count is reported separately below, because its effect is not constant.

### Author count: the hazard ratio changes with follow-up

![Line chart of the hazard ratio per additional author against months since congress, rising from about 1.0 at three months to about 1.7 at 48 months with a widening confidence band, against a flat dashed line at 1.22 marking the constant hazard ratio from the original Cox model.](../output/figures/figure8_timevarying_n_authors.png)

The original Cox fit reports HR 1.22 per additional author (1.06–1.40,
p = 0.006), and that single number hides a proportional-hazards violation
(`cox.zph` p = 0.003 for this term; `is_us_based` is the other violator, at
p = 0.005). Refitting it with a log-time interaction shows what the constant was
averaging: no detectable effect at three months (HR 0.98, 0.82–1.18), rising to
1.28 (1.10–1.49) at one year and 1.46 (1.20–1.77) at two. Team size does not buy
speed to first publication — it predicts which abstracts are still becoming
papers years later.

Read this with the ceiling in mind: `n_authors` is truncated at 5 by the source
ingest, and 49.0% of the model frame sits at that cap.

Two cautions. Only two terms hold up under resampling: across 500 bootstrap
refits, `is_rct` is retained 93.2% of the time and `n_authors` 88.6%, while
`is_academic` survives only 5.6%. And `has_funding` is excluded from both models
by a near-zero-variance rule (TRUE for 7 of 1,051). See
`output/model_predictor_stability.csv` and `output/model_variable_screen.csv`.

## How much do those estimates depend on the sample?

![Horizontal bar chart of bootstrap retention frequency for each logistic-regression term over 500 refits. Randomized trial at 93.2 percent is shaded green as robust and number of authors at 88.6 percent is shaded amber as moderate; gender 45.4 percent, US-based 41.6 percent, log sample size 35.2 percent, multicenter 29.8 percent and academic affiliation 5.6 percent are shaded red as unstable.](../output/figures/figure7_predictor_stability.png)

The leave-one-congress-out refits say the same thing. `is_rct` and `n_authors`
are significant in all twelve; `is_us_based` and gender in three,
`log_sample_size` in two, `is_multicenter` in one, and `is_academic` in none. See
[docs/STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md).

Author gender is **registry-reported for 267 of the 1,082 abstracts that have a
value and inferred from a name for the rest**, 179 of those from a single first
initial. `gender_conflict` flags 282 abstracts whose sources disagree; the
committed conflict log lists 231 of them, a gap registered in
[DECISIONS_PENDING.md](DECISIONS_PENDING.md).

## Other figures

![Publication rate by subgroup, with confidence intervals.](../output/figures/figure4_subgroup_rates.png)

![Histogram of months from conference to publication.](../output/figures/figure6_time_to_pub.png)

Search-strategy yield, which is the evidence behind one of the open decisions in
[DECISIONS_PENDING.md](DECISIONS_PENDING.md): the `title` strategy is a
pre-correction measurement, and a sixth strategy, `author_keywords`, never ran at
all because the cohort carries no keywords column.

![Yield per PubMed search strategy.](../output/figures/figureS2_strategy_perf.png)

The composite match-score distribution, which is what the adjudication
thresholds cut across. The mid-score band is the one escalated to human review.

![Histogram of composite match score per abstract, coloured by classification. A large no-match mass sits below score 3, a mixed probable and possible band runs from 3 to 7, and a definite tail extends past 7. Dashed vertical lines mark the probable and definite thresholds.](../output/figures/figureS3_score_dist.png)

The same classification, split by congress year. The search ran once across all
twelve years, so a year-specific artefact would appear here as a step change.
None does — the mix is stable, which is what licenses pooling the years.

![Stacked proportion bar chart of match classification by congress year, 2012 to 2023. No-match dominates every year at roughly 60 to 77 percent, with definite, probable, possible and excluded making up the remainder in broadly similar proportions across years.](../output/figures/figureS4_class_by_year.png)

The `excluded` band is abstracts whose only candidate publication predates the
congress. They leave the numerator, not the denominator — see
[docs/OUTCOME_DEFINITION.md](OUTCOME_DEFINITION.md).

One further supplementary figure is generated into `output/figures/` but not
tracked.
