# Results in detail

Every figure of the study, with what it shows and how far it can be trusted. For
the short answer, see the [README](../README.md). For the file and the code
behind each number, see [RESULTS_PROVENANCE.md](RESULTS_PROVENANCE.md).

All of it describes the committed data: 170 of 1,051 abstracts published, 16.2%.

**On this page:** [who was counted](#how-1154-presentations-became-1051) ·
[two kinds of congress](#the-cohort-is-two-sampling-frames) ·
[how long it takes](#cumulative-publication-over-time) ·
[by congress year](#publication-trajectory-by-congress-year) ·
[which abstracts became papers](#which-abstracts-became-papers) ·
[the survival model](#predictors-of-time-to-publication) ·
[how stable it is](#how-much-do-those-estimates-depend-on-the-sample) ·
[where the papers were found](#where-the-papers-were-found) ·
[the matching scores](#the-matching-scores)

> **16.2% is not the final rate.** Three things are not in it yet. The principal
> investigator has ruled on 17 more matches, which would make it 187 of 1,051
> (17.8%, 95% CI 15.6–20.2). And a repaired search found more likely matches that
> nobody has reviewed yet, so it may rise further. And two reviewers marked 149 of the
> abstracts as videos, which the study means to leave out: without them it would be 17.4%
> ([F27](FAILURE_MODES.md)). Every number on this page will
> be run again once these are settled.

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
abstract text, so every variable that is read from the text is near zero for them. See
[Known limitations](LIMITATIONS.md).

## Which abstracts became papers

![Dot chart of the chance of a full paper for five pairs of groups, with 95% confidence intervals. Randomized trials 30.8 percent against 15.2 percent for all other study designs, a clear difference drawn in blue. Drawn in grey, without a clear difference: United States 14.6 against other countries 19.5, male first author 14.5 against female 18.8, multicenter 22.5 against all others 16.3, academic centers 17.5 against other institutions 15.2.](../output/figures/chances_by_group.png)

These are chances, not odds ratios. Each group's chance is worked out as if the
abstracts differed in nothing else that the model knows.

**Randomized trials were published about twice as often,** 30.8% against 15.2%: 16
more papers for every 100 abstracts (95% CI 6 to 25). No other pair differs
clearly. US location is at the edge: p = 0.051 here, 0.048 as an odds ratio and
0.033 when the congress year is allowed for. It does not hold up when the sample is
varied, and some US abstracts are coded as foreign, so it is not a finding yet.

**More often is not sooner.** Among the abstracts that were published, the median
time to the paper was 13.8 months for trials and 13.6 for all others.

![Line chart of the chance of a full paper by number of authors, with a 95% band. The chance rises from 7 percent with one author to 11 with two, 15 with three and 18 with four, and stays between 17 and 20 percent from five to ten authors.](../output/figures/chances_by_team_size.png)

**Very small teams published less often:** 6.7% with one author, 19.5% with five, and
no further rise (p = 0.028 for any association). The curve was added after seeing
that a straight line did not fit, so it needs another sample to confirm it.

**The congress year matters, and it does not explain the trial result.** The rate
differs between the twelve congresses more than chance allows (p < 0.001). With each
congress given its own level, the odds ratio for trials is 2.77 (95% CI 1.68–4.57),
against 2.53 without.

The sentences for the manuscript come from `output/results_sentences.csv`, written by
`report_publication_chances()` in `R/utils_chance_report.R`.

## Predictors of time to publication

![Cox proportional hazards forest plot showing hazard ratios with 95% confidence intervals for randomized design, academic affiliation, US location, author count, inferred male first author and multicenter conduct.](../output/figures/figure5_cox_forest.png)

Two covariates violate proportional hazards -- US-based affiliation and author
count. The forest plot above draws the **original** fit, with all six terms. The
estimates quoted below, and in the manuscript, come from the **remediated**
model. Each violator is remediated there by a rule keyed on its type, and a
stratified covariate has no constant hazard ratio, so neither of the two has an
estimate in that model.

![Two-panel bar chart comparing four Cox models. Upper panel, global Schoenfeld p: the original fit is 0.025, below the 0.05 threshold; the production model reaches 0.451; dropping both violators reaches 0.263; the time-varying fit has no bar, annotated as not defined because cox.zph rejects tt() terms. Lower panel, change in AIC against the original: dropping violators is 2.1 higher, time-varying is 4.5 lower, and production has no bar, annotated as not comparable because a stratified model's AIC is on another scale.](../output/figures/ph_remediation.png)

Dropping the violators is kept only as a diagnostic: it fits slightly worse and
recovers proportional hazards less convincingly than remediating them. The
production model has no AIC bar, because the AIC of a stratified model is on
another scale and cannot be compared with the other three. The time-varying
fit has no Schoenfeld p at all, because `survival::cox.zph()` refuses to run on
models containing `tt()` terms -- absent for a reason rather than a failure.
Full reasoning in [technical appendix A26](technical_appendix.Rmd).

Randomized design (HR 2.09, 95% CI 1.39–3.15, p < 0.001) is associated with
publication over the follow-up. A hazard ratio above 1 can mean more papers or
quicker ones, and here it means more: most abstracts never become a paper, and the
trials that did took as long as the rest. **Academic affiliation is not** (HR 1.10, 0.79–1.54,
p = 0.57): the apparent protective effect reported earlier was an artefact of
deriving academic status from abstract body text rather than from the author's
affiliation, and it disappears once the affiliation is read (appendix A21). Male
first authorship (HR 0.73, 0.53–1.00, p = 0.053) and multicenter conduct
(HR 1.22, 0.68–2.20, p = 0.50) are not statistically distinguishable from no
effect. US location is stratified, so it has no hazard ratio here; the original
fit gave 0.75 (0.55–1.03). `has_funding` is not a term in this model — the
near-zero-variance screen removes it (TRUE for 7 of 1,051).

Author count is reported separately below, because its effect is not constant.

### Author count: the hazard ratio changes with follow-up

![Line chart of the hazard ratio per additional author against months since congress, rising from about 0.94 at three months to about 1.15 at 48 months, with a confidence band that lies above 1 from about two years on, against a flat dashed line at 1.04 marking the constant hazard ratio from the original Cox model.](../output/figures/figure8_timevarying_n_authors.png)

Over the whole follow-up, one more author makes no clear difference: HR 1.04
(0.98–1.11, p = 0.155) in the original Cox fit and OR 1.06 (0.99–1.13, p = 0.121)
in the logistic model. The effect does change with time (`cox.zph` p = 0.016;
`is_us_based` is the other violator, at p = 0.005). With a log-time interaction
there is nothing to see in the first year (HR 0.94 at three months, 0.85–1.05;
1.04 at twelve, 0.98–1.11) and a small effect from about two years on (1.10 at 24
months, 1.03–1.17; 1.15 at 48, 1.05–1.26).

What does stand out is the smallest teams, which a straight line cannot show. See
the curve by number of authors above.

> **This section changed in January 2027.** It used to say that each author raised
> the hazard by 22% (p = 0.006) and that team size was one of two robust
> predictors. Those figures used author lists that ScienceDirect cuts at five
> names, which put 49.0% of the abstracts at the limit. The counts now come from
> OpenAlex for the 335 lists that were cut. See
> [technical appendix A30](technical_appendix.Rmd).

Two cautions. Only one term holds up under resampling: across 500 bootstrap
refits, `is_rct` is retained 94.2% of the time, `n_authors` 33.4% and
`is_academic` 11.2%. And `has_funding` is excluded from both models
by a near-zero-variance rule (TRUE for 7 of 1,051). See
`output/model_predictor_stability.csv` and `output/model_variable_screen.csv`.

## How much do those estimates depend on the sample?

![Horizontal bar chart of bootstrap retention frequency for each logistic-regression term over 500 refits. Randomized trial at 94.2 percent is shaded green as robust; US-based 49.6 percent, gender 45.6 percent, number of authors 33.4 percent, log sample size and multicenter 27.2 percent each and academic affiliation 11.2 percent are shaded red as unstable.](../output/figures/figure7_predictor_stability.png)

The leave-one-congress-out refits say the same thing. `is_rct` is significant in
all twelve, `is_us_based` in six, gender in three, `log_sample_size` in one, and
`n_authors`, `is_multicenter` and `is_academic` in none. See
[docs/STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md).

Author gender is **registry-reported for 267 of the 1,082 abstracts that have a
value and inferred from a name for the rest**, 179 of those from a single first
initial. `gender_conflict` flags 282 abstracts whose sources disagree; the
committed conflict log lists 231 of them, a gap registered in
[DECISIONS_PENDING.md](DECISIONS_PENDING.md).

## Other figures

![Publication rate by subgroup, with confidence intervals.](../output/figures/figure4_subgroup_rates.png)

![Histogram of months from conference to publication.](../output/figures/figure6_time_to_pub.png)

## Where the papers were found

PubMed returned 129 of the 170, and no single source returned them all. The sources were
not used on the same abstracts, so the rows say where each was used.

![UpSet chart of the sources that found each of the 170 published abstracts' papers. The largest groups are 34 found by PubMed, Europe PMC, Semantic Scholar and OpenAlex together, and 31 found by PubMed alone.](../output/figures/publication_sources.png)

The same papers by single search. `first_author`, `author_broad`, `last_author`, `title`
and `title_fragment` are ways of searching PubMed
([what each one asks](PUBLICATION_SEARCH.md#1-pubmed--the-six-strategies-in-executable-order)).
The `title` search was broken in the recorded run, and a sixth one, by author and
keywords, never ran because the abstracts carry no keywords. Whether to run both is an
[open decision](DECISIONS_PENDING.md).

![Bar chart of how many of the 170 published papers each search found: Europe PMC 109, Semantic Scholar 104, first_author 100, author_broad 95, OpenAlex 58, last_author 41, title_fragment 7, CrossRef 5, title 0.](../output/figures/figureS2_strategy_perf.png)

## The matching scores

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

Each figure is also drawn as a PDF, and the newest three as TIFF, in the same folder.
Those files are not in git. `Rscript reproduce.R` draws them in `reproduction/`.
