# Results in detail

Every figure of the study, with what it shows and how far it can be trusted. For
the short answer, see the [README](../README.md). For the file and the code
behind each number, see [RESULTS_PROVENANCE.md](RESULTS_PROVENANCE.md).

All of it describes the committed data: 179 of 933 abstracts published, 19.2%.

**On this page:** [who was counted](#how-1154-presentations-became-933) ·
[what leaving out the videos changed](#what-leaving-out-the-videos-changed) ·
[what the 17 rulings changed](#what-the-17-rulings-changed) ·
[two kinds of congress](#the-cohort-is-two-sampling-frames) ·
[how long it takes](#cumulative-publication-over-time) ·
[by congress year](#publication-trajectory-by-congress-year) ·
[which abstracts became papers](#which-abstracts-became-papers) ·
[the survival model](#predictors-of-time-to-publication) ·
[how stable it is](#how-much-do-those-estimates-depend-on-the-sample) ·
[where the papers were found](#where-the-papers-were-found) ·
[the matching scores](#the-matching-scores)

> **19.2% is not the final rate.** A repaired search found more likely matches that
> nobody has reviewed yet, so it may rise further. Every number on this page will
> be run again once these are settled.

## How 1,154 presentations became 933

![Flow chart: 1,154 presentations collected from the first pages of each AAGL congress program. 197 videos left out, 48 that the journal lists as videos and 149 that two reviewers marked as videos. Of the 957 oral presentations, 24 left out because no person has checked the possible paper. Of the 933 with a known answer, 179 became a paper, 19.2 percent, and 754 did not: for 712 no paper was found, and for 42 the paper was older than the congress. STROBE participant-flow chart.](../output/figures/figure1_strobe_flowchart.png)

**This is Figure 1.** It is drawn by
`R/strobe_flowchart.R`, which takes every count from the pipeline files, saves them in
`output/flow_counts.csv` and stops when the boxes do not add up, so the chart cannot
drift from the data. `tests/testthat/test-figure1_flow_contract.R` re-derives
every box on each push and checks these numbers against this alt text.

The next chart shows how sure the computer was of its best candidate for each
presentation. It carries no figure number, because it is not in the manuscript.

![Bar chart of the 957 oral presentations by what the computer made of its best candidate: 123 very likely the same study, 71 probably the same study, 121 perhaps the same study, 39 with a best paper older than the congress, and 603 with no paper that fits.](../output/figures/classification_tiers.png)

## What leaving out the videos changed

The study is about oral presentations. The journal prints 149 abstracts of 2018 to 2021
under an oral heading that two reviewers marked as videos. They were counted until
2027-01-01, when the principal investigator ruled them out. The results of the first
analysis were known by then.

The right-hand column is the study on that day, before the 17 rulings of the next section.

| | With the 149 videos | Without them |
|---|---:|---:|
| Oral presentations | 1,106 | 957 |
| With a known answer | 1,051 | 933 |
| Became a paper | 170 | 162 |
| **Publication rate** (95% CI) | **16.2%** (14.1–18.5) | **17.4%** (15.1–19.9) |
| Median months to the paper | 13.6 | 13.7 |
| Randomized trials against other designs, in points | +15.6 (p = 0.001) | +14.5 (p = 0.003) |
| United States against other countries | −4.9 (p = 0.051) | −6.3 (p = 0.020) |
| Male against female first author | −4.3 (p = 0.068) | −5.4 (p = 0.034) |
| Academic centers against other institutions | +2.3 (p = 0.35) | +3.5 (p = 0.19) |
| Multicenter against all others | +6.2 (p = 0.25) | +5.2 (p = 0.34) |

Of the 149, 8 had become a paper, 110 had not and 31 had no known answer. **Two
differences moved below p = 0.05,** US location and the first author's gender.
Nothing that was below 0.05 moved above it. The tables of the first analysis are in
`docs/results_with_videos/`, and `scripts/compare_with_videos.R` sets the two side by side.

How sure is it that they are videos? The two reviewers' notes agree word for word,
misspellings included, so they count as one look and not as two. And of the 572 abstracts of
2012 to 2017 a person has decided on 9, so videos of those years may still be in the study ([F27](FAILURE_MODES.md)).

## What the 17 rulings changed

Reviewers had marked 29 abstracts as having no paper, and papers were found for them
later. The principal investigator looked at all 29 on 2026-12-25 and confirmed 17 papers.
They were entered in the decision log on 2027-01-01 ([appendix A27](technical_appendix.Rmd)).
They name papers that the search had missed. The congresses are 2018 (3), 2021 (6), 2022 (6)
and 2023 (2).

| | Before | With the 17 |
|---|---:|---:|
| Became a paper, of 933 | 162 | 179 |
| **Publication rate** (95% CI) | 17.4% (15.1–19.9) | **19.2%** (16.8–21.8) |
| Median months to the paper | 13.7 | 13.6 |
| Randomized trials against other designs, in points | +14.5 (p = 0.003) | +15.8 (p = 0.002) |
| Male against female first author | −5.4 (p = 0.034) | −7.0 (p = 0.008) |
| United States against other countries | −6.3 (p = 0.020) | −3.6 (p = 0.20) |
| Academic centers against other institutions | +3.5 (p = 0.19) | +4.0 (p = 0.15) |
| Multicenter against all others | +5.2 (p = 0.34) | +6.7 (p = 0.24) |

**The difference between the United States and other countries is gone.** It had appeared only
when the videos were left out. The result for randomized trials holds throughout. The tables
before the rulings are in `docs/results_before_rulings/`.

## The cohort is two sampling frames

The chart above treats all twelve congresses alike. They are not alike. Session
labels are read from real section headings, so every captured record carries an
observed label, and in 2022 and 2023 the capture ran **past** the end of the
oral block into Video. A capture that reaches Video has exhausted the orals
before it, so those two congresses hold **all** of their oral presentations. In
2012–2021 the journal's list shows no video heading before the capture stopped, which
means it stopped while still inside the block that is headed oral.

![Two-panel bar chart by congress year. Upper panel, reported publication rate: ten front-truncated congresses from 2012 to 2021 range from 5.6 to 30.0 percent, while the two census congresses 2022 and 2023 reach 37.8 and 33.3 percent. Lower panel, share of the supplement captured: front-truncated years range from 11.2 to 21.0 percent and the census years 20.1 and 25.0 percent.](../output/figures/cohort_frame_composition.png)

| frame | congresses | evaluated | published | rate |
|---|---|---|---|---|
| Census of orals | 2 | 150 | 54 | **36.0%** |
| Front-truncated | 10 | 783 | 125 | **16.0%** |
| Pooled | 12 | 933 | 179 | 19.2% |

The headline 19.2% is a weighted average of two incompatible frames, so it does
not estimate a well-defined population quantity. Because publication rate falls
with position in the programme, completing the truncated frames would push their
16.0% **down**, widening the gap rather than closing it — the difference is a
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

![Bar chart of publication rate by congress year from 2012 to 2023, with a low of 5.6 percent in 2017 and a peak of 37.8 percent in 2022, followed by 33.3 percent in 2023.](../output/figures/figureS1_pub_rate_by_year.png)

Two congresses drive much of that shape. 2017 and 2018 have no recoverable
abstract text, so every variable that is read from the text is near zero for them. See
[Known limitations](LIMITATIONS.md).

## Which abstracts became papers

![Dot chart of the chance of a full paper for five pairs of groups, with 95% confidence intervals. Drawn in blue, a clear difference: randomized trials 34.0 percent against 18.1 for all other study designs, male first author 16.3 against female 23.2. Drawn in grey, without a clear difference: multicenter 26.0 against all others 19.4, academic centers 21.2 against other institutions 17.2, United States 18.3 against other countries 21.8.](../output/figures/chances_by_group.png)

These are chances, not odds ratios. Each group's chance is worked out as if the
abstracts differed in nothing else that the model knows.

**Randomized trials were published about twice as often,** 34.0% against 18.1%: 16
more papers for every 100 abstracts (95% CI 6 to 26).

**One smaller difference needs more care.** Abstracts with a male first author became papers
less often than those with a female one, 16.3% against 23.2% (p = 0.008). It stays below 0.05
whichever congress is left out. With a level for each congress it does not (p = 0.057), it
was above 0.05 while the videos were counted, and most genders are guessed from a name.

**US location makes no clear difference,** 18.3% against 21.8% (p = 0.20). Before the 17
rulings it did. 14 US abstracts are coded as foreign ([F22](FAILURE_MODES.md)).

**More often is not sooner.** Among the abstracts that were published, the median
time to the paper was 13.6 months for trials and 13.6 for all others.

![Line chart of the chance of a full paper by number of authors, with a 95% band. The chance rises from 8 percent with one author to 13 with two, 18 with three and 22 with four, and stays between 22 and 23 percent from five to ten authors.](../output/figures/chances_by_team_size.png)

**Very small teams published less often:** 8.5% with one author, 22.9% with five, and
no further rise (p = 0.024 for any association). The curve was added after seeing
that a straight line did not fit, so it needs another sample to confirm it.

**The congress year matters, and it does not explain the trial result.** The rate
differs between the twelve congresses more than chance allows (p < 0.001). With each
congress given its own level, the odds ratio for trials is 2.75 (95% CI 1.67–4.53),
against 2.37 without.

![Dot chart of the chance of a full paper by the number of papers that the senior author had in PubMed before the congress, with 95% confidence intervals: none 14 percent, 1 to 5 papers 13, 6 to 20 papers 24, 21 to 60 papers 23, more than 60 papers 22.](../output/figures/senior_author_experience.png)

**Talks with an experienced senior author became papers more often,** 22 to 24% when that
person had more than five earlier papers and 13 to 14% with fewer (p = 0.013 for the
trend). This is not a firm finding. It was added after the results were known. It is not
clear for 2018 to 2023 alone (p = 0.35), or among senior authors with at least one earlier
paper (p = 0.14). The result for randomized trials stays the same with it
([details](STATISTICAL_ANALYSIS.md#the-senior-authors-experience)).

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

![Two-panel bar chart comparing four Cox models. Upper panel, global Schoenfeld p: the original fit is 0.048, below the 0.05 threshold; the production model reaches 0.613; dropping both violators reaches 0.445; the time-varying fit has no bar, annotated as not defined because cox.zph rejects tt() terms. Lower panel, change in AIC against the original: dropping violators is 0.8 higher, time-varying is 2.8 lower, and production has no bar, annotated as not comparable because a stratified model's AIC is on another scale.](../output/figures/ph_remediation.png)

Dropping the violators is kept only as a diagnostic: it fits slightly worse and
recovers proportional hazards less convincingly than remediating them. The
production model has no AIC bar, because the AIC of a stratified model is on
another scale and cannot be compared with the other three. The time-varying
fit has no Schoenfeld p at all, because `survival::cox.zph()` refuses to run on
models containing `tt()` terms -- absent for a reason rather than a failure.
Full reasoning in [technical appendix A26](technical_appendix.Rmd).

Randomized design (HR 1.99, 95% CI 1.34–2.94, p = 0.001) is associated with
publication over the follow-up. A hazard ratio above 1 can mean more papers or
quicker ones, and here it means more: most abstracts never become a paper, and the
trials that did took as long as the rest. **Academic affiliation is not** (HR 1.21, 0.86–1.69,
p = 0.28): the apparent protective effect reported earlier was an artefact of
deriving academic status from abstract body text rather than from the author's
affiliation, and it disappears once the affiliation is read (appendix A21). Male
first authorship is below 0.05 (HR 0.65, 0.47–0.89, p = 0.007; it was 0.73,
p = 0.053, while the videos were counted). Multicenter conduct (HR 1.23, 0.71–2.12,
p = 0.47) is not statistically distinguishable from no effect. US location is stratified, so it has no hazard ratio here; the original
fit gives 0.85 (0.63–1.16). `has_funding` is not a term in this model — the
near-zero-variance screen removes it (TRUE for 7 of 933).

Author count is reported separately below, because its effect is not constant.

### Author count: the hazard ratio changes with follow-up

![Line chart of the hazard ratio per additional author against months since congress, rising from about 0.97 at three months to about 1.14 at 48 months, with a confidence band that lies above 1 from about two years on, against a flat dashed line at 1.05 marking the constant hazard ratio from the original Cox model.](../output/figures/figure8_timevarying_n_authors.png)

Over the whole follow-up, one more author makes no clear difference: HR 1.05
(0.99–1.11, p = 0.076) in the original Cox fit and OR 1.07 (1.00–1.14, p = 0.060)
in the logistic model. The effect does change with time (`cox.zph` p = 0.041;
`is_us_based` is the other violator, at p = 0.004). With a log-time interaction
there is nothing to see in the first year (HR 0.97 at three months, 0.88–1.07;
1.05 at twelve, 1.00–1.11) and a small effect from about two years on (1.10 at 24
months, 1.03–1.17; 1.14 at 48, 1.05–1.25).

What does stand out is the smallest teams, which a straight line cannot show. See
the curve by number of authors above.

> **This section changed in January 2027.** It used to say that each author raised
> the hazard by 22% (p = 0.006) and that team size was one of two robust
> predictors. Those figures used author lists that ScienceDirect cuts at five
> names, which put 49.0% of the abstracts at the limit. The counts now come from
> OpenAlex for the lists that were cut, 316 of them in today's cohort. See
> [technical appendix A30](technical_appendix.Rmd).

Two cautions. Only one term holds up under resampling: across 500 bootstrap
refits, `is_rct` is retained 94.0% of the time, `gender_unified` 73.8% and
`is_us_based` 26.4%. So the difference by the first author's gender should be reported
with caution, although it is below p = 0.05. And `has_funding` is excluded from both models
by a near-zero-variance rule (TRUE for 7 of 933). See
`output/model_predictor_stability.csv` and `output/model_variable_screen.csv`.

## How much do those estimates depend on the sample?

![Horizontal bar chart of bootstrap retention frequency for each logistic-regression term over 500 refits. Randomized trial at 94.0 percent is shaded green as robust; gender at 73.8 percent is shaded as moderate; number of authors 43.8 percent, multicenter 28.2 percent, academic affiliation and US-based 26.4 percent each and log sample size 23.8 percent are shaded red as unstable.](../output/figures/figure7_predictor_stability.png)

The leave-one-congress-out refits say the same thing. `is_rct` and gender are
significant in all twelve, `n_authors` in two, `log_sample_size` in one, and
`is_us_based`, `is_multicenter` and `is_academic` in none. See
[docs/STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md).

Author gender is **registry-reported for 203 of the 934 abstracts that have a
value and inferred from a name for the rest**, 155 of those from a single first
initial. `gender_conflict` flags 228 abstracts whose sources disagree; the
committed conflict log lists 190 of them, a gap registered in
[DECISIONS_PENDING.md](DECISIONS_PENDING.md).

## Other figures

![Publication rate by subgroup, with confidence intervals.](../output/figures/figure4_subgroup_rates.png)

![Histogram of months from conference to publication.](../output/figures/figure6_time_to_pub.png)

## Where the papers were found

PubMed returned 133 of the 179, and no single source returned them all. The sources were
not used on the same abstracts, so the rows say where each was used.

![UpSet chart of the sources that found each of the 179 published abstracts' papers. The largest groups are 31 found by PubMed, Europe PMC, Semantic Scholar and OpenAlex together, and 31 found by PubMed alone.](../output/figures/publication_sources.png)

The same papers by single search. `first_author`, `author_broad`, `last_author`, `title`
and `title_fragment` are ways of searching PubMed
([what each one asks](PUBLICATION_SEARCH.md#1-pubmed--the-six-strategies-in-executable-order)).
The `title` search was broken in the recorded run, and a sixth one, by author and
keywords, never ran because the abstracts carry no keywords. Whether to run both is an
[open decision](DECISIONS_PENDING.md).

![Bar chart of how many of the 179 published papers each search found: Europe PMC 111, Semantic Scholar 105, first_author 104, author_broad 100, OpenAlex 55, last_author 41, title_fragment 6, CrossRef 5, title 0.](../output/figures/figureS2_strategy_perf.png)

## The matching scores

The composite match-score distribution, which is what the adjudication
thresholds cut across. The mid-score band is the one escalated to human review.

![Histogram of composite match score per abstract, coloured by classification. A large no-match mass sits below score 3, a mixed probable and possible band runs from 3 to 7, and a definite tail extends past 7. Dashed vertical lines mark the probable and definite thresholds.](../output/figures/figureS3_score_dist.png)

The same classification, split by congress year. The search ran once across all
twelve years, so a year-specific artefact would appear here as a step change.
None does — the mix is stable, which is what licenses pooling the years.

![Stacked proportion bar chart of match classification by congress year, 2012 to 2023. No-match dominates every year at roughly 52 to 73 percent, with definite, probable, possible and excluded making up the remainder in broadly similar proportions across years.](../output/figures/figureS4_class_by_year.png)

The `excluded` band is abstracts whose only candidate publication predates the
congress. They leave the numerator, not the denominator — see
[docs/OUTCOME_DEFINITION.md](OUTCOME_DEFINITION.md).

Each figure is also drawn as a PDF, and the newest three as TIFF, in the same folder.
Those files are not in git. `Rscript reproduce.R` draws them in `reproduction/`.
