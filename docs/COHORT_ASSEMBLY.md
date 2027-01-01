# Cohort Assembly

**What is the denominator of this study, and what happened to every abstract
that was parsed from the congress programs?**

Every count was worked out from the data files, and the main ones are checked by the
tests on each change.

---

## 1. The short answer

| Quantity | n | Where it comes from |
|---|---:|---|
| Presentations parsed from the JMIG AAGL supplements, 2012–2023 | 1,154 | `data/processed/abstracts_parsed_web.csv` |
| Videos, by the journal's heading | 48 | `session_type == "Video"` |
| Videos, by two reviewers, under an oral heading | 149 | `data/saved_inputs/video_presentations.csv` |
| **Eligible oral presentations (the COHORT)** | **957** | `data/processed/abstracts_cleaned.csv` |
| Unresolved adjudication (removed from the rate) | 24 | `is.na(final_published)` |
| **Evaluated for publication (the DENOMINATOR)** | **933** | `output/final_analytical_dataset.csv` |
| Published | 179 | `sum(final_published)` |
| Not published | 754 | 933 − 179 |

Publication rate **179 / 933 = 19.2%** (95% CI 16.8–21.8, Wilson/`prop.test`
without continuity correction).

The **cohort** (957) and the **denominator** (933) are different numbers and
must not be interchanged. `output/aim1_publication_rate.csv` reports both, but
labels the cohort `total_abstracts` and never labels 933 — see
[RESULTS_PROVENANCE.md](RESULTS_PROVENANCE.md).

---

## 2. Per-congress reconciliation

| Year | Parsed | Videos by heading | Videos by two reviewers | Cohort | Unresolved | Evaluated | Published | Rate |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 2012 | 95 | 0 | 0 | 95 | 1 | 94 | 13 | 13.8% |
| 2013 | 96 | 0 | 0 | 96 | 6 | 90 | 8 | 8.9% |
| 2014 | 93 | 0 | 0 | 93 | 3 | 90 | 10 | 11.1% |
| 2015 | 95 | 0 | 0 | 95 | 3 | 92 | 16 | 17.4% |
| 2016 | 96 | 0 | 0 | 96 | 4 | 92 | 11 | 12.0% |
| 2017 | 97 | 0 | 0 | 97 | 7 | 90 | 5 | 5.6% |
| 2018 | 95 | 0 | 5 | 90 | 0 | 90 | 27 | 30.0% |
| 2019 | 96 | 0 | 44 | 52 | 0 | 52 | 11 | 21.2% |
| 2020 | 95 | 0 | 43 | 52 | 0 | 52 | 12 | 23.1% |
| 2021 | 98 | 0 | 57 | 41 | 0 | 41 | 12 | 29.3% |
| 2022 | 100 | 10 | 0 | 90 | 0 | 90 | 34 | 37.8% |
| 2023 | 98 | 38 | 0 | 60 | 0 | 60 | 20 | 33.3% |
| **ALL** | **1,154** | **48** | **149** | **957** | **24** | **933** | **179** | **19.2%** |

Every transition closes exactly:

```
1,154 parsed − 48 videos by heading − 149 videos by two reviewers = 957 cohort
957 cohort − 24 unresolved                                       = 933 evaluated
933 evaluated = 179 published + 754 not published
```

There is **no unexplained row loss between parsing and the analytical dataset.**
`data/processed/abstracts_cleaned.csv`, `output/abstracts_with_matches.csv` and
`output/final_analytical_dataset.csv` carry exactly the same 957 `abstract_id` values,
each appearing once. The scores in `data/processed/match_scores.csv` and the saved
searches also hold the 149 videos, because they were made before these were left out.
Nothing reads those rows.

---

## 3. The accounting identity

```
ALL PARSED AAGL PRESENTATIONS                       1,154
  − non-oral presentations (none other than video)      0
  − videos by the journal's heading                    48
  − videos by two reviewers                           149
  − duplicates (removed inside the parser, see §5)      0
  − explicit exclusions                                 0
  ± documented parsing corrections                      0
= ELIGIBLE ORAL PRESENTATIONS                         957

ELIGIBLE ORAL PRESENTATIONS                           957
  = confirmed publication                             179
  + confirmed unpublished                             754
  + unresolved                                         24
  + explicitly excluded analytical category              0
```

Note that `classification == "excluded"` (39 abstracts) is **not** an excluded
analytical category. It is a statement about the *candidate* — the best-scoring
candidate publication predates the congress — and those abstracts are retained
in the cohort and counted as unpublished. See
[METHODOLOGICAL_HISTORY.md](METHODOLOGICAL_HISTORY.md) §3.

---

## 4. Where each reduction happens in code

| Reduction | n | Code |
|---|---:|---|
| Non-abstract front matter dropped from the listing | see §5 | `R/01b_parse_web.R` |
| Duplicate DOI / duplicate title collapsed | see §5 | `R/01b_parse_web.R` |
| Videos dropped | 197 | `exclude_videos()` in `R/02_clean_abstracts.R` |
| Unresolved adjudication removed from the rate | 24 | `R/06_analyze_results.R` (`n_evaluated <- n_total - n_pending`) |

`R/strobe_flowchart.R` renders this chain and stops when the
boxes do not add up, so the diagram cannot drift from the data.

---

## 5. What is *not* in the 1,154 — a data-integrity defect

**VERIFIED. This is the most important limitation of the cohort.**

`R/01b_parse_web.R` fetches one ScienceDirect issue-listing page per congress
and parses the `li.js-article-list-item` elements it returns. Offset pagination
is attempted only when the first page returns exactly 100 items, and when it is
attempted, ScienceDirect returns the same first page again, so the loop stops. The
practical effect is a hard ceiling of roughly 100 items per congress.

Crossref holds the complete deposit for each supplement. Querying
`api.crossref.org/journals/1553-4650/works` for each November issue and counting
records with supplement (`S`-prefixed) pagination gives:

| Year | Items captured | Page span captured | Supplement items in Crossref | Supplement page span | Captured share |
|---:|---:|---|---:|---|---:|
| 2012 | 95 | S1–S33 | 663 | S1–S189 | 14% |
| 2013 | 96 | S1–S31 | 698 | S1–S195 | 14% |
| 2014 | 93 | S1–S26 | 762 | S1–S230 | 12% |
| 2015 | 95 | S1–S38 | 852 | S1–S254 | 11% |
| 2016 | 96 | S1–S40 | 793 | S1–S253 | 12% |
| 2017 | 97 | S1–S59 | 614 | S1–S202 | 16% |
| 2018 | 95 | S1–S60 | 745 | S1–S286 | 13% |
| 2019 | 96 | S1–S30 | 744 | S1–S232 | 13% |
| 2020 | 95 | S1–S33 | 453 | S1–S147 | 21% |
| 2021 | 98 | S1–S34 | 498 | S1–S161 | 20% |
| 2022 | 100 | S1–S40 | 497 | S1–S162 | 20% |
| 2023 | 98 | S1–S38 | 392 | S1–S136 | 25% |

Every captured DOI is present in the Crossref set, and within the captured page
span the capture is essentially complete (the small residual is front matter and
items straddling a page boundary). The loss is entirely at the tail: the
listing simply stops.

**Does the loss touch oral presentations?** The supplements are ordered by
programme section. In 2022 and 2023 the fetched window crosses the Oral → Video
boundary (2022: items 1–90 Oral, 91–100 Video; 2023: items 1–60 Oral, 61–98
Video), so the oral block for those two congresses is complete. In **2012–2021
every captured item stands under an oral heading and the window ends before any
section change**, which means the oral block was still running when the listing stopped.
Reading the Crossref titles immediately past the cutoff confirms that at least
some are oral-format research abstracts, not videos or posters:

- 2015, page S39–S41: *"Vasopressin Administration During Laparoscopic
  Myomectomy: A Randomized Controlled Trial"*, *"Incidence and Prevention of
  Vaginal Cuff Dehiscence Following Laparoscopic and Robotic Hysterectomy"*,
  *"The SONATA Study: Sonography-Guided Transcervical Ablation of Uterine
  Fibroids"*.
- 2018, page S61–S62: *"12-Month Primary Clinical Endpoints and Safety Analysis
  of the SONATA Pivotal IDE Trial"*.

By contrast the items past the 2021 (S35+) and 2023 (S39+) cutoffs read as
video/surgical-tutorial titles.

**Status.** The *existence* of the truncation is VERIFIED. Its *magnitude in
oral presentations* is UNRESOLVED: the section headings for the untruncated
listing cannot currently be read, because ScienceDirect returns HTTP 403 to this
machine (verified 2026-09-03) and Crossref does not deposit programme-section
metadata for these records. An INFERRED bound, taking the 2022–2023 oral share
of all supplement items (18% and 15%) as a guide, puts the true oral count for
2012–2021 somewhere between the captured 93–98 and roughly 90–150 per congress.

**Consequence for the study.** The cohort is best described as *"the first
~95–100 presentations listed in each JMIG AAGL congress supplement, of which the
oral ones were retained"* rather than *"all oral presentations at the AAGL
Global Congress"*. Because the truncation point is a fixed listing position
rather than a scientific criterion, whether it induces bias depends on whether the
order within the oral block goes with the chance of publication. It does: the
rate falls towards the end of the captured pages (odds ratio 0.523, p = 0.029,
adjusted for year). A complete program would probably give a lower rate.

This is **not** repaired. What it does to the rate was examined later:
`output/cohort_truncation_bias.csv`, and appendix A23 and A25. See
[FAILURE_MODES.md](FAILURE_MODES.md) F1 for how it could be repaired.

---

## 6. Duplicate handling inside the parser

`R/01b_parse_web.R` applies, in order:

1. `str_detect(tolower(subtype), "abstract|conference") | is.na(subtype)` —
   keeps only items ScienceDirect types as a conference abstract. Every one of
   the 1,154 retained rows carries `subtype == "Conference abstract"`.
2. `nchar(title) > 10`.
3. A title blocklist: `^toc$|^cover|^board|^editorial|^international
   societies|^officers|^committees`.
4. `distinct(doi, .keep_all = TRUE)` then `distinct(title, .keep_all = TRUE)`.

The number of items removed at each of these steps is **not recorded** — the
parser logs only the post-filter count, and the run predates the current working
tree. Comparing the 93–100 retained rows against the 100-item listing ceiling
implies 0–7 removals per congress, which is consistent with front matter, but
this is INFERRED, not logged. Adding per-step counts to the parser is the
cheapest way to close this gap.

`abstract_id` is assigned **after** filtering as
`sprintf("AAGL%d_%03d", year, row_number())`, so the numeric suffix is a
position in the filtered listing and carries no AAGL meaning. Re-running the
parser against a differently filtered listing would reassign every ID and break
the join to `output/manual_review_decisions.csv`.

---

## 7. Video identification

`R/01d_tag_session_type.R` walks the supplement table of contents in DOM order,
pairing every `li.js-article-list-item` with the nearest preceding
`h3.section-title`, and collapses the heading text to `Oral` / `Video` /
`Poster` by substring match. The result is
joined back onto the pipeline CSVs by ScienceDirect PII.

`R/02_clean_abstracts.R` then imputes `NA` session types to `Oral` before
filtering out `Video`. In the current data no row is `NA`, so the imputation is
inert, but it would silently admit an untagged video if the TOC scrape were to
fail for a congress.

**The headings miss videos.** Two reviewers wrote "video" beside 149 abstracts that stand
under an oral heading: 5 of 2018, 44 of 2019, 43 of 2020 and 57 of 2021. The principal
investigator ruled on 2027-01-01 that they are not part of the study.
`exclude_videos()` takes them out by the list in
`data/saved_inputs/video_presentations.csv`, which also says what each had counted as: 8
published, 110 not published, 31 without an outcome.

That came after the first results were known, so the change is reported with both
results: [RESULTS.md](RESULTS.md#what-leaving-out-the-videos-changed). Two things remain
uncertain. The notes of the two reviewers are the same word for word, so they are one
look rather than two. And the log holds a person's decision on only 9 of the 572
abstracts of 2012 to 2017, so a video of those years would not have been noticed. One title points to
one: AAGL2012_063, "Case Report, Surgical Video and Discussion". When a new note says
"video", `tests/testthat/test-video_exclusion.R` fails until it is ruled on.

No `Poster` row exists in the parsed data — consistent with
§5, the listing never reaches the poster sections.

---

## 8. The 24 unresolved abstracts

The algorithm was not sure of any of them, 21 `probable` and 3 `possible`, and no person
has looked. They come from 2012 to 2017 and need a reviewer.

Treated as unpublished they would give 179/957 = 18.7%; treated as published, 203/957 =
21.2%. The reported figure removes them from the denominator, which is the standard
available-case treatment and assumes they are missing at random with respect to
publication status. They are older than the rest (p = 0.009), and nothing else sets them
clearly apart. See [STATISTICAL_ANALYSIS.md](STATISTICAL_ANALYSIS.md#missing-data).

See [ADJUDICATION.md](ADJUDICATION.md) for the full decision accounting.
