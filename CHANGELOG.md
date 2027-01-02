# Changelog

All notable changes to this project are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).
This project does not publish versioned releases; entries are dated by the work
they describe. `NEWS.md` carries the same history with fuller narrative, and
`docs/technical_appendix.Rmd` carries the methodological detail.

## [Unreleased]

**The headline is 179 of 933 (19.2%).** It was 170 of 1,051 (16.2%) until 2027-01-01, with
149 videos in the study, and 162 of 933 (17.4%) before 17 rulings were entered the same day.
The papers that the later searches found still wait for rulings.

### Added: the senior author's experience

- `R/02g_senior_author_papers.R` counts the papers that each abstract's last author had in
  PubMed before the congress, and `R/06g_senior_author.R` adds that to the logistic model,
  beside the main one. 13.8% of talks became a paper when the senior author had no earlier
  paper, and 22.5% with more than 60 (p = 0.013). Not clear for 2018 to 2023 alone
  (p = 0.35). Randomized trials: unchanged (appendix A34).
- New functions: `fetch_senior_author_papers()`, `estimate_senior_author_effect()`,
  `write_senior_author_sentence()` and `draw_senior_author_figure()`.

### Changed: the 17 matches of 2026-12-25 are entered

- **17 abstracts that the principal investigator ruled published are now counted**
  (appendix A27). The published go from 162 to 179 and the rate from 17.4% to 19.2% (95% CI
  16.8 to 21.8). Median time to the paper: 13.6 months (was 13.7).
- **The difference between US and other abstracts is gone** (−3.6 points, p = 0.20, was −6.3,
  p = 0.020). The difference by the first author's gender is larger (−7.0 points, p = 0.008,
  was −5.4, p = 0.034), and is at p = 0.057 with a level for each congress. Randomized trials:
  +15.8 points (was +14.5).
- 2018 to 2023 alone gives 30.1%, and 2012 to 2017 gives 11.5%.
- `keep_independent_reviews()` is new. It leaves the rulings out of the agreement between
  reviewers, because they were made with the reviewers' answers in view. That result is
  unchanged.
- The tables from before the rulings are in `docs/results_before_rulings/`. The comparison
  with and without the videos uses them, so that it shows one change at a time.
- Every table, figure, document and both manuscripts are updated.

### Added: the manuscript has an abstract, a discussion, a conclusion and references

- `docs/abstract_results_section.Rmd` is now a complete draft. Its references are in
  `docs/references.bib`, made from the PubMed records, in the AMA style
  (`docs/american-medical-association.csl`, from the Citation Style Language project,
  CC BY-SA 3.0).
- Claims that did not hold are corrected. An earlier study had counted AAGL's 2018 talks
  (72 of 205, 35.1%), so "no prior study" is gone. The test against the 50-abstract list is
  replaced by what the reviewers accepted (F26). The data are no longer called deidentified,
  because they hold the names of the abstracts' authors.
- The rate is also given for 2012 to 2017 (11.5%) and 2018 to 2023 (25.7%, and 30.1% with the rulings above), because
  reviewers looked at 9 of 572 abstracts of the first period and 370 of 385 of the second.
- The main text went from about 5,000 to 2,800 words. Detail on the searches, the scores and
  the model checks stays in the technical appendix, and nine limitations became five.
- `tests/testthat/test-manuscript_sections.R` checks the sections, the references and that
  the corrected claims stay out.

### Changed: the videos are left out

- **149 abstracts that two reviewers marked as videos are out of the cohort**, on the
  principal investigator's ruling of 2027-01-01 (F27, appendix A33). The cohort goes from
  1,106 to 957, the denominator from 1,051 to 933, and the published from 170 to 162.
- Two differences between groups are newly below p = 0.05: US against other countries
  (−6.3 points, p = 0.020, was 0.051) and male against female first authors (−5.4 points,
  p = 0.034, was 0.068). Neither holds up in the stability checks. Nothing lost
  significance. Randomized trials: +14.5 points (was +15.6).
- `data/saved_inputs/video_presentations.csv` names the 149. `exclude_videos()` in
  `R/utils_videos.R` takes them out in `02`.
- The results with the videos are kept in `docs/results_with_videos/`, and
  `scripts/compare_with_videos.R` compares them with the present ones.
- Figure 1 is drawn again by `draw_inclusion_flow()` in `R/utils_flow_chart.R`. It gives
  a reason for every exclusion, and its numbers are saved in `output/flow_counts.csv`. The
  chart of match classes is drawn with ggplot2. The packages `flowchart`, `DiagrammeR` and
  `webshot2` are no longer needed.
- Aim 4 counts only abstracts of the study. The PubMed rows had held 636 of an older cohort
  and the videos.
- The models saved in `data/processed/` are made again with the tables.
- The data of the review app no longer hold the videos. The live app needs a deploy.
- `tests/testthat/test-video_exclusion.R` guards all of this.

### Found, not changed yet

- **Videos of 2012 to 2017 may still be in the study.** A person has decided on 9 of those
  572 abstracts, and the title of AAGL2012_063 suggests a video (F27).
- **The gold standard was made by a computer search, and it misses papers.** 10 of its 12
  "false" matches have a credited paper. The sensitivity, specificity and predictive
  values should not be quoted. The manuscript called it "manually verified" (F26).
- None of the 24 abstracts without an outcome has been seen by any person.

### Documentation

- `README.md` shows the chances by group, says where to start, and names every document.
- `docs/DECISIONS_PENDING.md` opens with its 20 questions in plain words, the 7 that need
  a ruling first. Reasons that were out of date are corrected. One said that the model
  leaves out 2017 and 2018, which it does not.
- `docs/PIPELINE.md` has every step with its script, a simpler picture, and the steps
  that were missing. `docs/REPRODUCIBILITY.md` starts with what to run.
  `docs/FAILURE_MODES.md` starts with the state of each entry. `docs/VALIDATION.md` says
  what is protected and what is not. `docs/GLOSSARY.md` explains the statistics.
- `docs/ADJUDICATION.md` and `docs/MATCHING_ALGORITHM.md` still described the decision
  rules from before 2026-09-05. Bounds of 16.1% and 21.1% are corrected to 15.4% and
  20.3% in two places.
- No document names a line number any more. Many pointed at the wrong line.
- `tests/testthat/test-docs_drift.R` checks links, the list of documents, the ranges of
  sections and failure modes, the sizes of the two main tables, that `RESULTS.md` shows
  every figure, and that `PIPELINE.md` has every step.

### Fixed

- **A fresh copy gives 170 of 1,051.** It gave 172, because the dates of the papers were
  in a file that is not in git. They are now in `data/saved_inputs/linked_papers.csv`,
  and `06` stops when a credited paper has no date (F18).
- `02` no longer loses the 387 abstract texts that were fetched once (`02f`).
- A missing year in the first row no longer stops `05` and `06` (F25).
- `aim4_strategy_performance.csv`, Table 4 and figure S2 count the published papers of
  each search again. The record they used was lost in April. First author: 84 becomes
  100 of 170. Author anywhere: 59 becomes 95. Last author: 31 becomes 41. CrossRef and
  OpenAlex now also count papers by DOI.
- `fidelity_checks.csv` has all 212 matched pairs. It had 210.
  The share of titles that changed becomes 65.6%, from 65.2%.
- `scripts/rebuild_candidate_pool.R` works in a fresh copy.
- `build_date_filter()` joined its exclusions with `AND NOT`. PubMed ignores that
  `NOT`, so a new search would have returned only letters, comments, editorials
  and errata. It now uses `NOT`, and a test checks every query. The committed
  candidate pool was not searched with the faulty filter. See
  `docs/FAILURE_MODES.md` F21.
- `R/03b_search_crossref.R` discarded papers its own searches had found. It
  removed every regular JMIG paper of 2012 to 2023 as if it were the congress
  supplement, and skipped a paper that was already a candidate for a different
  abstract. Of 32 papers reviewers linked by hand, 27 had been found and lost
  this way. The step is now `merge_candidate_source()` in
  `R/utils_candidate_merge.R`. See `docs/FAILURE_MODES.md` F20.
- `search_openalex()`, `search_europmc()` and `search_semantic_scholar()` no
  longer drop JMIG papers by year.
- `is_supplement_article()` recognises the 2015 supplement, which PubMed records
  as issue `6S`.

- The model with a level per congress now runs to its end. Older versions of `lme4`
  stopped slightly early: the interval for randomized design becomes 1.68 to 4.57, from
  1.69 to 4.56. The likelihood worked out by hand gives the same.

### Added

- **`reproduce.R`** rebuilds every result in a copy and compares it with the saved one.
  The workflow `reproduce` runs it on every push. See appendix A32.
- `scripts/update_saved_inputs.R` fetches what new rulings need and never changes a
  saved row.
- `R/06f_publication_sources.R` and `draw_source_chart()`: an UpSet chart of where the
  published papers were found.
- `report_publication_chances()` writes the sentences and figures for the Results
  section from the logistic model, as chances in percent. Both manuscripts read them.
- `R/06e_publication_models.R`: chances (`marginaleffects`), a model with a level for
  each congress (`lme4`) and a curve for the number of authors (`rms`). See A31.
- `search_openalex_by_author()` and `run_openalex_author_search()` in
  `R/utils_openalex_author.R`, called by `03b`. They search OpenAlex's author
  field through `openalexR`, which the old text search never reached. On the 202
  abstracts with a known paper the first-author search found 187, against 45. A
  request that OpenAlex refuses is retried on the next run and is never recorded
  as "nothing found". Results are in
  `data/processed/openalex_author_candidates.csv`.
- `openalexR` 3.1.2 in `renv.lock`.
- `tests/testthat/test-candidate_merge.R` and
  `tests/testthat/fixtures/dropped_publications_hall_of_shame.csv`, which holds
  the 27 lost pairs and three supplement records that must stay out.

### Changed

- `00_run_all.R` searches again only with `AAGL_REFRESH=true`.
- **`n_authors` counts all authors.** ScienceDirect cuts a list at five names, so 336
  lists were incomplete. `R/02e_full_author_counts.R` takes the full counts from
  OpenAlex, and `06` and `07` use them for the cut lists. Every model, Table 1, Table
  3, figures 5, 7 and 8 and the diagnostics figure are re-run. See appendix A30.
- **The team-size finding does not hold.** OR per author 1.262 (p = 0.003) becomes
  1.056 (p = 0.121), HR 1.218 (p = 0.006) becomes 1.044 (p = 0.155), and bootstrap
  retention falls from 88.6% to 33.4%. Randomized design stays: HR 1.991 becomes
  2.090, OR 2.441 becomes 2.532.
- "Randomized trials were published sooner" is corrected to "more often". Among
  published abstracts the median time is 13.8 months for trials and 13.6 for others.
- `docs/RESULTS.md` opens with the statement that 16.2% is not the final rate.
- The diagnostics figure no longer shows an AIC difference for the stratified model,
  which cannot be compared with the others.
- Two expected test failures are settled. 20 remain.

### Documentation

- `README.md` is rewritten for a reader who is new here: the answer, how the study
  works, how to run it, and a guide to the documents by question. Its detailed
  results are now in `docs/RESULTS.md` and its limitations in
  `docs/LIMITATIONS.md`.
- The quick start installs from `renv.lock`, and says that a fresh copy gives 172
  and 16.4% because one file is too large for git.
- `scripts/rebuild_candidate_pool.R` needs an existing pool to repair. The documents
  that recommended it for a fresh copy are corrected.
- New: `docs/GLOSSARY.md`, `CONTRIBUTING.md`, and `docs/REVIEWER_GUIDE.md`, which
  replaces `docs/reviewer_email.md`.
- Every helper function now describes each argument and what it returns, and
  `test-function_docs.R` requires it. `docs/FUNCTION_REFERENCE.md` lists them by
  file and shows which scripts and tests use each function.
- Every script opens with what it does, reads, writes and needs, and how to run
  it. `tests/testthat/test-script_docs.R` compares each header with the files named
  in the code. `docs/SCRIPT_REFERENCE.md` is generated from the headers by
  `scripts/build_script_reference.R`.
- `docs/pipeline_manifest.yml` had about 90 wrong or missing inputs and outputs.
  It is corrected, and the same test compares it with the code. The test also
  fails on a broken link between documents, and on a test file that
  `docs/VALIDATION.md` does not list.
- `docs/PIPELINE.md`, `docs/SOURCE_OF_TRUTH.md`, `docs/REPRODUCIBILITY.md` and
  `docs/DATA_INVENTORY.md` no longer say that the demographics merge is missing
  from the pipeline, that the candidate pool is stale, or that there is no
  lockfile. All three were fixed in September.
- `docs/FAILURE_MODES.md` F23: `gs_dedup_sheet()` in the review app would lose
  columns of the decision log if it were called. Nothing calls it.
- `.Renviron.example` names every key that the code reads.
- Every function is documented. 68 of 215 had no comment. The 74 shared functions
  now state every argument, what they return and what they import, with at least
  three worked examples each. Apart from the PubMed filter above, the code of
  the 98 existing R files is unchanged.
- `docs/FUNCTION_REFERENCE.md`, a guide to every function, generated by
  `scripts/build_function_reference.R`.
- `scripts/function_docs_tools.R` and `tests/testthat/test-function_docs.R`. The
  test holds every function to the standard and runs the examples, so an example
  cannot show output the code does not return.
- Corrected statements that did not match the code: the similarity example of
  `jaccard_similarity()` (0.5, not 0.44), `is_title_line("O-042")` (FALSE), which
  signal wins in `is_us_affiliation()`, the empty result of `search_abstract()`,
  the value of `build_contract_agent()`, and the order of the rules in
  `assign_final_published()`, where a person's `no_match` outranks `definite`.
- `docs/FAILURE_MODES.md` F22: 14 abstracts from US hospitals such as Beth Israel
  are coded as foreign. Not fixed here.

## [2026-12-26] - December rulings, congress dates, and why a clean clone says 172

No committed result changes in this entry. The headline stays 170 of 1,051
(16.2%).

### Added

- `docs/pending_adjudications.csv`: 29 PI rulings dated 2026-12-25, 17 of them
  matches that the decision log does not hold yet. Entered, they give 187 of
  1,051 (17.8%, 95% CI 15.6-20.2).
- `R/utils_pending_adjudications.R` with `compare_rulings_to_log()` and
  `project_pending_adjudications()`, and
  `tests/testthat/test-pending_adjudications.R`. The test goes red once a ruling
  reaches the decision log while the file still calls it pending.
- `tests/testthat/test-congress_dates.R`, and an entry in
  `tests/expected_failures.yaml` for the 2022 congress date. The manifest holds
  22 entries.
- Technical appendix A27 (the rulings and the rules behind them), A28 (congress
  dates) and A29 (the clean-clone result).
- Seven rows in `docs/manuscript_claims.csv`, covering the production Cox model,
  the logistic model, bootstrap retention and the pending matches.
- `assertthat` in `renv.lock` and the CI package lists.

### Found, not fixed

- `config.yml` dates the 2022 congress 2022-11-06. It opened on 2022-12-01, so
  2022 intervals run about 0.8 months long. No abstract changes outcome. The
  overall median stays at 13.6 months and the lower quartile would move from 5.7
  to 5.0. Registered as a decision, because correcting it moves reported
  figures.
- The `tests` workflow is switched off on GitHub for inactivity, so the nightly
  run has stopped. `R-CMD-check` still runs the full suite on pull requests.
- Both gaps in the analysis are entered in `docs/FAILURE_MODES.md` as F18 (the
  missing candidate pool) and F19 (the congress date).

### Fixed

- The 2026-09-09 claim that the committed outputs are stale. They are current.
  A clean clone lacks the gitignored `pubmed_candidates.csv`, so `06` cannot
  date two pre-congress papers and counts them, giving 172. README, appendix
  A26.6, `REPRODUCIBILITY.md`, `scripts/completion_report.R` and
  `scripts/regen_ph_diagnostics.R` are corrected.
- `docs/abstract_results_section.Rmd`. The Results never stated the headline
  rate. A 19.2% rate was called consistent with the Cochrane 37.3%. The primary
  outcome was described as definite plus probable matches. A limitation said
  that 2017 and 2018 were nearly absent from the logistic model, when 178 of
  their 185 evaluated abstracts are in it with a missing sample size entered as
  zero. Subspecialty shares of matched abstracts were presented as publication
  rates. The R version came from the machine rendering the document.
- `docs/aagl_abstract_programmatic.Rmd`. The conclusion named multicenter
  collaboration as a primary predictor (OR 1.56, p = 0.168), and the Results
  described declared funding as a model term. The committed `.docx` still
  carried 178 published and 16.9%.
- README figures left over from earlier fits: the Cochrane rate, the Cox and
  time-varying estimates, bootstrap retention, leave-one-congress-out counts,
  gender denominators, the bounds for unresolved abstracts, shared publications,
  and the alt text of Figures 7, 8 and S1. It also said that Figure 5 shows the
  remediated Cox model, when it draws the original fit.
- `docs/abstract_results_section.html`, last rendered in April, is rendered again
  from the current source.
- The same figures in `COHORT_ASSEMBLY.md`, `ADJUDICATION.md`,
  `STATISTICAL_ANALYSIS.md`, `OUTCOME_DEFINITION.md`, `RESULTS_PROVENANCE.md`,
  `VALIDATION.md`, `DATA_DICTIONARY.md`, `AUTHOR_ENRICHMENT.md`,
  `MATCHING_ALGORITHM.md`, `METHODOLOGICAL_HISTORY.md` and
  `pipeline_manifest.yml`, most of
  which still quoted 178 and 16.9%.

## [2026-09-09] - PH diagnostics for any number of violators

### Fixed

- `R/utils_ph.R` replaces a reporting defect that no test could see. The old
  code built two sensitivity fits, reported the global Schoenfeld p of the
  first, and labelled it with a description of the second, so the committed
  artifact paired `time_varying:n_authors;strata:is_us_based` with a p computed
  from a model that stratified on both. There was no production model applying a
  type-appropriate rule per violator, and no model comparison at all.
- The manuscript was reading `aim2b_cox_regression.csv`, the ORIGINAL fit whose
  PH assumption is violated, and reporting its hazard ratios as the study's
  results. It now reads the production model and states that a stratified
  covariate has no constant hazard ratio.
- `pretty_term()` silently failed on violator names: `cox_label` is keyed on
  coefficient names (`is_us_basedTRUE`) while `cox.zph` reports variable names
  (`is_us_based`), so violators printed raw in the prose.

### Added

- `scripts/ph_diagnostics_figure.R` and `output/figures/ph_remediation.png`,
  carried in the README. The figure makes one thing visible that the table
  hides: the time-varying fit has no Schoenfeld p because `cox.zph` rejects
  `tt()` terms, which is an absence with a reason rather than a failed model.
- `scripts/completion_report.R` prints the repository's state from artifacts
  rather than from prose, including the blockers.
- `docs/technical_appendix.Rmd` A26 documents the registry, the `cox.zph`
  constraint, what each of the four models is for, and what this did not fix.

### Changed

- README limitation 0 records that the committed analytic outputs are not
  reproducible from the committed inputs: re-running gives 172 published and
  16.4% against the committed 170 and 16.2%. Unresolved, and a PI decision.

## [2026-09-07] - Two sampling frames, documented and illustrated

### Added

- `scripts/cohort_frame_composition.R`, `output/cohort_frame_composition.csv`
  and `output/figures/cohort_frame_composition.png`. The finding that the cohort
  is two sampling frames existed only in conversation; this makes it a
  reproducible artifact and a two-panel figure carried in the README.
- `docs/technical_appendix.Rmd` A25. A14 established that ingestion stops
  mid-block and A23 measured what the truncation does to the rate; neither
  noticed that the truncation does not apply to every congress. Ten are
  front-truncated at 13.8% and two are complete censuses of their oral block at
  30.7%, so the pooled 16.2% averages two incompatible frames. A25 also records
  why weighting cannot repair it -- the unobserved abstracts are identified by
  programme position, the rate varies with that position, and the size of the
  unobserved set is unknown, so there is no sampling mechanism to model.

### Changed

- README carries the frame composition figure and table beside the existing
  cohort charts, so a reader meets the caveat with the headline rather than
  three documents later.
- The README test badge read "900 passing, 4 failing" and had been stale for
  some time. It now reads 1,870 passing with 21 registered expected failures,
  which is what the suite gate reports.

## [2026-09-07] - Acquisition gate for the supplement PDFs; A24

### Added

- `R/utils_acquisition.R` and `scripts/acquire_supplements.R`, covering steps 2
  and 3 of the boundary-recovery mandate. The recovery turns twelve PDFs into
  twelve numbers no reader can check by eye, so the identity of the inputs is
  part of the evidence rather than housekeeping. The gate rejects HTML saved
  with a `.pdf` extension (a saved paywall or login page has a plausible size
  and a plausible name and parses to nothing), zero-byte files, unreadable
  files, filenames carrying no congress year, identical bytes assigned to two
  years, any missing congress, a missing 2022 or 2023 validation control, and
  manifest rows with no recorded `source_url`. It reports every problem rather
  than the first, and exits non-zero.
- The manifest is written even when the gate fails, because its blank
  provenance columns are what a human fills in; provenance already typed is
  carried forward by `sha256`, so re-downloading a file that changes its bytes
  correctly loses its old provenance rather than inheriting it.
- 18 assertions cover the failure modes directly, including the one that would
  otherwise look like success: the same download saved under two years produces
  two identical boundaries and reads as agreement between congresses.
- Nothing in the frozen code path changed. Cohort logic, parser rules,
  page-boundary semantics and adjudication criteria are untouched, so step 4's
  requirement to run `scripts/extract_session_boundaries.R` unchanged against
  the complete set remains literally satisfiable.

- `docs/technical_appendix.Rmd` A24 records three corrections from 2026-09-06
  that had been stated only in conversation. They were asked to be preserved as
  evidence the pipeline falsifies assumptions rather than supporting the initial
  story, and that is only checkable if they sit with the supporting evidence:
  the 7,711 "discrepancy" that was not one and exposed a reproducibility gap
  instead; the recent-year detection-artifact hypothesis that testing did not
  support and which was abandoned rather than kept as a caveat; and the
  ScienceDirect 403, which is an anti-scraping block *and* an entitlement wall
  rather than only the former. Two of the three corrected assertions this
  project had itself made.

## [2026-09-06] - The oral/video boundary, ready for the PDFs

### Added

- `R/utils_toc.R` and `scripts/extract_session_boundaries.R`. Ten of the twelve
  congresses are truncated: for 2012-2021 every captured record carries an
  "Oral" heading, so abstraction stopped inside the oral block and an unknown
  number of orals were never ingested. Crossref holds every supplement item with
  its page but no session type. The one missing number per congress -- the page
  where orals end -- is printed in the supplement's own table of contents, and
  that is what these read.
- The text parsing is separated from the PDF reading so it can be tested on
  character vectors; 25 assertions cover the heading variants that actually
  occur ("Video Sessions" in 2022, "Video Presentations" in 2023), sessions
  split across repeated headings, cross-references in running text that look
  like headings, and the case that matters most -- an unrecognised format
  returns zero rows rather than a plausible single block, so a caller can tell
  "parser failed" from "supplement has one session".
- The driver validates itself before it is believed. 2022 and 2023 are ground
  truth, because the web scrape ran past the end of their oral blocks into
  video: oral ends S36 and S26 respectively. If the parser cannot reproduce a
  boundary where the answer is known it writes nothing and exits non-zero, on
  the principle that it must not be trusted where the answer is unknown.
  Verified end to end on synthetic PDFs in both directions.
- `pdftools` was already in the lockfile and `R/utils_pdf.R` already carries a
  section-header state machine, so nothing new is required. `data/raw/` is
  empty; the work is ten downloads.

## [2026-09-06] - The Elsevier API route, tried rather than assumed

### Added

- `scripts/elsevier_api_probe.R`. A23 records that the cohort cannot be
  completed because ScienceDirect returns HTTP 403. That 403 came from scraping
  the HTML listing with rvest, so the obvious next move was Elsevier's official
  API, which the repository had never called: there was no `api.elsevier`,
  `elsapy` or `rscopus` anywhere in it.
- Tried, with a self-service key on a personal network. `serial/title` and
  `search/scopus` return 200; `search/sciencedirect` and `metadata/article`
  return 401 AUTHORIZATION_ERROR; full-text article retrieval returns 403
  AUTHENTICATION_ERROR. The key authenticates and is Scopus-entitled but has no
  ScienceDirect entitlement.
- Scopus is separately useless here, which is the more decisive finding: it does
  not index the congress supplement at all. Both known 2022 supplement DOIs
  return zero records, and a volume query returns only regular articles on
  numbered pages. No amount of entitlement changes that.
- The script exists so the attempt can be repeated rather than re-argued.
  Elsevier entitlement is commonly IP-bound, so the same key may succeed inside
  an institutional network; the script says so and reads `ELSEVIER_INSTTOKEN`
  if the library issues one. The key itself lives in `.Renviron`, which is
  gitignored, and appears nowhere in the repository.

## [2026-09-06] - A Limitations section, and the numbers behind it

### Added

- `## Limitations` in `docs/abstract_results_section.Rmd`. The manuscript had
  no Limitations section at all. Five constraints are now stated as measured
  quantities rather than generic caveats, every figure derived at knit time:
  the truncated non-random cohort (1,154 of 7,711 supplement items, position
  odds ratio 0.607, p = 0.080); coverage that varies from 11.2% to 25.0% across
  congresses, so year-to-year comparisons span different fractions of
  differently sized meetings; two congresses that contribute almost nothing to
  the model; a numerator counted per abstract rather than per paper; and the
  pre-congress rule.
- `scripts/cohort_coverage_by_year.R` and `output/cohort_coverage_by_year.csv`.
  The 1,154-of-7,711 figure was only derivable from
  `data/cache/crossref_supplements/`, which is gitignored, so a reviewer could
  not recompute the central limitation of the study. The per-year counts are now
  a tracked artifact the manuscript reads.

### Changed

- README states what "supplement item" means: a Crossref record whose `page`
  begins with `S`. The November publication-date window used to retrieve them
  also returns 526 regular articles across the twelve years, so an unfiltered
  count of the same query gives 8,237 and does not reproduce 7,711. The number
  was correct; the filter that defines it was recorded only in a detection note
  three documents away.
- The `expected_failures.yaml` entry for covariate missingness named the wrong
  remedy. It offered "improve sample-size extraction for the affected
  congresses", but `abstract_text` is empty for 100% of 2017 and 2018 and for no
  other year, and `affiliation_raw` is empty for exactly the same two years:
  those congresses use a third supplement markup format, the same gap that hid
  affiliations until 2026-09-04. There is no text to extract a sample size from,
  so the parser has to be fixed first. The entry now says so and quantifies the
  cost: 12 of 90 and 7 of 95 evaluated abstracts reach the model.

## [2026-09-05] - One Figure 1

### Removed

- `R/strobe_flow_diagram.R` and its `output/figures/strobe_flow.{png,pdf,svg}`.
  It was a third flow-diagram generator, documented as superseded since
  2026-09-01. It was absent from `00_run_all.R` and its outputs were gitignored,
  so nothing produced it and nothing read it. Regenerating the lockfile dropped
  `DiagrammeRsvg` and `rsvg`, which no other file used -- confirmation after the
  fact that the script was genuinely dead rather than merely quiet.

### Changed

- `output/figures/figure1_flow_diagram.png` and `figure1_flow_data.csv` are now
  `classification_tiers.png` and `classification_tiers.csv`. Two artifacts were
  named `figure1_*`, so a reader citing "Figure 1" could land on either.
- The tier view was renamed rather than deleted, because the two are not
  duplicates: the STROBE chart shows the outcome chain (1,106 -> 1,051 -> 170
  published), and this shows the algorithmic classification tiers (131 definite,
  81 probable, 142 possible, 39 pre-conference top candidate, 713 no match),
  which the chart does not. The ambiguity was in the name, not the content, so
  the name is what changed. It now carries no figure number, because it is not a
  numbered figure in the manuscript.
- README, `SOURCE_OF_TRUTH.md`, `DATA_INVENTORY.md`, `PIPELINE.md`,
  `RESULTS_PROVENANCE.md`, `pipeline_manifest.yml` and both data inventories
  follow the rename. The README now states which figure is Figure 1 and why the
  companion is not a second one.

### Added

- Three guards in `test-figure1_flow_contract.R`: exactly one `figure1_*`
  artifact exists, figure numbers are `1..n` with no gaps or repeats, and the
  retired generator is gone with nothing calling it. Mutation-tested -- a
  returning `figure1_flow_diagram.png` and a duplicate `figure3_` are each
  caught by name. Nothing previously checked the numbering, which is how a
  second Figure 1 became possible.

## [2026-09-05] - Figure 1 is now checked by CI

### Added

- `R/utils_flow_counts.R` with `derive_flow_counts()`, and
  `tests/testthat/test-figure1_flow_contract.R` (21 assertions). Nothing in CI
  could previously catch a wrong number in Figure 1. `R/strobe_flowchart.R`
  asserted its own arithmetic, but it runs only from `00_run_all.R`, which CI
  does not run because the full pipeline needs gitignored caches. The existing
  coverage in `test-cycle05_flow_fidelity_tables.R` tested a re-implementation
  of those assertions against synthetic tuples, which proves the copy is
  self-consistent and nothing about the figure. And the figure itself is a
  tracked PNG whose numbers live in pixels, so it could depict a cohort the
  data no longer describes with the whole suite green.
- The derivation is now shared: `strobe_flowchart.R` calls the same function
  the tests do, so CI exercises the real thing rather than a copy, and a test
  guards against reinstating a private copy inside the script.
- The four inputs are all tracked, so the contract genuinely runs in CI instead
  of skipping. Mutation-tested: flipping one abstract to published is caught by
  name (`published = 171`, `not_published = 880`), and a figure ten minutes
  older than its data is caught with the command needed to fix it.
- The README's Figure 1 alt text carries seven typed numbers. `test-docs_drift.R`
  covered the headline rate and denominator; the flow breakdown -- 881 not
  published, 839 with no qualifying publication, 42 pre-congress -- was covered
  by nothing, and a typed number is exactly what goes stale after a cohort
  decision. It is now checked against the derivation.

### Notes

- Prior art was surveyed before building this. The `flowchart` package used
  here, plus `dtrackr` and `vtree`, all generate diagrams from data, which
  removes typed numbers from the figure but asserts nothing about them.
  IntoValue, the closest prior study design and already cited in Methods,
  reports its cohort counts in prose with no automated verification. No
  established pattern for testing participant-flow counts was found, so this
  contract is written against the study's own arithmetic.

## [2026-09-05] - One YAML reader across the repository

### Changed

- All 45 YAML read sites now call `yaml::yaml.load_file()`. This is a
  consistency change with no behaviour change, and it is worth being explicit
  about why, because it arrived attached to a claim that is not true: an audit
  reported that `yaml::read_yaml()` fails or warns on non-ASCII UTF-8 under a
  standard R locale. It does not reproduce. The two readers return
  `identical()` output for every config and manifest the repository ships --
  `config.yml`, `config/ci_contract.yml`, `config/data_contract.yml`,
  `tests/expected_failures.yaml`, `tests/expected_skips.yaml` and
  `docs/estimand_baseline.yml` -- and five of those six contain non-ASCII
  bytes. No parsing defect was fixed here, because none was found.
- The change is still worth keeping for a smaller reason: one reader means a
  reader-specific quirk, if one is ever genuinely found, has one place to be
  fixed rather than 45. Three call sites the audit missed are included --
  `scripts/estimand_drift_report.R` and `tests/testthat/test-estimand_drift.R`
  called the unqualified `read_yaml()` -- since a partial conversion would have
  left the repository mixed and accomplished nothing.

### Added

- `tests/testthat/test-yaml_reader_consistency.R`. A standardisation that
  nothing enforces drifts back, so this fails if any source file reintroduces
  `read_yaml`, and separately asserts the two readers still agree on every
  shipped config -- if that assertion ever fails, the choice of reader stops
  being cosmetic and needs investigating. It also pins that `write_yaml`, which
  has no `yaml.load_file` equivalent, survived the search-and-replace.

## [2026-09-05] - Unapproved-skip reporting fixed; F17 narrowed

### Fixed

- `tests/run_suite_gate.R` crashed with "subscript out of bounds" on exactly
  the case the skip guard exists for. The reason lookup is a named character
  vector, and `reasons[[k]]` throws for a key it does not hold, so an
  unapproved skip errored out before reaching the `[NOT APPROVED]` branch,
  which was unreachable dead code. The guard itself held -- an uncaught error
  still exits non-zero, so nothing unapproved ever passed CI -- but the
  operator was handed an R error instead of the name of the offending test.
  The reporting is now `gate_skip_report()` in `tests/gate_rules.R`, unit
  tested against synthetic skip sets, including the mixed case where an
  unapproved skip appears alongside approved ones.

### Changed

- `docs/FAILURE_MODES.md` F17 and the matching entry in
  `tests/expected_failures.yaml` described three shared PMIDs across six of 178
  numerator rows. Two of the three remain, across four of 170 rows: the
  numerator covers 168 distinct papers. The third, 38906210, resolved itself
  when the reviewer `no_match` rule removed `AAGL2021_030`, and the
  branch-order asymmetry F17 cited as outstanding is now fixed.
- F17 now separates the reviewer disagreement from the `AUTO` prefills. Four
  abstracts carry `definite` alongside `no_match` and three are still counted
  published, but those three have no human review row -- the `no_match` is an
  algorithm prefill, not a verdict. Only `AAGL2021_030` had named reviewers.
  Counting all four as reviewer overrides overstates the disagreement fourfold.

## [2026-09-05] - Cohort truncation measured, not just recorded

### Added

- `scripts/cohort_truncation_bias.R` and `output/cohort_truncation_bias.csv`.
  The existing audit measured the SIZE of the truncation, 1,154 of 7,711 items.
  Size is not consequence: whether a 15% sample biases the rate depends on
  whether the captured items differ from the rest, and the captured set is not
  a random sample. It is the first N pages of each supplement in printed order.
- Appendix A23 records what the truncation does to the estimate and which
  sources were tried for closing it.

### Note

- **The bias has a direction.** Within the captured window, publication rate
  falls across position quintiles (19.0, 16.2, 19.5, 11.0, 15.2), odds ratio
  0.607 at p = 0.080 adjusted for congress year. Not significant, not nothing:
  read as a direction, later pages publish less, so 16.2% is more likely an
  over-estimate than an under-estimate for a complete congress. RCTs are more
  frequent in the last captured quintile, which cuts the other way.
- **It cannot currently be closed.** ScienceDirect returns HTTP 403; no
  supplement PDFs are held; and the Crossref deposit, which is complete, public
  and already cached, carries DOI, page, title and authors but **no session
  type**. The study population is oral presentations, so a random sample of
  uncaptured items would mix orals, videos and posters with no reachable source
  to separate them. Indirect inference does not rescue it: the oral block ends
  at S36 in 2022 and S26 in 2023, but the items past the 2015 and 2019
  boundaries are titled as randomised trials, so the boundary is not
  consistently placed.
- A23.4 sets out a probe-study design: obtain session structure for one or two
  congresses, sample 150-200 uncaptured orals, run the existing pipeline, and
  compare against 16.2%. The cost is dominated by the human adjudication. Full
  re-ingestion of 7,711 items is not proposed; the videos and posters in that
  total are out of scope regardless.
- README limitation 1 now states the consequence rather than only the size.

## [2026-09-05] - is_multicenter retained as a text claim

### Changed

- **PI decision: `is_multicenter` is left as it is.** No code changed. The
  affiliation recovery made a competing definition available for the first
  time, and it was not adopted: `is_multicenter` is TRUE for 65 abstracts while
  679 name more than one affiliation, and 58 of the 65 do both, so the measures
  agree where the text is explicit and diverge where it is silent.
- The two measure different things. `is_multicenter` is a claim about study
  design; affiliation count is a fact about authorship. A single-centre study
  with a statistician from another university satisfies the second and not the
  first. Redefining would take the variable from 65 to 679 and convert a design
  measure into a collaboration-breadth measure under the same name, which is an
  estimand change rather than a measurement repair.
- The data dictionary now says what the variable actually is: a claim made in
  the abstract text, not a verified design fact, and one that under-counts.
  `docs/STATISTICAL_ANALYSIS.md` carries the same note against the results row.

### Added

- `tests/testthat/test-multicenter_semantics.R` pins the decision: it fails if
  the variable is redefined from affiliation count, if the two measures stop
  being distinguishable, or if `n_affiliations` reaches the analytical dataset
  without the documentation catching up.

### Note

- Two limitations are recorded rather than fixed. The definition under-counts,
  because a two-site study that never writes "multicentre" is FALSE; and it is
  unavailable for 2017-2018, where no abstract text survives, so those
  abstracts are FALSE by absence. That is the pattern A21 removed from
  `is_academic`. The variable is not significant in either model (HR 1.361,
  p = 0.265), so no conclusion rests on it; if one ever did, the second
  limitation would need addressing first.
- `n_affiliations` remains in `abstracts_cleaned.csv` only. The analytical
  dataset stays at 93 columns.

## [2026-09-05] - Affiliation covariates derived from affiliations

### Changed

- **`is_academic` and `is_us_based` are derived from the author affiliation
  instead of abstract body text.** Neither had ever read an affiliation: the
  affiliation branch of each rule never fired because of the parser defect, so
  both fell through to the abstract body, where the academic pattern matched
  "residency", "fellowship" and "tertiary center" and the US pattern matched
  any state name anywhere in the text. Against real affiliations the two
  proxies agreed 54.1% and 52.7% of the time.
- **The academic finding does not survive.** HR 0.649 (p = 0.013) becomes 1.097
  (p = 0.587); bootstrap retention falls from 47.4% to 5.6%. Reported for three
  refits as "academic affiliation is associated with slower publication", it
  was an artefact of a proxy that agreed with its construct about as often as a
  coin. It should now be reported as no evidence of an association.
- `is_us_based` reverses direction, 1.354 to 0.787, and remains non-significant
  either way. `is_rct` and `n_authors` were never affiliation-derived and
  survive at 93.2% and 88.6% retention.
- The publication rate, denominator and time to publication do not change.

### Added

- `data/processed/abstract_affiliations.csv`, the union of institution strings
  per abstract. Per-author linkage needs a refid the 2017-2018 ScienceDirect
  format does not emit and reaches 55% of the cohort; abstract-level covariates
  do not need that link and this reaches **1,092 of 1,106 (98.7%)**, including
  2017 and 2018 at 100%.
- `n_affiliations`, the count of distinct institutions per abstract: mean 2.37,
  679 abstracts naming more than one.

### Fixed

- Absence of an affiliation is now `NA`, not `FALSE`. Coding it as a negative
  filled the comparison group with unknowns and produced an era gradient that
  made an earlier attempt at this change unusable.
- `scripts/ph_diagnostics_report.R` assumed a single numeric violator. With two
  violators it selected the categorical one and silently produced no AIC or
  ceiling metrics. It now picks the first numeric violator for those, reports
  how many terms violate, and drops every violator for the "without violator"
  refit rather than one.

### Note

- **A second proportional-hazards violator.** Global p moves from 0.043 to
  0.010; `is_us_based` now violates at p = 0.005 alongside `n_authors` at
  p = 0.003. The remediation handled it unchanged, choosing by type: a log-time
  interaction for the numeric term, `strata()` for the logical one. Stratifying
  on both restores the global test to 0.607.
- `is_multicenter` is deliberately unchanged at 65. More than one affiliation
  is not a multicentre study, and redefining it as `n_affiliations > 1` would
  take it from 65 to 679 and change what the variable means. That is an
  estimand decision, not a measurement repair.

## [2026-09-05] - A human no_match supersedes the algorithm

### Changed

- **PI decision: a human `no_match` overrides a `definite` classification.**
  The branch now sits above `classification == "definite"`, extending the
  principle already used in `dedup_decisions_for_analysis()`, that a person
  outranks a prefill, one level further so that a person also outranks the
  score.
- **The numerator moves from 171 to 170** and the rate from 16.3% to 16.2%
  (95% CI 14.1-18.5). Unlike the pre-congress decision this one also moves the
  median time to publication, 13.7 to 13.6 months (IQR 5.7-22.4), because the
  abstract removed had an interval of 34.6 months.
- The rule is restricted to human decisions. Of the four abstracts counted
  published against a `no_match`, only one is human: AAGL2021_030, where R01
  recorded `no_match`, R02 recorded `match` and then `no_match` five days
  later. The other three carry AUTO rows whose notes record
  `classification=reject`, a vocabulary this pipeline no longer uses, against a
  current classification of `definite`. They are fossils of a superseded
  scoring run, and letting them override would give an old run authority over
  the current one.

### Fixed

- `assign_final_published()` needs `reviewer` to tell a human decision from a
  prefill. Joined and left in place it widened the analytical dataset from 93
  columns to 94 and tripped the documentation-drift test; it is now dropped
  again unless the caller already had it.

### Changed (tests)

- `test-cycle22_decision_log.R` required the outcome column to agree with the
  surviving decision for every abstract. Two decisions now break that on
  purpose, so it asserts the narrower contract: every divergence must be
  explained either by the pre-congress rule or by the AUTO exemption, and a
  human `no_match` counted published is still a failure. A companion test
  counts the stale AUTO rows and fails if more than the three known appear.
- The BVA gate's "definite overrides a human no_match" case is inverted, and
  two cases added: an AUTO `no_match` must NOT override, and a human
  `no_match` must not override the pre-congress rule, which is an eligibility
  test rather than a judgment about the match.

### Note

- `is_academic` bootstrap retention fell again, 50.4% to 47.4%. It now survives
  fewer than half of resamples.
- Manifest down to 21; the cycle22 decision-log entry is resolved and removed.

## [2026-09-05] - The pre-congress exclusion is absolute

### Changed

- **PI decision: a reviewer's `match` does not override the pre-congress
  exclusion.** A publication that appeared before the congress cannot be a
  conference-to-publication conversion. The test now runs as the first branch
  of the outcome cascade, ahead of both `classification == "definite"` and the
  reviewer verdict, and is applied to the print issue date of the publication
  actually credited to the abstract.
- **The numerator moves from 178 to 171** and the rate from 16.9% to 16.3%
  (95% CI 14.2-18.6). The denominator is unchanged at 1,051: an excluded
  abstract stays in the cohort counted unpublished. The median time to
  publication is unchanged at 13.7 months, because these abstracts had negative
  intervals and were already outside the time-to-event analysis. The Cox model
  gains seven observations as they become censored.
- `output/aim2_time_to_pub.csv` now reports `n_pre_congress = 0`, down from 7.
  That is the rule verifying itself.
- `R/07_make_tables.R` and `R/08_make_figures.R` adopt the settled outcome from
  the analytical dataset instead of recomputing it. They recomputed through the
  same cascade but without 06's date refresh, so after this change they would
  have disagreed with the analysis on two abstracts.

### Added

- `scripts/pre_congress_exclusions.R`. The evidence file had no producer and
  had been built by hand from electronic publication dates while the analysis
  measured from print issue dates. It now regenerates on the decided basis: 42
  abstracts, against 39 in the hand-built file, and fails if any is still
  counted as published.
- `apply_pre_congress_exclusion()` and `adopt_analysis_outcome()` in
  `R/utils_decisions.R`, and eight boundary cases in the BVA gate covering the
  congress date itself, a publication one day before it, and the two overrides
  the decision removes.
- Appendix A19.

### Fixed

- Testing `classification == "excluded"` would have missed three abstracts. Two
  carry a reviewer PMID other than the scored best candidate, so the
  pre-conference penalty had been computed against a paper that was not the one
  counted; one was scored `definite` despite its credited paper predating the
  congress by two weeks.

### Note

- `is_academic` bootstrap retention fell from 62.0% to 50.4%. Already described
  as not sampling-robust, it now survives about half of resamples and should be
  read as suggestive at most.

## [2026-09-05] - The publication date is the print issue date

### Changed

- **PI decision: the publication date is the print issue date**
  (`JournalIssue/PubDate`), for the time-to-publication interval and for
  whether a paper preceded its congress. Articles released online ahead of
  print are dated to their print issue; month-only issue dates resolve to the
  first of the month. The Methods in `docs/abstract_results_section.Rmd`
  previously said only "the publication date", which was ambiguous between two
  PubMed fields that differ by months.
- **No number changes.** The analysis already measured from the print issue,
  so the rate, the median time to publication and every model are unaffected.
  What changes is that the definition is now stated and enforced.

### Added

- `tests/testthat/test-publication_date_basis.R`. It fails if the parser stops
  reading `JournalIssue/PubDate` or assigns the date from `ArticleDate`, if the
  month-only default changes, if the Methods stop defining the date, or if any
  of the four contested pre-congress intervals stops matching issue-date
  arithmetic. The two bases differ by 1.5 to 4.9 months on those abstracts, so
  a recorded interval identifies its own provenance.
- Appendix A18.

### Known issue, not fixed here

- `output/excluded_pre_congress_publications.csv` was built from `ArticleDate`
  and is on the wrong basis. It is evidence rather than an input to any
  reported figure, so nothing downstream is wrong, but it must be regenerated
  before the branch-order question is settled: the two bases identify different
  sets, and whether that open decision concerns four abstracts or seven depends
  on it.
- Whether a reviewer `match` should override a pre-congress exclusion remains
  open. That is what moves the numerator between 178 and 174, and it is not
  decided here.

## [2026-09-05] - Single-sourced registry, and a producer for the PH figures

### Fixed

- **`docs/VALIDATION.md` still carried a hand-maintained table of the registered
  failures, stopped at three rows while the manifest holds twenty-three.** The
  README's copy went in the same-day test-governance work; this removes the
  other one. Both now link to the generated
  [`docs/DECISIONS_PENDING.md`](docs/DECISIONS_PENDING.md).
- Counts stated in prose are now written as markers
  (`<!--manifest-count-->23<!--/manifest-count-->`) and checked against the
  manifest, so they cannot silently go stale the way the tables did.

### Added

- `scripts/ph_diagnostics_report.R` and `output/cox_ph_support.csv`. The numbers
  justifying the proportional-hazards remediation (Cox frame size, the global
  Schoenfeld test with the violating term removed, the AIC of both fits, the
  Schoenfeld residual correlation, the share of the frame at the author-count
  ceiling) were computed ad hoc and typed into prose. A number with no producer
  cannot be re-derived, so nothing noticed when one stopped being true, and all
  of them had shifted at the previous refit. Seven are now registered in
  `docs/manuscript_claims.csv`.
- `tests/testthat/test-decision_registry.R`: marked counts must match their
  manifest, the generated registry must hold one entry per manifest entry and
  keep its do-not-edit banner, and a table of manifest rows reappearing in
  either document fails the suite. The guard requires a line number in the row,
  so the legitimate test inventory in VALIDATION.md is not caught by it.
- Figure S4, match classification by congress year, added to the README beside
  S2 and S3. It shows the classification mix does not drift across the twelve
  years the single search pass covered.
- Appendix A17, including the distinction the count guard exposed on its first
  run: the skip manifest holds 13 registrations while 12 skips were observed,
  and those are different quantities.

### Changed

- `docs/_meta/data_inventory_meta.csv` gained entries for `cox_ph_support.csv`
  and `output/candidate_pool_index.csv`, the latter committed earlier without
  metadata. The builder's own guard caught both.

## [2026-09-05]: CI stops counting skipped tests as coverage; cycles 17-24

### Fixed

- **A skipped test is no longer read as a passing one.** The suite gate
  classified results as `failed == 0 & error == 0`, which is true of a skipped
  test. `test-cycle15_backfill_contract.R` read the gitignored PubMed XML cache,
  so in CI it skipped, the gate counted the skip as a pass, and then reported the
  test's expected-failure entry as stale. `main` was red for two days with no
  correct fix available. `tests/gate_rules.R` now classifies skips separately,
  and `R/02b_backfill_abstract_text.R` writes `output/backfill_coverage.csv` so
  the assertion reads a committed artefact and fails identically everywhere.
- **`test-utils_classify.R` had two `test_that` blocks with the same name.** Both
  manifests key on `file :: test`, so that key was ambiguous and an entry could
  have excused a different assertion than the one it was written for.

### Added

- **`tests/expected_skips.yaml` and a skip guard.** The gate now fails when a
  test skips without an approved entry, and prints every skip with its reason.
  Enforced in one direction only: an unapproved skip fails, an approved skip
  that runs anyway does not, because the skip set is legitimately
  environment-dependent. Each entry records why it cannot run and what would
  make it run.
- **`output/candidate_pool_index.csv`**, a 1.4 MB `abstract_id`/`pmid`
  projection of the gitignored 130 MB candidate pool, covering 65,697 pairs.
  This activates seven previously inert checks, including
  `F2: every winning PMID resolves in the candidate pool`, a central pipeline
  invariant that had never run in CI.
- **`docs/TEST_GOVERNANCE.md`**, documenting the gate, both manifests, and the
  rule that authoritative gate results come from a clean git worktree.
- **`docs/DECISIONS_PENDING.md`**, generated from the expected-failure manifest
  by `R/generate_decisions_pending.R`, with a currency test.
- **Cycles 17-24 of the test-generation loop**, 165 assertions across eight
  files, completing the 24-cycle protocol. Targets: the candidate-generation
  layer, the missingness and model-stability diagnostics, congress date
  resolution, the gender resolution waterfall, `abstract_id` integrity across 36
  artefacts, the reviewer decision log, validation and match fidelity, and the
  coherence of the governance layer itself.

### Changed

- **The Shiny bundle is verified from its committed manifest.** 45 assertions
  read the gitignored 47 MB bundle and skipped in CI. `bundle_manifest.csv`
  records each source's md5 and byte count at deploy time, so a source that
  still matches it is byte-identical to its copy. Drift now produces three CI
  failures where CI previously reported nothing.
- **`test-shiny_e2e.R` is opt-in.** It contributed zero assertions everywhere
  because `shinytest2` is installed nowhere, while still appearing as a test
  file. It now requires `RUN_SHINY_E2E=true`, and a floor assertion runs in every
  environment and fails if the exclusion is unrecorded.
- **`config/ci_contract.yml` declares all three workflows and five gates.**
  `manuscript.yaml` had been undeclared since it was added. The contract test now
  also fails on a workflow that exists but is not declared, and on a declared
  gate that no workflow invokes.
- **`manifest.max_entries` raised from 20 to 24**, deliberately and with the
  reason recorded. A ratchet to bring back down as decisions close, not headroom.

### Measured

- Assertions that ran only on a developer machine: **75 to 23**. Fifty-two are
  now enforced in CI.
- Approved skips: **20 to 13**.
- Suite in a clean worktree: 56 files, 1,723 passing, 23 registered failures,
  12 approved skips.

### Open

Eight decisions were surfaced and left to the author, taking the
expected-failure manifest from 16 to 23 entries. Two touch a reported number:
four abstracts with a pre-congress publication and four with a human `no_match`
are both counted as published, in the numerator of 178. See
`docs/DECISIONS_PENDING.md`.


## [2026-09-04] — Proportional hazards resolved

### Fixed

- **The Cox proportional-hazards violation is diagnosed and remediated.** The
  global Schoenfeld test (p = 0.043) had been recorded as an open methodological
  decision since the previous day. Per-term tests, now written to
  `output/cox_ph_terms.csv`, show the violation is confined to a single
  covariate — `n_authors`, p = 0.002, with every other term between p = 0.13 and
  p = 0.84 — and that refitting without it returns the global test to p = 0.497.
  `n_authors` is fitted with a log-time interaction rather than stratified away,
  because it is one of only two predictors that survive bootstrap resampling and
  stratifying would have discarded the effect to fix the diagnostic. AIC 2276.2
  against 2284.1 for the proportional fit.
- **The results Rmd no longer asserts what it has not checked.** The Results
  paragraph in `docs/abstract_results_section.Rmd` hard-coded "proportional
  hazards assumption met" and named US-based affiliation as the only significant
  predictor. Both had gone stale: the assumption is violated, and the current
  significant predictors are randomized design, academic affiliation and author
  count. The paragraph is now derived from the fitted model, including the
  significance wording, so it cannot drift again. A p-value of 0.083 no longer
  renders as "was associated with".
- `docs/STATISTICAL_ANALYSIS.md` listed `has_funding` in the Cox formula while
  the screen table two sections above recorded it as removed. The formula shown
  is now the one read back from the fitted model.

### Added

- `output/cox_ph_terms.csv` — per-term Schoenfeld tests, so a global violation
  can be attributed rather than just reported.
- `output/aim2b_cox_regression_timevarying.csv`,
  `data/processed/cox_model_timevarying.rds` — the log-time fit.
- `output/cox_time_varying_hr.csv` — the hazard ratio at 3, 6, 12, 24, 36 and 48
  months. Team size has no detectable effect on early publication (HR 1.01 at
  3 months) and a substantial one later (1.51 at 24 months, 1.74 at 48).
- `output/aim2b_cox_regression_stratified.csv`,
  `data/processed/cox_model_stratified.rds` — stratifying on the violator
  instead, as the sensitivity analysis for the five covariates that did not
  violate. Global p = 0.688 and no hazard ratio moves more than 2%.
- Figure 8, `output/figures/figure8_timevarying_n_authors.png`, plotting the
  time-varying hazard ratio against the constant the main model reports.
- `cox_ph_assumption.csv` gains `violating_terms`, `remediation` and
  `remediated_global_p`. Row 1 and the `p_value` column are unchanged, because
  downstream readers index them positionally.

### Changed

- `test-pipeline_semantics.R::PH assumption holds` is retired and replaced by
  two tests that are strictly stronger: any PH violation must be attributed per
  term and named in a remedy, the remedy must restore the assumption, and no
  non-violating hazard ratio may move more than 15% or change direction when the
  violator is stratified out.
- `tests/run_suite_gate.R` now also fails when a manifest entry names a test that
  never ran. The gate already caught entries that start passing; a renamed test
  would have left its entry behind describing a decision with no assertion
  attached to it.
- The expected-failure manifest is down to three entries.

## [2026-09-04]

Documentation audit, then remediation. Full narrative in
`docs/technical_appendix.Rmd` section A15; mechanism for each entry in
`docs/FAILURE_MODES.md`.

**The headline did not move.** 178 / 1,051 = 16.9% (95% CI 14.8–19.3) before and
after. What moved is the evidence beneath the time-to-event and regression
results, and how much of the pipeline can be rebuilt on another machine.

### Added

- `docs/` reference set: `COHORT_ASSEMBLY`, `PIPELINE`, `PUBLICATION_SEARCH`,
  `MATCHING_ALGORITHM`, `OUTCOME_DEFINITION`, `ADJUDICATION`, `DATA_DICTIONARY`,
  `DATA_INVENTORY`, `AUTHOR_ENRICHMENT`, `STATISTICAL_ANALYSIS`,
  `RESULTS_PROVENANCE`, `SOURCE_OF_TRUTH`, `REPRODUCIBILITY`, `FAILURE_MODES`,
  `VALIDATION`, `METHODOLOGICAL_HISTORY`, plus `data_inventory.csv` (83 files),
  `data_dictionary.csv` (92 variables) and `pipeline_manifest.yml` (44 stages).
- `scripts/build_docs_metadata.R` — the producer for `data_inventory.csv`,
  `data_dictionary.csv` and `DATA_DICTIONARY.md`, which were previously
  committed with no producer at all. Joins hand-authored prose in `docs/_meta/`
  to counts recomputed from the live tree, and fails if the two disagree about
  which files or columns exist.
- `scripts/rebuild_candidate_pool.R` — repairs `pubmed_candidates.csv` from
  `match_scores_detailed.rds` plus reviewer-supplied PMIDs. Resumable.
- `scripts/audit_cohort_completeness.R` — measures ingestion against the
  Crossref deposit. The evidence behind appendix A14.
- `R/02d_rederive_predictors.R` — recomputes the text-derived covariates after
  the backfills.
- `R/06b_missingness.R` — item-level missingness, Little's MCAR test, and a
  comparison of the 55 unresolved abstracts against the evaluated set.
- `R/06c_session_snapshot.R` — records R version, platform, seed and package
  versions.
- `R/06d_model_stability.R` — bootstrap predictor retention and
  leave-one-congress-out refits.
- `R/09k_gender_from_nppes.R` — registrant-reported sex from NPPES, the new
  tier 1 of the gender waterfall.
- `output/model_variable_screen.csv` — a decision and a reason for every model
  candidate, so the specification is reconstructible from the outputs.
- `output/shared_publication_matches.csv`, `unresolved_vs_evaluated.csv`,
  `missingness_*`, `model_predictor_stability.csv`,
  `model_leave_one_congress_out.csv`, `session_snapshot.txt`,
  `cohort_completeness_audit.csv`.
- Figure 7, predictor stability; figure 1 STROBE flow chart and supplementary
  figure S1 now tracked and embedded in the README.
- Six test files: `test-docs_drift`, `test-remediation_invariants`,
  `test-shiny_bundle_currency`, `test-gender_nppes_tier`,
  `test-mysterycall_integrations`, `test-model_stability`.
- `mysterycall` as an optional dependency, pinned at `42d66d92`. Every use
  degrades to the previous behaviour without it.

### Fixed

- **Stale candidate pool.** `03b` rewrote `pubmed_candidates.csv` after `04` had
  scored, leaving 283 of 1,102 winning PMIDs unresolvable. Published abstracts
  with a publication date **104/178 → 178/178**; Kaplan–Meier and Cox events
  **104 → 171**; median time to publication 13.8 mo (IQR 6.3–25.0) →
  **13.7 mo (IQR 5.7–22.6)**.
- **Covariates derived before the abstract text existed.** `02` ran before the
  backfills, so 2012–2018 predictors came from the title alone. Cohort counts
  TRUE: `is_academic` 148 → 371, `is_us_based` 689 → 907, `is_rct` 71 → 98,
  `is_multicenter` 38 → 65, `has_numeric_results` 276 → 622. The residual
  gradient is now confined to 2017 and 2018, which have no recoverable text.
- **96 degenerate `abstract_text` values** cleared — the footnote
  `"*: Corresponding author."` written into all 95 abstracts of the 2018
  congress, which passed the `nchar >= 10` gate that decides a row needs no
  backfill. Score-neutral: all 96 already scored `abstract_pts == 0`.
- **`05_adjudicate.R` no longer deletes 41 enrichment columns** when re-run.
- **`00_run_all.R` now runs the demographics merge**, which was reachable only
  through `run_demographics.R`.
- **`07` and `08` source `utils_decisions.R`** rather than each carrying an
  inline outcome cascade missing the human-over-AUTO rule.
- **`result_positivity` restored** to `05`'s select; the Aim 5 block had been
  silently gated off since 2026-04-17.
- **`subspecialty_unified` harmonised** from 13 levels to 8.
- **NPI paths moved to `config.yml: external_data`**; the missing-file guard
  called `invisible(NULL)`, which does not stop a sourced script, so a missing
  pool aborted the pipeline.
- **Shiny deploy verifies before publishing** and is opt-in behind
  `SHINY_DEPLOY`. The bundle was 135 days stale.
- **`technical_appendix.Rmd` knits again** after `sensitivity_analyses.csv`
  gained a column that broke a hard-coded `kable()` header.

### Changed

- **Gender waterfall is 11 tiers led by a registry.** NPPES registrant-reported
  sex is tier 1; ABOG is tier 2. They agree on 251 of 252. Coverage 1,065 →
  1,066, but **11 abstracts moved from a name-inferred tier to a registry
  tier** and four values changed, three replacing a name inference and two of
  those resting on a single first initial.
- **Model variable screen is recorded, not inferred.** A near-zero-variance
  criterion was added; `has_funding` (TRUE for 7 of 1,051) is now excluded by
  rule. `log_sample_size` is recorded as **absent** from the Cox model frame —
  it has always been a listed candidate and has never once entered the model.
- **Table 1** is now stratified with p-values: 35 rows over 10 variables,
  against two rows over five with no test.
- **Sensitivity scenarios name their denominator**; rows 1–2 divide by the
  cohort and 3 onward by the evaluated set.
- Subgroup tables carry `availability_among_published` /
  `availability_among_unpublished` and an `outcome_conditional_stratifier` flag.

### Known issues

- **Cohort truncation.** ScienceDirect ingestion captured 1,154 of 7,711
  supplement items (15%); every congress is at or below 100. Ten congresses
  captured no video presentations at all, meaning the window closed inside the
  oral block and an unknown number of oral presentations were never ingested.
  Verified against Crossref. Not remediated: re-ingesting requires redoing the
  search and the human adjudication.
- **The 55 unresolved abstracts are not missing completely at random** — they
  differ on `study_design` (p = 0.0004) and `n_authors` (p = 0.013). Bounds
  16.1%–21.1%.
- **Only two predictors are robust to resampling** — `n_authors` (97.2%) and
  `is_rct` (93.6%). `is_academic` survives 67.4%.
- **Three PMIDs are credited to two abstracts each.** One is counted published
  against an explicit reviewer `no_match`.
- `keyword_pts` is 0 for every abstract, so the "10-component" score has nine
  live components. Fixing it would invalidate the adjudication.
- The live Shiny app still serves April data until someone deploys.


### Added

- `pub_issue` extracted from `JournalIssue/Issue` in PubMed XML, required by the
  corrected supplement test.
- `gender_conflict` and `gender_n_sources` columns, populated for every row,
  recording cross-source agreement rather than only the winning value.
- `data/processed/gender_conflicts.csv` — 228 cross-source gender disagreements.
- `data/processed/gender_from_openalex.csv` — 157 resolutions.
- `data/processed/gender_from_open_payments.csv` — 16 resolutions.
- `output/final_analytical_dataset.csv` — unified 1,106 x 90 analytical dataset
  exported by `06_analyze_results.R`.
- `docs/aagl_abstract_programmatic.Rmd` / `.docx` — programmatic abstract draft.
- Technical appendix section A12, documenting the matching corrections below.
- `CHANGELOG.md` (this file).

### Fixed

Four matching defects, all biasing in the same direction — each suppressed true
abstract-to-publication matches. Detail in appendix A12.

- **Session-number title prefixes** (A12.1). The 2013, 2017, 2018, and 2021
  congress programs prefix titles with a session number, which entered the
  PubMed title phrase and matched nothing. Because the affected congresses are a
  non-random subset of years, this confounded the reported time trend.
- **Non-article publication types** (A12.2). Letters, comments, editorials,
  errata, and retractions were eligible candidates; they carry the title and
  authors of the paper they discuss and can outrank the genuine publication.
- **Over-broad JMIG supplement exclusion** (A12.3). The test matched on journal +
  volume + year, excluding every regular JMIG article sharing a volume with the
  congress supplement — precisely where AAGL abstracts are likeliest to publish.
  The most consequential of the four.
- **Title phrase search destroyed by stopword removal** (A12.4). Dropping tokens
  under three characters does not shorten a phrase; it produces a word sequence
  that appears in no title, breaking the pipeline's highest-precision strategy.

### Changed

- Processed data, Cox/KM/logistic models, and result tables regenerated against
  the corrected pipeline.
- Figure set renamed to `figure2_km_curve`, `figure3_km_by_year`,
  `figure4_subgroup_rates`, `figure5_cox_forest`, `figure6_time_to_pub`, and
  `figureS1`–`figureS4`.
- Main figures are now tracked and embedded in `README.md`.

### Removed

- Stale `figure2_time_to_pub`, `figure3_km_curve`, `figure4_strategy_perf`, and
  `figure5_score_dist` files, superseded by the rename above.

### Fixed (analysis)

- **Denominator defect ([#2](https://github.com/mufflyt/abstract_lifetime/issues/2)).**
  `R/05_adjudicate.R` dropped abstracts whose best candidate predates the
  conference (`classification == "excluded"`) out of the cohort. That
  classification describes the *candidate*, not the *abstract*. The 39 affected
  abstracts are now retained and counted as unpublished; no downstream change
  was needed, since `06`, `07`, `08` and the Shiny app already map `excluded` to
  `published = FALSE`.

  Publication rate **17.2% → 16.9%** (95% CI 14.8–19.3); cohort 1,067 → 1,106;
  published 174 → 178. Of the 39, 35 are unpublished and **4 carry an explicit
  reviewer `manual_decision == "match"`** — the filter was discarding confirmed
  publications from the numerator as well as non-events from the denominator,
  which is why the rate moves by 0.3 points rather than the 0.6 the denominator
  change alone predicts. Tables, figures, and the STROBE diagram regenerated.

### Fixed (CI)

- `test-shiny_app.R` read gitignored artefacts (`pubmed_candidates.csv`, the
  deploy bundle) with no existence guard, so it could never pass in a fresh
  `actions/checkout`. Guarded with `skip_if_no_file()`.
- `practice_type` coverage asserted >= 80% against ~18% achieved, and citation
  coverage asserted >= 90% across all abstracts when a citation count only
  exists for matched publications. Both were unsatisfiable rather than unmet;
  re-pointed at regression floors.

### Known issues

- Three defects found during the 2026-09-03 documentation audit are recorded in
  `docs/FAILURE_MODES.md` and have **not** been fixed: the supplement listing is
  truncated at ~100 items per congress (F1); `pubmed_candidates.csv` is a stale
  subset of the pool that was scored, so 74 of 178 published abstracts have no
  publication date (F2); and the text-derived predictors were computed before
  the abstract-text backfill, producing a step change at 2018/2019 in five model
  variables (F3).
- The four matching corrections shipped in a single re-run; their individual
  contributions are not separately identified and no ablation was performed.
- Supplement detection still falls back to a November-month heuristic where
  PubMed omits the issue field.
- `10g_second_author_triangulation.R` returns zero rows and contributes nothing
  to the gender waterfall.
- ~~Three `test-pipeline_semantics.R` failures predate this work and remain.~~
  Resolved as of 2026-09-03: the two coverage thresholds were re-pointed at
  regression floors and the row mismatch was the denominator defect, now fixed.
  `test-pipeline_semantics.R` passes in full. The suite's single remaining
  failure is `test-shiny_app.R:458` — the deploy bundle is stale.

## [2026-04-19]

### Changed

- `10e_merge_demographics.R` became the writer of the unified demographics
  block in `abstracts_with_matches.csv`; the 12 demographic producer scripts
  write sidecar CSVs only. (Correction, 2026-09-03: the file has six writers in
  total — `01d`, `05`, `09b`, `09d`, `09e`, `10e`, plus an inline block in
  `00_run_all.R`. See `docs/SOURCE_OF_TRUTH.md`.)
- Single `gender_unified` column replaces the dual
  `first_author_gender`/`gender_unified` pair, resolved by a 10-tier priority
  waterfall. Coverage 73.9% → 99%.
- PubMed-derived demographics for non-confirmed matches are blanked reversibly
  via a `demographics_from_matched_pub` flag rather than destructive `NA`.

### Added

- `R/09i_gender_from_openalex.R`, `R/09j_gender_from_open_payments.R`,
  `R/10g_second_author_triangulation.R`, `R/run_demographics.R`.
- `shiny/adjudication_app/deploy.R` — bundle preparation and shinyapps.io deploy.
- NPPES taxonomy fallback (`207V%`), middle-initial scoring, city matching, and
  temporal scoring in NPI resolution. High-confidence NPIs 248 → 278; state
  coverage 10% → 31%; subspecialty 17% → 36%.
- Appendix A10.11, coauthor triangulation for name disambiguation.

## [2026-04-18]

### Added

- `R/09f_enrich_gender_from_pubmed.R`, `R/09g_gender_from_orcid.R`,
  `R/09h_gender_from_obgyn_pubs.R`.

## [2026-04-17]

### Added

- Initial 12-congress pipeline (2012–2023), 1,070 oral abstracts.
- Six-strategy PubMed search, four supplementary databases, and DOI-chain
  reverse citation search.
- Ten-component composite scoring with Cochrane MR000005 five-tier
  classification.
- NPI matching against the ABOG pool (60,846 board-certified OB/GYNs).
- Shiny adjudication app with Google Sheets backend.
- Manuscript and technical appendix with inline R.
