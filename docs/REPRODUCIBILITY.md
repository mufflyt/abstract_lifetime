# Reproducibility

Can the study be run again with the same results? **From the saved searches, yes. From
the searches themselves, no:** PubMed and the other services give other answers every
month, and ScienceDirect no longer answers at all.

| You want to | Run | Needs |
|---|---|---|
| check that the code gives the reported numbers | `Rscript reproduce.R` | the packages, about a minute |
| put new rulings into the results | [section 2](#2-after-new-rulings) | PubMed |
| search for the papers again | `AAGL_REFRESH=true Rscript 00_run_all.R` | the network, 3 to 4 hours, and a commit first: it overwrites the saved files |
| start from the congress supplements | not possible today | [section 5](#5-what-can-be-made-again-and-what-cannot) |

---

## 1. What `reproduce.R` rebuilds, and what it reads

**Rebuilt and compared** on every push, in the workflow `reproduce`:

| Step | Script | What is compared |
|---|---|---|
| The cohort | `02`, `02f`, `02d` | 957 abstracts with 50 columns |
| The best candidate and the review list | `05`, `09e_fidelity_checks` | 957 and 243 rows |
| The outcome, all aims, all models | `06`, `06b`, `06d`, `06e`, `06f` | every table in `output/` |
| Validation and agreement | `validation_gold_standard`, `10_interrater` | every table |
| Tables and figures | `07`, `08`, `strobe_flowchart` | the tables. Figures are drawn, not compared |

Numbers may differ by one part in a million, because computers round differently. The
model with a level per congress may differ by one in ten thousand, because it is found
by trial and error.
Text has to be identical.

**Read from saved files**, because asking again gives something else:

| Saved file | Came from | Why it is not fetched again |
|---|---|---|
| `data/processed/abstracts_parsed.csv` | ScienceDirect | It refuses the scraper (HTTP 403) |
| `data/saved_inputs/fetched_abstract_fields.csv` | PubMed and ScienceDirect | Same. 387 abstract texts are not in the parsed file |
| `data/processed/match_scores.csv`, `match_scores_detailed.rds` | The searches and the scoring | The papers' details are 130 MB, and PubMed corrects them |
| `data/saved_inputs/linked_papers.csv` | PubMed | PubMed corrects its records. One credited paper has since changed its first author and its date |
| `data/saved_inputs/pubmed_search_hits.csv` | PubMed, repeated on 2027-01-01 | The original record was lost (F2) |
| `data/processed/openalex_author_counts.csv` | OpenAlex | It adds authors over time |
| `data/saved_inputs/senior_author_papers.csv` | OpenAlex, on 2027-01-02 | It keeps sorting its authors, so a later count can differ |
| `output/manual_review_decisions.csv` | Three reviewers | People decided them |
| `data/saved_inputs/video_presentations.csv` | The notes of two reviewers in the decision log | The 149 abstracts they marked as videos, which the cohort leaves out |
| The author columns of `output/abstracts_with_matches.csv` | ORCID, NPPES, genderize.io and others | Some need files outside this repository ([section 5](#5-what-can-be-made-again-and-what-cannot)) |

`scripts/update_saved_inputs.R` adds rows to `data/saved_inputs/` and never changes
one.

**Scoring** can be repeated. `scripts/rebuild_candidate_pool.R` makes the candidate
pool from `output/candidate_pool_index.csv` and PubMed, in a fresh copy too. Done on
2027-01-01, with 49,675 of the 49,707 papers still in PubMed, `04` gave the same best
score for 1,092 of the 1,106 abstracts that were then in the study. Another paper came
first for nine, the class changed for two, and no outcome changed (appendix A32).

---

## 2. After new rulings

When `output/manual_review_decisions.csv` has changed:

```bash
Rscript scripts/update_saved_inputs.R   # details of papers that are new, from PubMed
Rscript reproduce.R --accept            # rebuild, show what changed, save it
Rscript tests/run_suite_gate.R
```

To search again, use `AAGL_REFRESH=true Rscript 00_run_all.R`. It refuses to start
without that setting, because it overwrites the saved files with what the sources
answer today. Commit first.

To reproduce **from the source documents** you need institutional ScienceDirect
access. Even then the listing was cut short ([FAILURE_MODES.md](FAILURE_MODES.md) F1),
so build a larger cohort instead of this one.

---

## 3. Packages

| Requirement | Value |
|---|---|
| R | ≥ 4.4 (developed and verified on 4.4.2) |
| Seed | `set.seed(cfg$pipeline$seed)` = 42. Two things are random: the 500 bootstrap refits in `R/06d_model_stability.R`, and the sample that `scripts/build_gold_standard.R` draws. |
| Dependency manager | `renv.lock` records every package version. renv itself is not activated, and there is no `DESCRIPTION`. See [Package versions](#package-versions). |
| Working-directory resolution | `here::here()` throughout; run from the project root. |

**Packages.** `renv.lock` has the full list with versions. By purpose:

- Everyday work: `here`, `config`, `yaml`, `cli`, `assertthat`, `readr`, `dplyr`,
  `tidyr`, `purrr`, `stringr`, `tibble`, `lubridate`, `rlang`
- Comparing titles and names: `stringdist`, `stringi`, `digest`, `humaniformat`
- Web services: `rvest`, `xml2`, `httr`, `jsonlite`, `rentrez`, `openalexR`
- Models: `survival`, `broom`, `marginaleffects`, `lme4`, `rms`, `irr`
- Tables and figures: `ggplot2`, `scales`, `knitr`, `rmarkdown`
- Author details: `gender`, `mysterycall`, and `DBI` with `duckdb` for the NPI fallback
- The review app: `shiny`, `bslib`, `DT`, `shinyjs`, `googlesheets4`, `rsconnect`
- Checks: `testthat`, `withr`, `pointblank`, `renv`, `shinytest2` (optional)
- Reading PDFs: `pdftools`

### The one pinned external package

`R/09k_gender_from_nppes.R` calls
`mysterycall::mysterycall_nppes_gender()`. `mysterycall` is a development
package (`1.6.3.9000`) under active change, so depending on its `main` branch
would couple this analysis to a moving target. **Install it at the recorded
commit:**

```r
remotes::install_github("mufflyt/mysterycall@42d66d92ef52a0f85d1f7c61208c2ddd79d9c06e")
```

Without the package the script says so and keeps the saved table.

`irr` is optional. Without it `output/interrater_agreement.csv` reports
`cohens_kappa = NA` instead of failing. `shinytest2` is optional too, and without
it the browser tests are skipped.

### Package versions

`renv.lock` records the version of every package this project uses, together
with the R version and the exact GitHub commit for `mysterycall`. It is
generated by `Rscript scripts/build_lockfile.R` and consumed by
`renv::restore()`.

renv is deliberately **not activated** for the project. Activating it would add
`renv/activate.R` and rewrite `.Rprofile`, changing how every script and both
workflows resolve libraries. The lockfile is a record in renv's format, so it
restores on demand without imposing renv on anyone who just wants to run a
script.

`tests/testthat/test-dependency_lockfile.R` keeps it honest: it fails when the
code uses a package the lockfile does not carry, when the lockfile pins one the
code no longer references, or when the `mysterycall` commit in `renv.lock`
disagrees with the pin in either workflow. A lockfile nobody checks drifts
silently, which is worse than not having one.

Two known limits. A full `renv::restore()` is not run in CI, because `duckdb`,
`pdftools`, `rsvg` and `webshot2` need system libraries and the job would be
slow and brittle; the tests verify the lockfile still describes this codebase,
not that it rebuilds. And `shinytest2` is referenced but not locked: every use
site guards it with `skip_if_not_installed()`, so it is optional by design.

---

## 4. Keys and settings

| Variable | Used by | Required? | Effect if absent |
|---|---|---|---|
| `ENTREZ_KEY` | `rate_limited_search()`, `fetch_pubmed_details()`, `fetch_pubmed_xml()` | No | Rate drops from 10 to 3 requests/second. A cold PubMed run takes roughly 3× longer. |
| `CROSSREF_EMAIL` | CrossRef polite pool | No | Requests leave the polite pool; CrossRef may throttle. |
| `PIPELINE_EMAIL` | OpenAlex and CrossRef `mailto` | No | Same. |
| `openalexR.apikey` | `search_openalex_by_author()`, through `openalexR` | No | Requests share OpenAlex's anonymous daily allowance. If it runs out, the search stops for that abstract and is retried on the next run. |
| `GENDERIZE_API_KEY` | `R/09c_author_characteristics.R`, `09f` to `09j` | No | genderize.io answers 100 names a day without a key; beyond that the fallback returns nothing and the last gender tier loses coverage. |
| `OPENALEX_MAILTO` | `R/09i_gender_from_openalex.R` | No | Requests share the ordinary pool, which is slower. |
| `ABOG_NPI_PATH`, `NPPES_DUCKDB_PATH` | `R/10_npi_matching.R`, `R/10c_coauthor_triangulation.R`, `R/09j_gender_from_open_payments.R` | No | Those steps are skipped and the committed tables stay. |
| `ELSEVIER_API_KEY`, `ELSEVIER_INSTTOKEN` | `scripts/elsevier_api_probe.R` | For that script | The script cannot run. |
| `SHINY_DEPLOY` | `shiny/adjudication_app/deploy.R` | No | The bundle is refreshed but nothing is deployed. |
| `GOOGLE_SHEETS_ID` | Shiny app | No | Falls back to `config.yml: google_sheet_id`. |
| `shiny/adjudication_app/google_credentials.json` | `googlesheets4` service-account auth | **Yes, for the shared log** | The app then works from the local files. Decisions are saved only to `output/manual_review_decisions.csv`, which on shinyapps.io is lost when the app restarts. |

Copy `.Renviron.example` to `.Renviron` and fill in what you have. `.Renviron` is
in `.gitignore`, so a key stays out of the repository.

---

## 5. What can be made again, and what cannot

Five groups, from easy to impossible.

### Group 1: anyone, from public sources

- NPPES registry gender (`gender_from_nppes.csv`) — public registry, no key,
  cached per NPI under `data/cache/nppes_gender/`
- Europe PMC search (`data/processed/europmc_candidates.csv`)
- OpenAlex search and citation metrics (`openalex_candidates.csv`,
  `publication_metrics.csv`)
- Semantic Scholar search (`semantic_scholar_candidates.csv`)
- ORCID lookups (`orcid_enrichment.csv`, `orcid_demographics.csv`,
  `gender_from_orcid.csv`)
- CMS Open Payments (`gender_from_open_payments.csv`)
- CrossRef (`crossref_candidates.csv`)
- All pure computation: `02_clean_abstracts.R` (given its input),
  `04_score_matches.R`, `05_adjudicate.R`, `06`, `07`, `08`,
  `strobe_flowchart.R`

### Group 2: anyone, faster with a key

- Everything reading PubMed: `03_search_pubmed.R`,
  `02b_backfill_abstract_text.R`, `09_enrich_authors.R`,
  `09b_enrich_pub_types.R`, `09f`, `09h`. Works without `ENTREZ_KEY` at one
  third the rate.
- genderize.io fallback in `09c` — usable without a key for 100 names/day.

### Group 3: only while a saved copy survives

- **`data/cache/sd_html/` (1,154 files) is the single most fragile asset in the
  project.** ScienceDirect refuses the scraper
  (HTTP 403). Without the cache,
  neither `01b_parse_web.R` nor
  `scripts/backfill_sciencedirect_snippets.R` can run, and the cohort cannot be
  rebuilt at all. The directory is **gitignored**, so it exists on exactly one
  machine and in whatever backups of that machine exist.
- `data/cache/checkpoints/pubmed_search_checkpoint.rds` (35 MB) holds the search
  results as they arrived, also outside git. A damaged pool can be repaired
  without it: `scripts/rebuild_candidate_pool.R` compares the pool with
  `data/processed/match_scores_detailed.rds`, which is in git.

### Group 4: made by people, or kept elsewhere

- `output/manual_review_decisions.csv` — 1,263 human decisions by three
  reviewers over 13 days. **Tracked in git**, so a clone gets them, but they
  cannot be regenerated by running code.
- `data/validation/gold_standard.csv` — 50 abstracts looked up by another search
  ([FAILURE_MODES.md](FAILURE_MODES.md) F26). Tracked.
- `data/validation/international_gender_lookup.csv` — 300 hand-curated names.
  Tracked.
- `data/validation/teaching_hospital_names.txt` — 2,754 ACGME names, an
  external snapshot with no retrieval script. Tracked.
- The Google Sheet — the live decision store. Requires a service-account key
  that is not in the repository.

### Group 5: not at all today

- **NPI matching** (`R/10_npi_matching.R`, `data/processed/npi_matches.csv`, 689 rows).
  It needs two private files, given by `ABOG_NPI_PATH` and `NPPES_DUCKDB_PATH`:

  - The ABOG list that gave the saved table has been replaced at its source. The current
    one has an NPI for 411 of 79,400 rows and no gender. With it the script finds 1 NPI
    instead of 265, so it keeps the saved table and writes `npi_matches_nogender.csv`.
  - The NPPES registry copy is 84 GB. Without it the fallback search is skipped.

  **Gender no longer depends on this file.** Since 2026-09-04 tier 1 of the
  waterfall is `R/09k_gender_from_nppes.R`, which reads registrant-reported sex
  from the public NPPES registry keyed on the NPI, so 263 of the 267
  registry-sourced genders are regenerable from a public source. The ABOG
  export is still needed for `npi_state` and `npi_subspecialty` — neither of
  which is a model term — so `npi_matches.csv` remains a group 4
  file: usable, not currently regenerable, and no longer load-bearing for
  any reported estimate.
- **The original ScienceDirect scrape** — HTTP 403, see group 3.
- **2017 abstract text** — `scripts/jmig_2017_scraper.js` fails on CORS at the
  Elsevier SSO redirect; the Wayback Machine has no snapshots. None of the 97 abstracts
  of 2017 has a text, and none will without institutional access to the PDF.

---

## 6. Documents that are generated

Editing these by hand is undone by the next run:

| Document | Written by | Made from |
|---|---|---|
| `FUNCTION_REFERENCE.md` | `scripts/build_function_reference.R` | the comments above each function |
| `SCRIPT_REFERENCE.md` | `scripts/build_script_reference.R` | the header of each script |
| `DECISIONS_PENDING.md` | `R/generate_decisions_pending.R` | `tests/expected_failures.yaml` |
| `data_inventory.csv`, `data_dictionary.csv`, `DATA_DICTIONARY.md` | `scripts/build_docs_metadata.R` | `docs/_meta/` and the data |

The first three are checked by the tests on every push.

`scripts/build_docs_metadata.R` joins what people wrote in `docs/_meta/` with counts taken
from the files, and stops when the two disagree about which files or columns exist.

---

## 7. What would make it safer

1. Copy `data/cache/sd_html/` off the single machine that holds it. It cannot be
   downloaded again, and the cohort cannot be rebuilt without it.
2. Add a retrieval script for the list of teaching hospitals.

Done since this list was first written: `renv.lock`, the NPI paths in
`config.yml`, the script that makes the candidate pool, the demographics merge as part
of `00_run_all.R`, and a fresh copy that gives 179 of 933.

---

## 8. Where the layout comes from

The layout is a **research compendium** in the sense of Marwick, Boettiger and
Mullen: code, data and prose in one version-controlled project, with the
computational environment pinned. The conventions come from
[rrtools](https://github.com/benmarwick/rrtools) and
[rrrpkg](https://github.com/ropensci/rrrpkg) (rOpenSci) - a top-level runner,
analysis code under `R/`, committed inputs under `data/`, committed results
under `output/`, prose under `docs/`, and a lockfile pinning package versions.
This project reached that shape independently and adopts the names so reviewers
who know the convention can navigate it without reading a map.

Two departures are deliberate. There is no Docker image, so the environment is
pinned by `renv.lock` alone and the R version is recorded rather than enforced.
And the compendium is not an R package: there is no `DESCRIPTION` and the code
is sourced, not installed, which costs the automatic dependency declaration a
package would give and is why `tests/testthat/test-dependency_lockfile.R`
checks the lockfile against a source scan instead.

Data validation uses [pointblank](https://github.com/posit-dev/pointblank)
(Iannone & Vanderkam) rather than a hand-rolled validator; see
`config/data_contract.yml` and `R/utils_data_contract.R`.
`Rscript scripts/check_data_contract.R` writes an interrogation report to
`output/data_contract_reports/`, naming the rows that failed rather than only
how many.
The matching methodology's closest published relative is the IntoValue
programme ([intovalue-data](https://github.com/maia-sh/intovalue-data),
[IntoValue2](https://github.com/quest-bih/IntoValue2), MIT), discussed in the
manuscript Methods.
