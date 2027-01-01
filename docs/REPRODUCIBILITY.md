# Reproducibility

```bash
Rscript reproduce.R
```

rebuilds every result from a fresh copy and compares it with the saved one. This page
says what that covers, what it takes from saved files and why, and what can no longer
be obtained at all.

---

## 0. Prior art this repository borrows from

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
how many. That directory is deliberately **not** listed in
`docs/_meta/data_inventory_meta.csv`: the metadata builder's path scan does not
reach it, so documenting it made the builder fail on any machine that had not
run the check.

The matching methodology's closest published relative is the IntoValue
programme ([intovalue-data](https://github.com/maia-sh/intovalue-data),
[IntoValue2](https://github.com/quest-bih/IntoValue2), MIT), discussed in the
manuscript Methods.

## 1. Environment

| Requirement | Value |
|---|---|
| R | ≥ 4.4 (developed and verified on 4.4.2) |
| Seed | `set.seed(cfg$pipeline$seed)` = 42. Two things are random: the 500 bootstrap refits in `R/06d_model_stability.R`, and the sample that `scripts/build_gold_standard.R` draws. |
| Dependency manager | `renv.lock` records every package version. renv itself is not activated, and there is no `DESCRIPTION`. See [Package versions](#package-versions). |
| Working-directory resolution | `here::here()` throughout; run from the project root. |

**Packages** (from `library()` calls across `R/`, `scripts/` and `shiny/`):

- Core: `here`, `config`, `cli`, `readr`, `dplyr`, `tidyr`, `purrr`, `stringr`,
  `tibble`
- Text and matching: `stringdist`, `stringi`, `digest`, `humaniformat`
- Web and APIs: `rvest`, `xml2`, `httr`, `jsonlite`, `rentrez`
- Statistics: `survival`, `broom`
- Demographics: `gender`
- Figures: `ggplot2`, `scales`, `DiagrammeR`, `htmlwidgets`, `webshot2`,
  `flowchart`, `survminer`
- Database: `DBI`, `duckdb` (NPI fallback only)
- Shiny: `shiny`, `bslib`, `DT`, `shinyjs`, `googlesheets4`, `rsconnect`
- Tests: `testthat`, `shinytest2` (optional), `irr` (optional)
- Gender tier 1: `mysterycall` and `npi`
- Author search in OpenAlex: `openalexR`
- Data contract: `pointblank`

### The one pinned external package

`R/09k_gender_from_nppes.R` calls
`mysterycall::mysterycall_nppes_gender()`. `mysterycall` is a development
package (`1.6.3.9000`) under active change, so depending on its `main` branch
would couple this analysis to a moving target. **Install it at the recorded
commit:**

```r
remotes::install_github("mufflyt/mysterycall@42d66d92ef52a0f85d1f7c61208c2ddd79d9c06e")
```

Installed here on 2026-09-04 from that SHA (311 exports). The script degrades
with a clear message rather than failing if the package is absent, and will not
overwrite an existing sidecar in that case — every other gender tier is
unaffected.

`irr` is optional. Without it `output/interrater_agreement.csv` reports
`cohens_kappa = NA` instead of failing. `shinytest2` is optional too, and without
it the browser tests are skipped.

---

## 2. Credentials and environment variables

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

## 3. Dependency classification

Using the five categories from the specification.

### Category 1 — fully reproducible from public sources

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

### Category 2 — reproducible but better with credentials

- Everything reading PubMed: `03_search_pubmed.R`,
  `02b_backfill_abstract_text.R`, `09_enrich_authors.R`,
  `09b_enrich_pub_types.R`, `09f`, `09h`. Works without `ENTREZ_KEY` at one
  third the rate.
- genderize.io fallback in `09c` — usable without a key for 100 names/day.

### Category 3 — reproducible only while the cache survives

- **`data/cache/sd_html/` (1,154 files) is the single most fragile asset in the
  project.** ScienceDirect returns **HTTP 403** to this machine
  (verified 2026-09-03 against the 2012 supplement URL). Without the cache,
  neither `01b_parse_web.R` nor
  `scripts/backfill_sciencedirect_snippets.R` can run, and the cohort cannot be
  rebuilt at all. The directory is **gitignored**, so it exists on exactly one
  machine and in whatever backups of that machine exist.
- `data/cache/checkpoints/pubmed_search_checkpoint.rds` (35 MB) holds the search
  results as they arrived, also outside git. A damaged pool can be repaired
  without it: `scripts/rebuild_candidate_pool.R` compares the pool with
  `data/processed/match_scores_detailed.rds`, which is in git.

### Category 4 — requires private or manual data

- `output/manual_review_decisions.csv` — 1,263 human decisions by three
  reviewers over 13 days. **Tracked in git**, so a clone gets them, but they
  cannot be regenerated by running code.
- `data/validation/gold_standard.csv` — 50 manually verified abstracts.
  Tracked.
- `data/validation/international_gender_lookup.csv` — 300 hand-curated names.
  Tracked.
- `data/validation/teaching_hospital_names.txt` — 2,754 ACGME names, an
  external snapshot with no retrieval script. Tracked.
- The Google Sheet — the live decision store. Requires a service-account key
  that is not in the repository.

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

### Category 5 — currently irreproducible

- **NPI matching** (`R/10_npi_matching.R`, `data/processed/npi_matches.csv`,
  689 rows). Both inputs now come from `config.yml: external_data` and can be
  overridden with `ABOG_NPI_PATH` / `NPPES_DUCKDB_PATH`. Neither resolves to a
  usable source on this machine today:

  - The ABOG pool **is present** at the location given by `ABOG_NPI_PATH`
    (`.Renviron`, gitignored; it is no longer committed to `config.yml`), but the
    `LATEST` symlink has been repointed upstream since the shipped
    `npi_matches.csv` was built. The current target is an ABOG *workforce*
    export: 79,400 rows using `first`/`last`/`middle`/`subspecialty_name`
    instead of `first_name`/`last_name`/`middle_name`/`subspecialty`, carrying
    **no gender column at all**, and with an NPI for only **411 of 79,400
    rows**. `R/10_npi_matching.R` now maps the renamed columns and runs to
    completion against it, but produces 1 NPI instead of 265 and no gender, so
    it refuses to overwrite the richer existing sidecar and writes
    `npi_matches_nogender.csv` instead.
  - The NPPES DuckDB mirror **is present** on an external volume (84 GB), but
    its mount point is not stable: the volume name gains a numeric suffix
    depending on how many copies of that drive macOS has mounted, so a path
    that worked yesterday may not resolve today and the taxonomy fallback is
    skipped with a warning. Since 2026-09-05 the path is no longer committed at
    all — set `NPPES_DUCKDB_PATH` in `.Renviron` (see `.Renviron.example`) and
    the stage picks it up; leave it unset and the stage skips cleanly.

  **Gender no longer depends on this file.** Since 2026-09-04 tier 1 of the
  waterfall is `R/09k_gender_from_nppes.R`, which reads registrant-reported sex
  from the public NPPES registry keyed on the NPI, so 263 of the 267
  registry-sourced genders are regenerable from a public source. The ABOG
  export is still needed for `npi_state` and `npi_subspecialty` — neither of
  which is a model term — so `npi_matches.csv` remains a **category 4**
  artefact: usable, not currently regenerable, and no longer load-bearing for
  any reported estimate.
- **The original ScienceDirect scrape** — HTTP 403, see category 3.
- **2017 abstract text** — `scripts/jmig_2017_scraper.js` fails on CORS at the
  Elsevier SSO redirect; the Wayback Machine has no snapshots. 96 of 97 abstracts
  from AAGL 2017 have no text and never will without institutional PDF access.

---

## 4. What `reproduce.R` rebuilds, and what it reads

**Rebuilt and compared** on every push, in the workflow `reproduce`:

| Step | Script | What is compared |
|---|---|---|
| The cohort | `02`, `02f`, `02d` | 1,106 abstracts with 50 columns |
| The best candidate and the review list | `05`, `09e_fidelity_checks` | 1,106 and 285 rows |
| The outcome, all aims, all models | `06`, `06b`, `06d`, `06e`, `06f` | every table in `output/` |
| Validation and agreement | `validation_gold_standard`, `10_interrater` | every table |
| Tables and figures | `07`, `08`, `strobe_flowchart` | the tables. Figures are drawn, not compared |

Numbers may differ by one part in a million, because computers round differently. The
model with a level per congress may differ by one in a thousand, because it is found by
trial and error and versions of `lme4` stop at slightly different points.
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
| `output/manual_review_decisions.csv` | Three reviewers | People decided them |
| The author columns of `output/abstracts_with_matches.csv` | ORCID, NPPES, genderize.io and others | Some need files outside this repository (category 5) |

`scripts/update_saved_inputs.R` adds rows to `data/saved_inputs/` and never changes
one.

**Scoring** can be repeated. `scripts/rebuild_candidate_pool.R` makes the candidate
pool from `output/candidate_pool_index.csv` and PubMed, in a fresh copy too. Done on
2027-01-01, with 49,675 of the 49,707 papers still in PubMed, `04` gave the same best
score for 1,092 of 1,106 abstracts. Another paper came first for nine, the class
changed for two, and no outcome changed (appendix A32).

---

## 5. Results that are meant to change

After new rulings in `output/manual_review_decisions.csv`:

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

## 5b. Regenerating the documentation itself

Six documents are generated, and editing them by hand is undone by the next run:

| Document | Written by | Made from |
|---|---|---|
| `FUNCTION_REFERENCE.md` | `scripts/build_function_reference.R` | the comments above each function |
| `SCRIPT_REFERENCE.md` | `scripts/build_script_reference.R` | the header of each script |
| `DECISIONS_PENDING.md` | `R/generate_decisions_pending.R` | `tests/expected_failures.yaml` |
| `data_inventory.csv`, `data_dictionary.csv`, `DATA_DICTIONARY.md` | `scripts/build_docs_metadata.R` | `docs/_meta/` and the data |

The first three are checked by the tests on every push.

`docs/data_inventory.csv`, `docs/data_dictionary.csv` and
`docs/DATA_DICTIONARY.md` are produced by `scripts/build_docs_metadata.R`. They
join hand-authored prose in `docs/_meta/` to counts recomputed from the live
tree, and the script **fails** if the two halves disagree about which files or
columns exist. Before 2026-09-04 they were committed with no producer at all —
the orphan-artefact pattern recorded as [FAILURE_MODES.md](FAILURE_MODES.md)
F15.

```r
Rscript scripts/build_docs_metadata.R      # docs/*.csv and DATA_DICTIONARY.md
Rscript scripts/audit_cohort_completeness.R # ingestion vs the Crossref deposit
```

The second needs network access to Crossref (public, unauthenticated) and caches
one JSON per congress under `data/cache/crossref_supplements/`.

---

## 6. Recommendations, in order of cost

1. Copy `data/cache/sd_html/` off the single machine that holds it. It cannot be
   downloaded again, and the cohort cannot be rebuilt without it.
2. Add a retrieval script for the list of teaching hospitals.

Done since this list was first written: `renv.lock`, the NPI paths in
`config.yml`, the script that makes the candidate pool, the demographics merge as part
of `00_run_all.R`, and a fresh copy that gives 170 of 1,051.
