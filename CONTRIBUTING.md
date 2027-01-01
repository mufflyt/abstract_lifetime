# Contributing

## Before you start

- Words you don't know are in [docs/GLOSSARY.md](docs/GLOSSARY.md).
- Some questions are open on purpose, and code cannot settle them. They are listed
  in [docs/DECISIONS_PENDING.md](docs/DECISIONS_PENDING.md).
- Never commit a reviewer's name or initials, a path on your machine, or a key.
  Tests check for the first two. Keys go in `.Renviron`, which git ignores; copy
  `.Renviron.example` to start.

## Changing something

1. Branch from `main`.
2. Write the test first and watch it fail. For a fault, put the data that caused it
   in `tests/testthat/fixtures/` as a "hall of shame" file.
3. Make the change.
4. Run the tests, then open a pull request. On GitHub the same tests run, the
   manuscript is rendered, and every result is rebuilt and compared.

```bash
Rscript tests/run_suite_gate.R                                   # everything, as the checks do
Rscript -e 'testthat::test_file("tests/testthat/test-utils_text.R")'   # one file
Rscript reproduce.R                                              # are the results still the same?
```

**Some tests fail on purpose.** Each marks an open decision and is listed in
`tests/expected_failures.yaml`. The run is green when exactly those fail. Don't
skip, weaken or delete a test to get there.
[docs/TEST_GOVERNANCE.md](docs/TEST_GOVERNANCE.md) explains the rules. A local run
can differ when optional packages or files outside git are missing.

## Writing functions

Shared functions go in `R/utils_*.R`. Others are helpers and stay in the file that
uses them. `tests/testthat/test-function_docs.R` enforces this:

| | Shared function | Helper |
|---|---|---|
| Title | yes | yes |
| `@param` for every argument | yes | yes |
| `@return` | yes | yes |
| `@importFrom` for other packages | yes | |
| Three numbered examples that use every argument | yes | |
| `@noRd` | | yes |

The examples are run, and have to return what they show. Keep their lines to 80
characters. An example that needs the network goes in `\dontrun{}`.

Name the package in each call, such as `dplyr::filter()`. Check inputs with
`assertthat::assert_that()`. Report progress on the console, never in a log file.

## Writing scripts

A script opens with a header that
`tests/testthat/test-script_docs.R` compares with the code:

```r
# 04_score_matches.R - score the candidates and pick the best one
#
# What it does, and what to watch out for.
#
# Reads:  config.yml, data/processed/abstracts_cleaned.csv
# Writes: data/processed/match_scores.csv
# Needs:  nothing else
# Run:    Rscript R/04_score_matches.R
```

Name every file the code opens or writes. Under "Needs", give network services,
keys and packages from outside CRAN. A new pipeline step also goes in
`00_run_all.R` and `docs/pipeline_manifest.yml`, and in `reproduce.R` when it needs no
network.

## Documents that are generated

Change the source, then run the script. Edits to the document itself are lost.

| Document | Run |
|---|---|
| `docs/FUNCTION_REFERENCE.md` | `Rscript scripts/build_function_reference.R` |
| `docs/SCRIPT_REFERENCE.md` | `Rscript scripts/build_script_reference.R` |
| `docs/DECISIONS_PENDING.md` | `Rscript R/generate_decisions_pending.R` |
| `docs/DATA_DICTIONARY.md`, `docs/data_dictionary.csv`, `docs/data_inventory.csv` | `Rscript scripts/build_docs_metadata.R` |

## Writing documents

- Write for a reader who has not seen the code. Say what something means before how it
  is made, and put the answer first.
- Name a function or a test, never a line number: the line moves and the text does not.
- State a number once and link to it from elsewhere. If it has to be repeated, add it
  to `docs/manuscript_claims.csv`, so that a test checks it.
- Say how things are now. What they used to be belongs in `CHANGELOG.md` or
  [docs/METHODOLOGICAL_HISTORY.md](docs/METHODOLOGICAL_HISTORY.md).
- List a new document in the tables of the README.

`tests/testthat/test-docs_drift.R` checks the links, the lists and the absence of line
numbers.

## When a number changes

The rate, the counts and the model estimates are quoted in several places.
`docs/manuscript_claims.csv` lists each with the file it comes from, and a test
recomputes it. Update the claim, the text that quotes it, `CHANGELOG.md` and
`NEWS.md` together.
