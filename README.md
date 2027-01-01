# Abstract Lifetime

[![Tests](https://github.com/mufflyt/abstract_lifetime/actions/workflows/tests.yaml/badge.svg)](https://github.com/mufflyt/abstract_lifetime/actions/workflows/tests.yaml)
[![Results rebuilt](https://github.com/mufflyt/abstract_lifetime/actions/workflows/reproduce.yaml/badge.svg)](https://github.com/mufflyt/abstract_lifetime/actions/workflows/reproduce.yaml)
[![R 4.4](https://img.shields.io/badge/R-%E2%89%A5%204.4-blue.svg)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
[![Review app](https://img.shields.io/badge/Shiny-review%20app-orange.svg)](https://mufflyt.shinyapps.io/aagl-adjudication/)

**How many of the studies presented at a gynecology congress become a published
paper, how long does that take, and which ones make it?**

This repository holds the code, data and results of that study. It follows the
oral presentations at the AAGL Global Congress on Minimally Invasive Gynecology
from 2012 to 2023. The code reads the abstracts, searches five indexes for a
matching paper, and scores every candidate. People decide the unclear cases. The
methods follow the
[Cochrane review of this question](https://doi.org/10.1002/14651858.MR000005.pub4)
(Scherer et al., 2018).

---

## The answer so far

**17.4%** of the oral presentations became a full paper: **162 of 933** (95% CI
15.1 to 19.9). Half of those papers appeared within **13.7 months** of the congress
(middle half: 5.0 to 22.6 months). Across all specialties, the Cochrane review
finds 37.3%.

![Flow chart: 1,154 presentations collected from the first pages of each AAGL congress program. 197 videos left out, 48 that the journal lists as videos and 149 that two reviewers marked as videos. Of the 957 oral presentations, 24 left out because no person has checked the possible paper. Of the 933 with a known answer, 162 became a paper, 17.4 percent, and 771 did not: for 729 no paper was found, and for 42 the paper was older than the congress. STROBE participant-flow chart.](output/figures/figure1_strobe_flowchart.png)

*Figure 1. From 1,154 presentations to 162 published papers.* The study covers
957 oral presentations. 24 of them have no settled outcome yet and are left out
of the percentage.

**Randomized trials were published about twice as often** as other abstracts: 30.8%
against 16.4%, with the other characteristics held equal (difference 14.5
percentage points, 95% CI 4.9 to 24.0). They were not published sooner: half of the
papers appeared within about 14 months in both groups.

![Dot chart of the chance of a full paper for five pairs of groups, with 95% confidence intervals. Drawn in blue, a clear difference: randomized trials 30.8 percent against 16.4 for all other study designs, United States 15.2 against other countries 21.5, male first author 15.2 against female 20.6. Drawn in grey, without a clear difference: multicenter 22.8 against all others 17.6, academic centers 19.2 against other institutions 15.7.](output/figures/chances_by_group.png)

*Which abstracts became papers.* Each dot is the chance of a full paper for one group.
All figures and models are in [docs/RESULTS.md](docs/RESULTS.md).

> **The rate is likely to rise.**
>
> - On 2026-12-25 the principal investigator ruled on 29 abstracts. 17 are matches
>   that the decision log does not hold yet. With them the result is **179 of 933
>   (19.2%, 95% CI 16.8–21.8)**. See
>   [pending_adjudications.csv](docs/pending_adjudications.csv).
> - On 2026-12-31 a fault in the search was repaired that had lost papers. The
>   repaired search found more likely matches, which wait for a reviewer. See
>   [failure mode F20](docs/FAILURE_MODES.md).
>
> Until these are settled, every number here describes the committed data.

**It was 16.2% until 2027-01-01.** Then 149 videos that had been counted as oral
presentations were left out. [What that changed](docs/RESULTS.md#what-leaving-out-the-videos-changed)

**Before you quote the rate**, read the first two entries of
[docs/LIMITATIONS.md](docs/LIMITATIONS.md). The search missed papers, and for ten
of the twelve congresses only the first part of the program could be read.

---

## How it works

| Step | Main code | What comes out |
|---|---|---|
| **1. Read** the congress supplements | `R/01b_parse_web.R` | 1,154 presentations |
| **2. Clean** them and leave out videos | `R/02_clean_abstracts.R` | 957 oral presentations |
| **3. Search** PubMed, CrossRef, Europe PMC, OpenAlex and Semantic Scholar | `R/03_search_pubmed.R` and two more | 65,697 possible pairs of abstract and paper |
| **4. Score** each pair on title, text, authors, journal and date | `R/04_score_matches.R` | a best candidate and a class per abstract |
| **5. Review** the unclear ones | [the app](https://mufflyt.shinyapps.io/aagl-adjudication/) | 1,263 decisions by three people |
| **6. Analyze** | `R/06_analyze_results.R` | the rate, the time to publication and the models |
| **7. Report** | `R/07_make_tables.R`, `R/08_make_figures.R` | tables and figures |

Between steps 5 and 6, further scripts add the authors' gender, affiliation,
subspecialty and country. `reproduce.R` rebuilds steps 2, 5, 6 and 7 from the saved
searches, and `00_run_all.R` also searches again.
[docs/PIPELINE.md](docs/PIPELINE.md) describes each step.

---

## Quick start

You need R 4.4 or newer.

```bash
git clone https://github.com/mufflyt/abstract_lifetime.git
cd abstract_lifetime
```

Install the packages at the versions the study used. The list is in `renv.lock`:

```r
install.packages("renv")
renv::restore()
```

**To see the reported numbers**, open the files in `output/`. They are in git, and
they are what every document here quotes.

**To check that the code gives those numbers**, which takes about a minute and needs
no network:

```bash
Rscript reproduce.R
```

It copies the project, rebuilds every table and figure there, and compares each table
with the one in `output/`. It ends with an error when one differs. Your copy is not
touched. The same check runs on GitHub after every change.

It does not search again. PubMed and the other sources give other answers every month,
so what they answered is kept in the repository.
[More on what can be repeated](docs/REPRODUCIBILITY.md)

**After new rulings**, when the results are meant to change, run these two. The first
asks PubMed for the details of papers that are new, the second saves the new results:

```bash
Rscript scripts/update_saved_inputs.R
Rscript reproduce.R --accept
```

**To search for the papers again**, use `AAGL_REFRESH=true Rscript 00_run_all.R`. It
takes 3 to 4 hours, overwrites the saved files and gives other results. Read
[docs/REPRODUCIBILITY.md](docs/REPRODUCIBILITY.md) first: some sources can't be
fetched again, and a few steps need a key (see `.Renviron.example`).

**To look at the data**, open `output/final_analytical_dataset.csv`. It has one row
for each of the 957 presentations. [docs/DATA_DICTIONARY.md](docs/DATA_DICTIONARY.md)
explains its 93 columns.

---

## What is where

| Folder or file | Holds |
|---|---|
| `reproduce.R` | rebuilds every result and compares it with the saved one |
| `00_run_all.R` | searches again and runs the whole study in order |
| `config.yml` | congress dates, search settings and score thresholds |
| `R/` | the numbered steps, and shared functions in `utils_*.R` |
| `scripts/` | tools that are run by hand, such as repairs, checks and document builders |
| `data/` | the abstracts, the processed tables and the lists made by hand |
| `output/` | results: the final table, the decisions, `tables/` and `figures/` |
| `shiny/adjudication_app/` | the app in which people review matches |
| `tests/` | the automated tests |
| `config/` | the rules that data and checks have to meet |
| `docs/` | everything below |

---

## Documentation

**Where to start**

| You want to | Read, in this order |
|---|---|
| use a number, or write about the study | [RESULTS](docs/RESULTS.md), then [LIMITATIONS](docs/LIMITATIONS.md) |
| judge the methods | [PIPELINE](docs/PIPELINE.md), [OUTCOME_DEFINITION](docs/OUTCOME_DEFINITION.md), [STATISTICAL_ANALYSIS](docs/STATISTICAL_ANALYSIS.md) |
| run it again | [REPRODUCIBILITY](docs/REPRODUCIBILITY.md) |
| review abstracts | [REVIEWER_GUIDE](docs/REVIEWER_GUIDE.md) |
| change the code | [CONTRIBUTING](CONTRIBUTING.md), [PIPELINE](docs/PIPELINE.md) |
| settle what is open | [DECISIONS_PENDING](docs/DECISIONS_PENDING.md) |

Terms and abbreviations are in the [GLOSSARY](docs/GLOSSARY.md). Everything else is in
the three tables below.

**The study**

| Question | Document |
|---|---|
| What did the study find? | [RESULTS](docs/RESULTS.md) |
| What could be wrong with it? | [LIMITATIONS](docs/LIMITATIONS.md) |
| Which abstracts were counted? | [COHORT_ASSEMBLY](docs/COHORT_ASSEMBLY.md) |
| When does an abstract count as published? | [OUTCOME_DEFINITION](docs/OUTCOME_DEFINITION.md) |
| How were papers searched for? | [PUBLICATION_SEARCH](docs/PUBLICATION_SEARCH.md) |
| How is a match scored? | [MATCHING_ALGORITHM](docs/MATCHING_ALGORITHM.md) |
| How did people decide? | [ADJUDICATION](docs/ADJUDICATION.md) |
| Where do gender and affiliation come from? | [AUTHOR_ENRICHMENT](docs/AUTHOR_ENRICHMENT.md) |
| Which models were fitted? | [STATISTICAL_ANALYSIS](docs/STATISTICAL_ANALYSIS.md) |
| Which file does a number come from? | [RESULTS_PROVENANCE](docs/RESULTS_PROVENANCE.md) |
| What is the detailed evidence? | [technical_appendix.Rmd](docs/technical_appendix.Rmd), sections A1 to A33 |

**The code and the data**

| Question | Document |
|---|---|
| What happens at each step? | [PIPELINE](docs/PIPELINE.md), and [pipeline_manifest.yml](docs/pipeline_manifest.yml) for programs |
| What does a script read, write and need? | [SCRIPT_REFERENCE](docs/SCRIPT_REFERENCE.md) |
| What does a function do, take and return? | [FUNCTION_REFERENCE](docs/FUNCTION_REFERENCE.md) |
| What does a column mean? | [DATA_DICTIONARY](docs/DATA_DICTIONARY.md), or as [CSV](docs/data_dictionary.csv) |
| What is this file? | [DATA_INVENTORY](docs/DATA_INVENTORY.md), or as [CSV](docs/data_inventory.csv) |
| Which file is right when two disagree? | [SOURCE_OF_TRUTH](docs/SOURCE_OF_TRUTH.md) |
| Can I run it again? | [REPRODUCIBILITY](docs/REPRODUCIBILITY.md) |
| What does a term mean? | [GLOSSARY](docs/GLOSSARY.md) |

**Taking part, and the state of the project**

| Question | Document |
|---|---|
| How do I review abstracts in the app? | [REVIEWER_GUIDE](docs/REVIEWER_GUIDE.md) |
| How do I change the code? | [CONTRIBUTING](CONTRIBUTING.md) |
| Which decisions are open? | [DECISIONS_PENDING](docs/DECISIONS_PENDING.md) |
| What has gone wrong, and is it fixed? | [FAILURE_MODES](docs/FAILURE_MODES.md), F1 to F27 |
| What is tested, and what is not? | [VALIDATION](docs/VALIDATION.md) and [TEST_GOVERNANCE](docs/TEST_GOVERNANCE.md) |
| What changed, and when? | [CHANGELOG](CHANGELOG.md), [NEWS](NEWS.md) and [METHODOLOGICAL_HISTORY](docs/METHODOLOGICAL_HISTORY.md) |

---

## Tests

The tests run on every pull request. **Green does not mean that every test passes:**
<!--manifest-count-->20<!--/manifest-count--> fail on purpose, each marking a
decision that a person still has to make, and up to
<!--skip-count-->14<!--/skip-count--> may be skipped. The run is red as soon as any
other test fails or is skipped, or one of those starts to pass.
[docs/DECISIONS_PENDING.md](docs/DECISIONS_PENDING.md) lists the decisions.

```bash
Rscript tests/run_suite_gate.R
```

---

## Related work

- The folder layout follows the research compendium idea of
  [rrtools](https://github.com/benmarwick/rrtools) and
  [rrrpkg](https://github.com/ropensci/rrrpkg).
- The closest relative of the method is the IntoValue programme
  ([data](https://github.com/maia-sh/intovalue-data),
  [code](https://github.com/quest-bih/IntoValue2)), which followed registered trials
  to their papers. Trials have a registration number to follow. Congress abstracts
  don't, which is why this study has to score candidates.

## Citation and license

To cite this work, see [CITATION.cff](CITATION.cff). The code is under the
[MIT license](LICENSE).
