# Glossary

The words and file names used throughout this repository.

## The study

| Term | Meaning here |
|---|---|
| **AAGL** | The society whose yearly Global Congress on minimally invasive gynecology the abstracts come from |
| **JMIG** | *Journal of Minimally Invasive Gynecology*, AAGL's journal. It prints the congress abstracts in a supplement |
| **Presentation** | One item of a supplement that was read: 1,154 |
| **Cohort** | The oral presentations among them: 957. 197 videos are left out |
| **Evaluated**, or the denominator | Cohort abstracts with a settled outcome: 933 |
| **Unresolved** | Cohort abstracts without one: 24 |
| **Published** | An abstract credited with a full paper that has a PMID and appeared after the congress: 179 |
| **Congress date** | The first day of the meeting, from `config.yml` |
| **Publication date** | The first day of the month of the printed issue |
| **Scherer**, or Cochrane MR000005 | The review of how often conference abstracts become papers, whose methods this study follows |

## Matching an abstract to its paper

| Term | Meaning here |
|---|---|
| **PMID** | PubMed's number for a paper |
| **Candidate** | A paper that a search returned for an abstract |
| **Candidate pool** | All pairs of abstract and candidate, in `pubmed_candidates.csv` |
| **Score** | Points for how well a candidate fits, from -5 to 14. See [MATCHING_ALGORITHM.md](MATCHING_ALGORITHM.md) |
| **Classification** | What the best score means for the abstract, as below |
| `definite` | 7 points or more, with similar title or text and no tie. Counted as published unless a person disagrees |
| `probable` | 3 to 7 points with similar title or text, or a `definite` with a tie. A person decides |
| `possible` | 3 points or more without similar title or text. A person decides |
| `no_match` | Fewer than 3 points |
| `excluded` | The best candidate is older than the congress. The abstract stays in the cohort, as not published |
| `no_candidates` | No search returned anything |
| **Tie** | Two candidates with the same best score |

## Human review

| Term | Meaning here |
|---|---|
| **Adjudication** | A person deciding whether a candidate is the abstract's paper |
| **Decision log** | Every decision ever saved, in the Google Sheet and in `manual_review_decisions.csv` |
| **R01, R02, R03** | The three reviewers. Names and initials are kept out of the repository |
| **AUTO** | Not a person. The algorithm's own answer, written to the log in advance. A human decision replaces it |
| **Gold standard** | 50 abstracts whose papers were looked up by another computer search, to test the matching. The list misses papers, so its measures should not be quoted (F26) |

## Statistics

| Term | Meaning here |
|---|---|
| **Chance** | The share of abstracts that would become a paper in a group, if the groups differed in nothing else that the model knows |
| **Percentage point** | The plain difference between two percentages: from 15% to 31% is 16 points |
| **95% CI** | The range of values that fit the data. A difference whose range includes 0 is not clear |
| **Odds ratio (OR)**, **hazard ratio (HR)** | How the models compare two groups. 1 means no difference. They are not chances, so an OR of 2.5 does not mean "2.5 times as likely" |
| **Censored** | Not published by the end of the search, 2026-04-01. It could still happen |
| **Proportional hazards** | The assumption that a characteristic matters equally at all times after the congress |
| **UpSet chart** | Shows which combinations of sources found the papers. Each column is one combination, and the dots under it say which |

## Files and code

| Term | Meaning here |
|---|---|
| **Aim 1 to 5** | The five questions of the analysis: rate, time, predictors, yield of each search, direction of the result |
| **Saved inputs** | What PubMed and ScienceDirect answered, kept in `data/saved_inputs/` so the results can be rebuilt without asking again |
| **Rebuild**, or `reproduce.R` | Making every result again from git and comparing it with the saved one |
| **Sidecar** | A small table that one step writes and a later step joins on, such as `gender_from_orcid.csv` |
| **Waterfall** | Eleven sources for the first author's gender, used in a fixed order |
| **Triangulation** | Finding an author's full name through papers written with a coauthor |
| **Backfill** | Adding missing values to a table that exists |
| **Checkpoint** | A file that saves the progress of a long search |
| **Contract** | Written rules that data or checks have to meet, in `config/` |
| **Expected failure** | A test that fails on purpose, because it marks a decision nobody has made yet |
| **Hall of shame** | Test data made from a real fault, so that it cannot come back unnoticed |
| **Main function, helper** | A documented function in `R/utils_*.R`, and one that serves a single file |
