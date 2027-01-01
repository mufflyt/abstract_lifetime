# Human Adjudication

How a human decision is produced, stored, deduplicated and turned into the
primary outcome.

---

## 1. What requires human review

`R/05_adjudicate.R` writes `output/manual_review_queue.csv` containing
every abstract where

```r
classification %in% c("probable", "possible") | has_tie
```

That is **285 abstracts** (81 probable + 142 possible + 62 `no_match` rows that
carry a tie). VERIFIED: recomputing the filter against
`data/processed/match_scores.csv` reproduces 285 exactly, so the queue file is
current.

Accepted without human review: `definite` (131) and `no_match` /
`no_candidates` / `excluded` (752). The Shiny app nevertheless presents all
957 abstracts so reviewers can spot-check auto-accepts and auto-rejects,
and in practice they did.

---

## 2. The decision vocabulary

Reviewers choose exactly one of three values:

| Stored value | UI label | Meaning |
|---|---|---|
| `match` | "Confirmed match" | This publication is the full-text version of this abstract. The app warns when there is no PMID. |
| `no_match` | "No match found" | No candidate shown is the publication of this abstract. |
| `skip` | "Skip / Unsure" | The reviewer could not tell, or AUTO left it open. Selected when nothing was chosen. |

There is **no** `excluded`, `definite`, `probable` or `possible` in the reviewer
vocabulary. Those words are algorithm classifications and appear in the app only
as filters. The three words have not changed since the app was written.

The `skip` default matters: a reviewer who advances without choosing records
`skip`, which is indistinguishable from a deliberate "unsure".

---

## 3. The Google Sheets backend

Sheet ID `1d2YAsndMxCPK0AQMHw4bgKp3glFg_znGj8Riq5YpfaI`
(`config.yml: google_sheet_id`, overridable by `GOOGLE_SHEETS_ID`). Worksheet
name `decisions`. Service-account credentials at
`shiny/adjudication_app/google_credentials.json` (gitignored).

The columns are listed as `DECISION_COLS` in `shiny/adjudication_app/app.R`. Their
order is fixed; new columns are appended on the right so older rows stay valid:

```
abstract_id, reviewer, manual_decision, manual_pmid, reviewer_notes,
review_timestamp, abstract_title, abstract_first_author, abstract_subtype,
session_type, congress_year, sciencedirect_url, matched_pub_title,
matched_pub_journal, matched_pub_year, matched_score,
matched_title_similarity, matched_pub_type, matched_pub_types_raw,
n_authors, n_unique_affiliations, first_author_state,
first_author_acog_district, first_author_gender
```

The exported CSV, `output/manual_review_decisions.csv`, has **56** columns —
`gs_append_decision()` follows the header that the sheet really has, and `scripts/backfill_*.R` have added further context columns
over time. The four fields that matter downstream are `abstract_id`,
`reviewer`, `manual_decision` and `review_timestamp`, plus `manual_pmid` for
confirmed matches.

Writes go to the sheet with `sheet_append()`. `gs_dedup_sheet()` was written to remove
repeats from it. Nothing calls it, and it should not be used
([FAILURE_MODES.md](FAILURE_MODES.md) F23).
`gs_read_decisions()` normalises `reviewer` to upper case and maps a missing
reviewer to the literal `"AUTO"`.

The app also writes `output/manual_review_decisions.csv` locally. On
shinyapps.io that write lands in an ephemeral container, so **the Google Sheet
is the live store and the repository CSV is a manual export.** There is no
scripted sync. The CSV in git is a snapshot taken on 2026-09-01.

---

## 4. Reviewers, blinding, and the AUTO pass

`output/manual_review_decisions.csv` holds **2,389** rows.

| Reviewer | match | no_match | skip | total |
|---|---:|---:|---:|---:|
| AUTO | 78 | 828 | 203 | 1,109 |
| R01 | 135 | 330 | 179 | 644 |
| R02 | 104 | 275 | 151 | 530 |
| R03 | 45 | 58 | 3 | 106 |
| **All** | **362** | **1,491** | **536** | **2,389** |

17 of the matches of R03 are rulings of the principal investigator of 2026-12-25, made after
two reviewers had decided and with their decisions in view. They carry the note "PI ruling".
They count for the outcome. `R/10_interrater.R` leaves them out.

`AUTO` is not a person. `scripts/prefill_algorithm_decisions.R` writes the
algorithm's own classification into the sheet as a reviewer row, mapping
`definite → match`, `no_match`/`no_candidates`/`excluded` → `no_match`, and
everything else → `skip` (the app uses the same map for the button it selects beforehand).

**Blinding.** Review is *not* blinded to the algorithm: the app shows the
classification tier, the composite score and every score component
(`CHIP_TIPS`), and pre-selects the radio button to the algorithm's answer. It
*is* side-by-side — abstract text against candidate title, journal, year and
authors. Reviewers type their own initials, two to four letters. There is no sign-in.

---

## 5. Duplicate reviews and disagreement

Rows per abstract in the raw log range from 1 to 10; the modal abstract has 3
(one AUTO plus two humans).

- **Repeat submissions by the same reviewer** are resolved by keeping the latest
  `review_timestamp` for that (`abstract_id`, `reviewer`).
- **Disagreement between two humans** is resolved the same way — latest
  timestamp wins. There is no consensus meeting, no third-reviewer arbitration,
  and no recorded adjudication of conflicts.

Interrater agreement (`R/10_interrater.R`, `output/interrater_agreement.csv`):
**519 abstracts** reviewed by ≥ 2 humans, **98.1%** raw agreement, **Cohen's
κ = 0.994**.

κ was `NA` until 2026-09-03 because the `irr` package was not installed on the
machine producing the file. `R/10_interrater.R` carries on without it, so the gap was
invisible in the output. It matters: with 1,491 of 2,389
decisions being `no_match`, raw agreement is inflated by the base rate and κ is
the number that should be reported. Three things to know about it:

- The reviewers saw the algorithm's answer, which the app selects beforehand. So the
  agreement is partly agreement with the algorithm.
- The two figures count differently. Raw agreement asks whether *all* reviewers of an
  abstract agreed, and 10 of 519 times they did not. κ compares only the first two.
- It rests on one pair. R01 and R02 shared 480 abstracts and differed on 2. R03 shared 22
  with R01 (κ 0.35) and 41 with R02 (κ 0.62).

Reviewers per abstract among the human-reviewed set: 14 abstracts have one
reviewer, 507 have two, 12 have three.

---

## 6. From the sheet to the analysis

`R/06_analyze_results.R` calls two functions in
`R/utils_decisions.R`:

### `dedup_decisions_for_analysis(decisions)`

1. Drop rows with `NA` reviewer.
2. Compute the set of `abstract_id`s that have **any** non-`AUTO` reviewer.
3. Drop every `AUTO` row for those abstracts — **a human decision always
   outranks AUTO regardless of timestamp**. AUTO is retained where no human
   ruled, because discarding it would strand `probable`/`possible` abstracts at
   `NA` and silently shrink the denominator.
4. Within what remains, keep the latest `review_timestamp` per `abstract_id`.

2,389 rows → **1,153** rows, one per abstract. 533 are human, 620 are AUTO.

### `assign_final_published(results, decisions_deduped)`

The first rule that applies decides:

| Order | When | Published? |
|---:|---|---|
| 1 | the credited paper appeared before the congress | no |
| 2 | a **person** recorded `no_match` | no |
| 3 | the class is `definite` | yes |
| 4 | the decision is `match` | yes |
| 5 | the decision is `no_match`, from AUTO | no |
| 6 | the class is `no_match`, `no_candidates` or `excluded` | no |
| 7 | anything else | not settled (`NA`) |

The credited paper, `final_pmid`, is the one the reviewer named, or else the best
candidate.

Rules 1 and 2 are decisions of the principal investigator, both of 2026-09-05. Before
them a `definite` class came first. Rule 2 changed one abstract, AAGL2021_030. Three
`definite` abstracts still count as published beside a `no_match`, because that one came
from AUTO and no person has looked at them. Another 36 `definite` abstracts carry a
`skip` from AUTO and count as published too. Whether they should is still open. [OUTCOME_DEFINITION.md](OUTCOME_DEFINITION.md) gives the reasons, and
`tests/testthat/test-decision_precedence_bva.R` fails when the order changes.

---

## 7. Adjudication accounting — the numbers must close

**Coverage.** 1,153 deduplicated decisions. 957 join the cohort, and **196 are
on videos** that were later left out: 47 of the 48 that the journal lists as videos, and
the 149 that two reviewers marked. **Every one of the 957 cohort abstracts has exactly
one decision.** No cohort abstract is undecided.

### Deduplicated decisions, all 1,153

| Decision | n |
|---|---:|
| match | 133 |
| no_match | 808 |
| skip | 212 |
| **Total** | **1,153** |

### Restricted to the 957-abstract cohort

| Decision | n |
|---|---:|
| match | 130 |
| no_match | 763 |
| skip | 64 |
| **Total** | **957** |

### Algorithm classification × reviewer decision (cohort)

| classification | match | no_match | skip | total |
|---|---:|---:|---:|---:|
| definite | 83 | 4 | 36 | 123 |
| probable | 25 | 25 | 21 | 71 |
| possible | 11 | 107 | 3 | 121 |
| no_match | 24 | 573 | 2 | 599 |
| excluded | 4 | 33 | 2 | 39 |
| no_candidates | 0 | 4 | 0 | 4 |
| **total** | **147** | **746** | **64** | **957** |

### Final outcome

| Decision | n |
|---|---:|
| Confirmed publication (`final_published == TRUE`) | 179 |
| No publication (`final_published == FALSE`) | 754 |
| Unresolved (`final_published` is `NA`) | 24 |
| Skipped but still resolved by the cascade | 40 |
| Explicitly excluded from the analytical cohort | 0 |
| **Cohort total** | **957** |

The first three rows sum to 957. "Skipped but resolved" is a subset of the
first two rows (64 skips − 24 that fall through to `NA` = 40), not an
additional category.

### Where the 179 come from

| Route | n |
|---|---:|
| `classification == "definite"`, not overridden | 121 |
| Non-definite with a reviewer `match` | 58 |
| **Total published** | **179** |

Of the 58: 25 `probable`, 11 `possible` and 22 `no_match`. The 22 `no_match`
cases, 17 of them the rulings above, are abstracts the algorithm scored below 3 where a reviewer nevertheless
found the publication, a direct measure of the search layer's recall gap.

Two of the 123 `definite` abstracts are not counted. AAGL2015_010 has a paper
that predates its congress, and AAGL2021_030 carries a human `no_match`. Four
`excluded` and two `no_match` abstracts with a reviewer `match` are not counted
either, because their papers predate the congress. Both rules date from
2026-09-05; see [OUTCOME_DEFINITION.md](OUTCOME_DEFINITION.md).

**Seventeen of them are rulings of the PI** of 2026-12-25, entered on 2027-01-01. They are
listed in [pending_adjudications.csv](pending_adjudications.csv) and explained in appendix
A27.

### Where the 24 unresolved come from

| classification | manual_decision | n |
|---|---|---:|
| probable | skip, from AUTO | 21 |
| possible | skip, from AUTO | 3 |

**Nobody has looked at any of them.** Until 2027-01-01 there were 31 more, which two
reviewers had skipped because they were videos ([FAILURE_MODES.md](FAILURE_MODES.md) F27).

This is the **only** route to `NA`, and
`tests/testthat/test-decision_precedence_bva.R` checks it.

---

## 8. What happens when no human decision exists

If `output/manual_review_decisions.csv` is absent, `R/06_analyze_results.R` warns and sets `final_published = (classification ==
"definite")`. Every `probable`, `possible`, `no_match`, `excluded` and
`no_candidates` abstract becomes `FALSE`, no row is `NA`, and the reported rate
becomes 123/957 = 12.9% with a denominator of 957. A fresh checkout without
the decisions CSV therefore silently produces a different headline number with
no warning in the output files. The CSV **is** tracked in git, so this path only
fires if it is deleted.

If a decision exists for an abstract that is not in the cohort, the
`left_join` simply drops it — the 196 on videos.

If an abstract has no decision at all, its class alone settles it (rules 3, 6 and 7).
