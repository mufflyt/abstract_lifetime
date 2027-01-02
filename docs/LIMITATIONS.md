# Known limitations

What to know before using a number from this study. Ordered by what it affects.
The tags F1 to F27 refer to [FAILURE_MODES.md](FAILURE_MODES.md), and A1 to A34
to the [technical appendix](technical_appendix.Rmd).

---

## The publication rate

**1. The rate is probably too low, because the search lost papers it had found.**
Until 2026-12-31 the step that merges the search results dropped two kinds of
papers: every regular JMIG paper of 2012 to 2023, and every paper already listed
for another abstract. Reviewers later linked papers to 32 abstracts that the
pipeline had left unmatched, and the searches had found 27 of those papers. The
code is fixed. The committed results are not re-run, so 19.2% still carries the
loss (F20).

**2. The abstracts are the first part of each program, not a random sample.**
ScienceDirect's listing shows about 100 items per congress, against 392 to 852 in
the full supplement: 1,154 of 7,711 items in all. What was captured is the first
pages in printed order. Two congresses, 2022 and 2023, are complete for oral
presentations. The other ten stop inside the oral block.

- The rate falls with position in the program (odds ratio 0.557 across the
  captured pages, p = 0.043, adjusted for year), so a complete program would
  probably give a lower rate. Randomized trials are more frequent in the last
  captured fifth, which works the other way.
- Read the rate as one for **oral presentations early in the program**.
- It cannot be repaired today. ScienceDirect answers HTTP 403, no supplement PDFs
  are held, and CrossRef does not say which items are orals. A23 gives the
  evidence and a costed plan. (F1)

"Supplement item" means a CrossRef record whose page begins with `S`. The same
query also returns 526 regular articles, which gives 8,237 if they are counted.

**3. 24 abstracts have no settled outcome.** The matching was not sure of them and no
person has looked. They are left out of the denominator. All are from 2012 to 2017, so
they are older than the rest (p = 0.009); nothing else sets them clearly apart. The rate would be
18.7% if none of them was published and 21.2% if all were
(`output/unresolved_vs_evaluated.csv`).

**4. Videos may be left from 2012 to 2017.** The study is about oral presentations, and
the journal's headings do not tell all videos apart. Two reviewers found 149 under an
oral heading, all from 2018 to 2021, and these were left out on 2027-01-01, after the
first results were known. For the 572 abstracts of 2012 to 2017, the log holds a person's decision on 9.
The notes of the two reviewers agree word for word, so the 149 rest on one look (F27).

**5. Two papers are each credited to two abstracts.** The 179 published abstracts
rest on 160 papers. That can be right, because two abstracts can become one
paper. They are marked in `final_pmid_shared` and listed in
`output/shared_publication_matches.csv` (F17).

**6. A failed search looks like an empty one.** When a service did not answer, the
abstract was marked as searched with nothing found. Only the newest search, by
author in OpenAlex, tells the two apart (F5). A finished abstract is also not
searched again after a query has changed (F6).

**7. Reviewers saw the algorithm's answer.** The app shows the score and selects
the algorithm's choice beforehand, so the agreement between reviewers (97.3%,
kappa 0.987) is partly agreement with the algorithm.

**8. How good the matching is has not been measured.** The 50 abstracts of the "gold
standard" were looked up by a computer search that misses papers. Against them half of the
algorithm's matches look wrong, and most of those are confirmed papers. Don't quote the
sensitivity, specificity or predictive values (F26).

## Time to publication

**9. Dates are those of the printed issue.** Online publication is earlier and is
not read. Eleven exclusions of papers older than their congress rest on a year
alone, which counts as 1 January. A change would alter every score, and with it
the basis of the human review (F14).

**10. The 2022 congress is dated 25 days early** in `config.yml`, 6 November instead
of 1 December. Its times run about 0.8 months too long. No outcome changes and
the median stays at 13.6 months, but the lower quartile would move from 5.7 to
5.0. Apart from 2023, the other years have not been checked (F19, A28).

## The covariates

**11. 275 abstracts have no text, among them all 187 of 2017 and 2018.** Everything
derived from the text is near zero for them. The main models do not include the year (F3).
The model that does gives the same answer for randomized trials (A31).

**12. The number of authors comes from two sources.** ScienceDirect cuts a list at
five names. For the 316 lists it cut, the count comes from OpenAlex, which agrees
with every list that was not cut apart from one that names a guideline group. The
earlier result, that larger teams publish more with each author, came from the cut
lists and does not hold with the full counts (A30).

**13. Gender is mostly inferred from names.** It comes from a registry for 203 of
934 abstracts. 155 rest on a single initial, and the sources disagree for 228. The
difference between male and female first authors rests on this.

**14. 14 abstracts from US hospitals count as foreign,** because "Israel" is found in
"Beth Israel" and "Mexico" in "New Mexico" (F22). The publication rate does not
use this variable. With the 14 corrected, the difference between US and other abstracts is
3.7 points instead of 3.6, and still not clear.

**15. Two tables are not publication rates.** `aim1_by_practice_type.csv` and
`aim1_by_subspecialty.csv` use the affiliation on the matched paper, which only
published abstracts have. Columns in both files show this (F4).

## The models

**16. Two terms do not have a constant effect:** number of authors (p = 0.041) and US
location (p = 0.004). The reported model stratifies on both, which restores the
assumption (global p = 0.613). The effect of the number of authors is also given
as it changes over time.

**17. One of the ten parts of the matching score never adds a point.** The keyword
part is 0 for every abstract. Repairing it would change every score, with the
consequence named in point 9.

## Reproducing the numbers

**18. The results can be rebuilt, the searches cannot.** `Rscript reproduce.R`
rebuilds every table from a fresh copy and compares it with the saved one, and GitHub
does so after every change. What the sources answered in April 2026 is saved and not
asked again, because they change. Scoring the same candidates with today's PubMed
records gives another best score for 14 of the 1,106 abstracts and another class for
two, and no other published abstract (A32).

**19. OpenAlex answered nothing for two congresses.** In April 2026 it returned no
paper for any abstract of 2016 and 2020, and for only 12 of the 52 of 2019. All
abstracts were searched there again on 2026-12-31 with another search, and what it
found waits for a ruling ([FAILURE_MODES.md](FAILURE_MODES.md) F24).
