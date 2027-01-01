<!-- GENERATED FILE. Do not edit by hand.
     Source: tests/expected_failures.yaml
     Regenerate: Rscript R/generate_decisions_pending.R -->

# Decisions pending

**20 questions are open, and 7 of them wait for a ruling by the author.** None of them is hidden: this repository keeps 20 tests failing on purpose, one for each question, so that it cannot be forgotten.

| | Question | Waits on |
|---|---|---|
| [1](#1-should-the-2022-congress-date-be-corrected-which-shortens-its-times-by-25-days) | Should the 2022 congress date be corrected, which shortens its times by 25 days? | a ruling |
| [2](#2-two-papers-are-each-credited-to-two-abstracts-which-abstract-does-each-belong-to-or-is-it-both) | Two papers are each credited to two abstracts. Which abstract does each belong to, or is it both? | a ruling |
| [3](#3-should-us-hospitals-that-are-coded-as-foreign-be-corrected) | Should US hospitals that are coded as foreign be corrected? | a ruling |
| [4](#4-should-sample-size-stay-in-the-model-although-it-is-unknown-for-most-of-2017-and-2018) | Should sample size stay in the model, although it is unknown for most of 2017 and 2018? | a ruling |
| [5](#5-should-what-is-read-from-the-text-count-as-missing-and-not-as-no-where-there-is-no-text) | Should what is read from the text count as missing, and not as "no", where there is no text? | a ruling |
| [6](#6-how-should-a-paper-count-that-was-online-before-the-search-ended-and-printed-after-it) | How should a paper count that was online before the search ended and printed after it? | a ruling |
| [7](#7-should-people-review-the-156-unclear-abstracts-that-nobody-has-looked-at) | Should people review the 156 unclear abstracts that nobody has looked at? | a ruling |
| [8](#8-should-pubmed-be-searched-again-by-title-now-that-this-search-works) | Should PubMed be searched again by title, now that this search works? | a new search |
| [9](#9-should-the-keyword-part-of-the-match-score-be-repaired-or-dropped-from-the-description) | Should the keyword part of the match score be repaired, or dropped from the description? | a new search |
| [10](#10-should-the-search-by-author-and-keywords-which-never-ran-be-run) | Should the search by author and keywords, which never ran, be run? | a new search |
| [11](#11-should-the-saved-search-record-be-replaced-since-it-holds-785-abstracts-that-are-not-in-the-study) | Should the saved search record be replaced, since it holds 785 abstracts that are not in the study? | a new search |
| [12](#12-should-the-log-of-the-sample-size-which-the-model-uses-be-a-column-of-the-published-data) | Should the log of the sample size, which the model uses, be a column of the published data? | a repair |
| [13](#13-should-senior-faculty-be-spelled-the-same-way-in-both-career-columns) | Should senior faculty be spelled the same way in both career columns? | a repair |
| [14](#14-should-the-column-that-flags-wrong-orcid-matches-be-repaired-or-removed) | Should the column that flags wrong ORCID matches be repaired, or removed? | a repair |
| [15](#15-should-career-stage-be-removed-since-it-is-known-for-only-3-abstracts) | Should career stage be removed, since it is known for only 3 abstracts? | a repair |
| [16](#16-should-columns-that-hold-a-single-value-be-removed-from-the-data) | Should columns that hold a single value be removed from the data? | a repair |
| [17](#17-which-of-two-text-rules-is-wrong-for-10-abstracts-that-report-significance-but-no-numbers) | Which of two text rules is wrong for 10 abstracts that report significance but no numbers? | a repair |
| [18](#18-should-pubmed-be-asked-for-the-260-missing-abstract-texts-that-were-never-requested) | Should PubMed be asked for the 260 missing abstract texts that were never requested? | a repair |
| [19](#19-should-the-list-of-conflicting-genders-be-made-again-to-match-the-data) | Should the list of conflicting genders be made again, to match the data? | a repair |
| [20](#20-should-the-comparison-of-abstract-and-paper-include-the-16-matches-that-only-a-reviewer-confirmed) | Should the comparison of abstract and paper include the 16 matches that only a reviewer confirmed? | a repair |

**A ruling** is a decision about the study. **A new search** would bring new candidate papers, which then have to be scored and reviewed. **A repair** is work on the code or the data that changes no result.

Not on this list, because no test stands for them: a look through 2012 to 2017 for videos that nobody has marked ([F27](FAILURE_MODES.md)), a check by hand of the gold standard ([F26](FAILURE_MODES.md)), and the matches that wait for a reviewer ([F20](FAILURE_MODES.md), [pending_adjudications.csv](pending_adjudications.csv)).

## How to settle one

1. Decide the question, and make the change or write down why things stay as they are.
2. Take the entry out of `tests/expected_failures.yaml`, and adapt the test if needed.
3. Run `Rscript R/generate_decisions_pending.R`, which makes this page again.

The checks stay green while exactly these tests fail. When one starts to pass, they turn red until its entry is gone.

## 1. Should the 2022 congress date be corrected, which shortens its times by 25 days?

**What is known.** config.yml has 6 November 2022. The meeting ran from 1 to 4 December 2022 in Aurora, Colorado. So every 2022 time is about 0.8 months too long. No abstract changes its outcome and the rate stays. The median stays at 13.7 months, and the lower quartile would move from 5.0 to 4.8. The 2023 date is right, and the other ten have not been checked.

**To decide.** Whether to correct the date and run the analysis again. It is best done once, together with the pending rulings, and after the other ten dates are checked.

**The test.** "the configured date falls inside the meeting where that is known" in `tests/testthat/test-congress_dates.R`. More in docs/technical_appendix.Rmd A28.

## 2. Two papers are each credited to two abstracts. Which abstract does each belong to, or is it both?

**What is known.** PMID 32604198 is credited to AAGL2019_036 and AAGL2019_081, two reviews of hidden uterine cancer that may have been published as one. PMID 39490893 is credited to AAGL2022_081 and AAGL2023_027. It is about retained products of conception and fits the second. The 162 published abstracts therefore rest on 160 papers.

**To decide.** For each of the two papers: one abstract, or both. The evidence is in output/shared_publication_matches.csv.

**The test.** "no PMID is counted as the publication of more than one abstract" in `tests/testthat/test-cycle06_scoring_composite.R`. More in docs/FAILURE_MODES.md F17.

## 3. Should US hospitals that are coded as foreign be corrected?

**What is known.** The two columns disagree for 18 of 159 abstracts. Most of that is no fault: one looks at the affiliations on the abstract and the other at the first author's affiliation on the paper, which can differ. But hospitals such as Beth Israel in Boston count as foreign, 14 in all (docs/FAILURE_MODES.md F22). Until 2026-09-04 US states also stood in the country column. That is repaired.

**To decide.** Whether to correct the 14 and run the models again. The chance of a paper would be 6.4 points lower for US abstracts instead of 6.3, so the finding would stay. The test should then compare only what has to agree.

**The test.** "is_us_based agrees with first_author_country" in `tests/testthat/test-cycle12_covariate_integrity.R`. More in tests/loop/LEDGER.md cycle 12.

## 4. Should sample size stay in the model, although it is unknown for most of 2017 and 2018?

**What is known.** The sample size is unknown for 13% of the evaluated abstracts of 2013 and 92% of those of 2018, because 2017 and 2018 have no text to read it from. The logistic model does not leave these abstracts out. It sets a missing sample size to 0, so all congresses take part, and for 2017 and 2018 the term says little more than that the text is missing.

**To decide.** Keep the term and name the limitation, mark a missing size with a term of its own, or drop it. It has no clear effect today (OR 0.96, p = 0.22).

**The test.** "model covariate missingness does not vary sharply by congress year" in `tests/testthat/test-cycle12_covariate_integrity.R`. More in tests/loop/LEDGER.md cycle 12.

## 5. Should what is read from the text count as missing, and not as "no", where there is no text?

**What is known.** 275 of 957 abstracts have no text: all 187 of 2017 and 2018, and 88 of 2012 to 2016. Four of them were withdrawn. For the other 271, every yes/no variable that is read from the text says "no", which means "not seen". The congresses without text do not stand out in the rate: 2017 has the lowest (5.6%) and 2018 one of the highest (26.7%).

**To decide.** Count these values as missing, which takes the abstracts out of models that use them, or keep "no" and say so. Getting the texts would settle it, and needs access to the printed supplements.

**The test.** "abstract_word_count is zero only for abstracts with no text" in `tests/testthat/test-cycle14_text_flags_and_tables.R`. More in tests/loop/LEDGER.md cycle 14.

## 6. How should a paper count that was online before the search ended and printed after it?

**What is known.** AAGL2022_077 became a paper that was online before the search ended on 2026-04-01 and is dated by its printed issue, August 2026. The time to publication is therefore 44.8 months, where an unpublished abstract of that year is followed for 40.8. It is one of 251 dated papers. That the printed issue gives the date was decided on 2026-09-05.

**To decide.** Leave it, or count such a paper as published on the last day of the search. It changes one time and no rate.

**The test.** "no publication event falls outside its own censoring horizon" in `tests/testthat/test-cycle19_congress_dates.R`. More in tests/loop/LEDGER.md cycle 19.

## 7. Should people review the 156 unclear abstracts that nobody has looked at?

**What is known.** The pipeline listed 243 abstracts for people to review. For 156 of them the only decision in the log is the algorithm's own.

**To decide.** Review them, or say in the methods that the algorithm settled more than half of the unclear cases. 24 of them are the abstracts that are left out of the rate.

**The test.** "every queued abstract received a human decision" in `tests/testthat/test-cycle22_decision_log.R`. More in tests/loop/LEDGER.md cycle 22.

## 8. Should PubMed be searched again by title, now that this search works?

**What is known.** The search by title found something for 3 of 1,742 abstracts (0.2%), because short words were left out of the phrase. That was repaired in April 2026, and the search has not been run again since.

**To decide.** Running it can bring new candidates, which have to be scored and reviewed.

**The test.** "no search strategy is silently contributing nothing" in `tests/testthat/test-cycle04_validation_sensitivity.R`. More in docs/PUBLICATION_SEARCH.md section 8.

## 9. Should the keyword part of the match score be repaired, or dropped from the description?

**What is known.** The score is described as having ten parts, and one of them, keywords, is 0 for every abstract. It compares single words from the abstract with the keyword phrases of the paper, and three of them never agree.

**To decide.** A repair would change scores and classes, and with them the basis of the human review. So either it is repaired together with a new search, or the methods say nine parts.

**The test.** "no scoring component is structurally dead" in `tests/testthat/test-cycle06_scoring_composite.R`. More in docs/MATCHING_ALGORITHM.md section 1.

## 10. Should the search by author and keywords, which never ran, be run?

**What is known.** Six ways of searching PubMed are defined, and five ever ran. The one by author and keywords needs a column of keywords, which the abstracts do not have.

**To decide.** Running it would widen the candidates, which have to be scored and reviewed. Otherwise the methods should say five.

**The test.** "every search strategy the builder defines can actually be built" in `tests/testthat/test-cycle17_search_layer.R`. More in tests/loop/LEDGER.md cycle 17.

## 11. Should the saved search record be replaced, since it holds 785 abstracts that are not in the study?

**What is known.** data/processed/pubmed_strategy_results.csv covers 1,742 abstracts. 588 of them come from an earlier reading of the 2023 supplement that held each item several times, and 197 are videos, which are not in the study.

**To decide.** None on its own. A new search would replace the file, so this goes with the question on the title search.

**The test.** "no artefact references an abstract the parse never produced" in `tests/testthat/test-cycle21_id_integrity.R`. More in tests/loop/LEDGER.md cycle 21.

## 12. Should the log of the sample size, which the model uses, be a column of the published data?

**What is known.** R/06_analyze_results.R makes log_sample_size while it runs and does not save it. Nobody who holds only the published table can fit the same model without knowing that a missing sample size is set to 0 first.

**To decide.** Save the column, or leave the term out of the model.

**The test.** "every aim3 term maps to a column in the exported dataset" in `tests/testthat/test-cycle12_covariate_integrity.R`. More in tests/loop/LEDGER.md cycle 12.

## 13. Should senior faculty be spelled the same way in both career columns?

**What is known.** career_stage says "faculty_senior" where orcid_career_stage says "senior_faculty", so code that joins the two treats them as different.

**To decide.** None for the study. Pick one spelling and change the other.

**The test.** "practice_type and career_stage emit only documented values" in `tests/testthat/test-cycle13_enrichment_quality.R`. More in tests/loop/LEDGER.md cycle 13.

## 14. Should the column that flags wrong ORCID matches be repaired, or removed?

**What is known.** orcid_false_positive is meant to mark ORCID records of another person with the same name. It is FALSE for all 953 abstracts it covers, so it has never marked one.

**To decide.** Find out whether the check works, then repair it or remove the column.

**The test.** "orcid_false_positive is a live flag rather than a constant" in `tests/testthat/test-cycle13_enrichment_quality.R`. More in tests/loop/LEDGER.md cycle 13.

## 15. Should career stage be removed, since it is known for only 3 abstracts?

**What is known.** career_stage is read from the affiliation on the paper and is known for 3 of 957 abstracts.

**To decide.** Remove it, or find a better source. Nothing in the results uses it.

**The test.** "career_stage resolves for a usable share of the cohort" in `tests/testthat/test-cycle13_enrichment_quality.R`. More in tests/loop/LEDGER.md cycle 13.

## 16. Should columns that hold a single value be removed from the data?

**What is known.** orcid_subspecialty is known for one abstract ("obstetrics"), and orcid_false_positive is always FALSE. Neither says anything, and both are in the published data.

**To decide.** Repair where they come from, or remove them.

**The test.** "no enrichment column is wholly missing or single-valued" in `tests/testthat/test-cycle13_enrichment_quality.R`. More in tests/loop/LEDGER.md cycle 13.

## 17. Which of two text rules is wrong for 10 abstracts that report significance but no numbers?

**What is known.** 10 abstracts are marked as reporting statistical significance and as giving no numbers. One of the two rules misreads them.

**To decide.** None for the study. Neither variable is in a model.

**The test.** "stat_sig_reported implies has_numeric_results" in `tests/testthat/test-cycle14_text_flags_and_tables.R`. More in tests/loop/LEDGER.md cycle 14.

## 18. Should PubMed be asked for the 260 missing abstract texts that were never requested?

**What is known.** 275 abstracts have no text, and R/02b_backfill_abstract_text.R asked PubMed for 15 of them. None of the 15 had a text there, so the other 260 may bring little.

**To decide.** None for the study. Run the step to the end and write down how many PubMed has.

**The test.** "every eligible abstract was at least attempted by the backfill" in `tests/testthat/test-cycle15_backfill_contract.R`. More in tests/loop/LEDGER.md cycle 15.

## 19. Should the list of conflicting genders be made again, to match the data?

**What is known.** data/processed/gender_conflicts.csv lists 231 abstracts whose gender sources disagree, 190 of them in the study, and the final data mark 228. The list was not saved with the last run.

**To decide.** None for the study. Run R/10e_merge_demographics.R and save the list.

**The test.** "gender_conflict marks exactly the abstracts in the conflict log" in `tests/testthat/test-cycle20_gender_resolution.R`. More in tests/loop/LEDGER.md cycle 23.

## 20. Should the comparison of abstract and paper include the 16 matches that only a reviewer confirmed?

**What is known.** data/processed/fidelity_checks.csv compares 194 abstracts, those with the class definite (123) or probable (71), with their papers. 16 of the 162 published abstracts are not in it: 11 of the class possible and 5 no_match, which a reviewer matched by hand.

**To decide.** Adding them changes no result. It could show that one of these papers is another study, and that would need a ruling.

**The test.** "fidelity checks cover the published abstracts, and only those" in `tests/testthat/test-cycle23_validation_fidelity.R`. More in tests/loop/LEDGER.md cycle 23.

