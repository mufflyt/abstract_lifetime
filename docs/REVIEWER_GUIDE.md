# Reviewer guide

How to decide, in the review app, whether an abstract became a paper. For how the
decisions are used afterwards, see [ADJUDICATION.md](ADJUDICATION.md).

## The question

Is this paper the full version of this abstract? Say yes when it reports the same
study: the same question, patients and methods, usually with some of the same
authors.

These do not stand in the way of a match:

- a different title
- more or fewer patients
- a different author order, or some different authors.

These rule one out:

- **The paper has no PMID.** Only papers in PubMed count.
- **It is the abstract itself,** printed in the congress supplement.
- **It appeared before the congress.** You can still mark it as a match. The
  analysis then counts the abstract as not published.

## In the app

Open <https://mufflyt.shinyapps.io/aagl-adjudication/>. The first start takes 10 to
15 seconds.

1. Enter your initials, 2 to 4 letters. They show which decisions are yours.
   Pseudonyms replace them before anything is published.
2. In the sidebar, set **Algorithm classification** to **Probable** or
   **Possible**. Those need a person. You can look at the others too, and correct
   them.
3. Read the abstract on the left. The papers on the right are sorted by score.
   Press a row to read its abstract.
4. Choose one:
   - **Confirmed match**: the top paper is the right one. If it is another paper
     in the list, select it and press **Use selected PMID**. If it is not in the
     list, type its PMID under **Override PMID**.
   - **No match found**: none of them is, and you know of no other.
   - **Skip / Unsure**: you cannot tell. An abstract that stays here is left out
     of the publication rate.
5. Add a note when the reason is not obvious, and press **Save Decision**.

**If the abstract is a video,** write "video" in the note, choose Skip / Unsure, and tell
whoever runs the study. The analysis does not read the notes.

**Skip / Unsure is selected when no choice was made**, so check the choice before
you save.

| Key | Does |
|---|---|
| `m`, `n`, `s` | match, no match, skip |
| `Enter` | save |
| `←` `→` or `[` `]` | previous, next abstract |

The keys work when the cursor is not in a text box.

## Good to know

- **The algorithm's answer is selected beforehand.** Decide from the abstract and
  the paper, not from the score.
- **Somebody else may have decided already.** The app warns you. Record your own
  decision all the same: two independent ones are worth more.
- **You can change your mind.** Save again. The latest decision counts, and the
  earlier ones stay in the log.
- **Rows marked AUTO** are the algorithm's own. Yours replaces them.
- **Everything is saved at once** to a shared Google Sheet. You can close the page
  and go on later.
