# 10_interrater.R - measure how often two reviewers agree
#
# Uses abstracts of the cohort that at least two people decided, with the
# latest decision of each. Reports the share on which they agree, and Cohen's kappa.
# Rulings of the principal investigator, made after the reviews, are left out.
#
# Reads:  output/manual_review_decisions.csv,
#         data/processed/abstracts_cleaned.csv
# Writes: output/interrater_agreement.csv
# Needs:  the irr package for kappa. Without it kappa is NA
# Run:    Rscript R/10_interrater.R

suppressPackageStartupMessages({
  library(here); library(config); library(cli); library(dplyr); library(readr)
  library(tibble)
})

source(here("R", "utils_pending_adjudications.R"))

cli_h2("Interrater Agreement")

decisions_path <- here("output", "manual_review_decisions.csv")
if (!file.exists(decisions_path)) {
  cli_alert_warning("No manual_review_decisions.csv found — skipping interrater")
  write_csv(tibble(metric = "n_multi_reviewed", value = 0),
            here("output", "interrater_agreement.csv"))
} else {

# Videos are not part of the study, so the decisions on them don't count here.
cohort <- read_csv(here("data", "processed", "abstracts_cleaned.csv"),
                   show_col_types = FALSE)
decisions <- read_csv(decisions_path, show_col_types = FALSE) |>
  filter(abstract_id %in% cohort$abstract_id)

if (!"reviewer" %in% names(decisions) || !"manual_decision" %in% names(decisions)) {
  cli_alert_warning("Decisions file missing reviewer or manual_decision columns")
  write_csv(tibble(metric = "n_multi_reviewed", value = 0),
            here("output", "interrater_agreement.csv"))
} else {

# Deduplicate: latest decision per (abstract_id, reviewer)
deduped <- keep_independent_reviews(decisions) |>
  filter(!is.na(reviewer), reviewer != "AUTO") |>
  group_by(abstract_id, reviewer) |>
  arrange(desc(review_timestamp)) |>
  slice(1) |>
  ungroup()

# Find abstracts with 2+ distinct human reviewers
multi <- deduped |>
  group_by(abstract_id) |>
  filter(n_distinct(reviewer) >= 2) |>
  ungroup()

if (nrow(multi) == 0) {
  cli_alert_warning("No abstracts with 2+ human reviewers — cannot compute kappa")
  write_csv(tibble(metric = "n_multi_reviewed", value = 0),
            here("output", "interrater_agreement.csv"))
} else {

n_abstracts <- length(unique(multi$abstract_id))
cli_alert_info("{n_abstracts} abstracts reviewed by 2+ reviewers")

# For each pair, check agreement
pairs <- multi |>
  group_by(abstract_id) |>
  summarise(
    reviewers = paste(unique(reviewer), collapse = "+"),
    decisions = paste(sort(unique(manual_decision)), collapse = "+"),
    agree = n_distinct(manual_decision) == 1,
    .groups = "drop"
  )

pct_agree <- round(mean(pairs$agree) * 100, 1)
cli_alert_info("Raw agreement: {pct_agree}%")

# Cohen's kappa (requires irr package)
kappa_val <- NA_real_
if (requireNamespace("irr", quietly = TRUE) && n_abstracts >= 5) {
  reviewer_pairs <- multi |>
    group_by(abstract_id) |>
    arrange(reviewer) |>
    mutate(rater_num = row_number()) |>
    filter(rater_num <= 2) |>
    ungroup()

  wide <- reviewer_pairs |>
    select(abstract_id, rater_num, manual_decision) |>
    tidyr::pivot_wider(names_from = rater_num, values_from = manual_decision,
                       names_prefix = "rater_")

  if (nrow(wide) >= 5 && all(c("rater_1", "rater_2") %in% names(wide))) {
    k <- tryCatch(
      irr::kappa2(wide |> select(rater_1, rater_2)),
      error = function(e) NULL
    )
    if (!is.null(k)) {
      kappa_val <- round(k$value, 3)
      cli_alert_success("Cohen's kappa: {kappa_val} (p = {round(k$p.value, 4)})")
    }
  }
}

result <- tibble(
  metric = c("n_multi_reviewed", "pct_agreement", "cohens_kappa"),
  value = c(n_abstracts, pct_agree, kappa_val)
)
write_csv(result, here("output", "interrater_agreement.csv"))
cli_alert_success("Interrater agreement saved")
print(result)

} # end nrow(multi) > 0
} # end column check
} # end file exists
