# 08_make_figures.R - draw the manuscript's figures, except the flow chart
#
# Figures 2 to 8 are for the main text and S1 to S4 for the supplement.
# Figure 1, the flow chart, comes from R/strobe_flowchart.R. Uses the outcome
# that 06_analyze_results.R settled.
#
# Reads:  config.yml, output/abstracts_with_matches.csv,
#         output/manual_review_decisions.csv,
#         output/aim2b_cox_regression.csv,
#         output/aim4_strategy_performance.csv,
#         output/model_predictor_stability.csv,
#         output/cox_time_varying_hr.csv, output/cox_ph_terms.csv
# Writes: in output/figures/: classification_tiers.{csv,png},
#         figure2_km_curve.{png,pdf}, figure3_km_by_year.{png,pdf},
#         figure4_subgroup_rates.{png,pdf}, figure5_cox_forest.{png,pdf},
#         figure6_time_to_pub.{png,pdf},
#         figure7_predictor_stability.{png,pdf},
#         figure8_timevarying_*.{png,pdf},
#         figureS1_pub_rate_by_year.{png,pdf},
#         figureS2_strategy_perf.{png,pdf}, figureS3_score_dist.{png,pdf},
#         figureS4_class_by_year.{png,pdf}
# Needs:  nothing else
# Run:    Rscript R/08_make_figures.R

library(here)
library(readr)
library(dplyr)
library(ggplot2)
library(cli)
library(config)
library(survival)
library(tidyr)
source(here("R", "utils_congresses.R"))
source(here("R", "utils_decisions.R"))

cfg <- config::get(file = here("config.yml"))

dir.create(here("output", "figures"), showWarnings = FALSE, recursive = TRUE)

cli_h2("Generating Figures")

results <- read_csv(here("output", "abstracts_with_matches.csv"), show_col_types = FALSE)

# Determine final published status.
# Precedence and the outcome cascade live in R/utils_decisions.R so that this
# script cannot drift from R/06_analyze_results.R. See docs/FAILURE_MODES.md F9.
if (file.exists(here("output", "manual_review_decisions.csv"))) {
  decisions <- read_csv(here("output", "manual_review_decisions.csv"), show_col_types = FALSE)
  results <- assign_final_published(results, dedup_decisions_for_analysis(decisions))
  # 06 refreshes months_to_pub against the credited PMID before applying the
  # pre-congress exclusion; this script does not, so recomputing the cascade
  # alone is not enough to match it. Adopt the settled outcome instead. 06 runs
  # first in 00_run_all.R. See R/utils_decisions.R.
  results <- adopt_analysis_outcome(results)
} else {
  results <- results |>
    mutate(final_published = classification == "definite")
}

n_congresses <- length(unique(results$congress_year))
year_range <- paste0(min(results$congress_year, na.rm = TRUE), "-",
                     max(results$congress_year, na.rm = TRUE))
n_total <- nrow(results)
# Count abstracts that are GENUINELY unresolved, not ones the algorithm merely
# labelled "probable". Every probable/possible abstract has since been human
# adjudicated, so the old count reported 81 "pending" when nothing was pending.
# What remains unresolved is the set a reviewer marked "skip", which leaves
# final_published as NA and drops the abstract from the rate denominator.
n_unresolved <- sum(is.na(results$final_published))

theme_pub <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "bottom"
  )

congress_colors <- c(
  "2012" = "#E41A1C", "2013" = "#377EB8", "2014" = "#4DAF4A",
  "2015" = "#984EA3", "2016" = "#FF7F00", "2017" = "#A6761D",
  "2018" = "#A65628", "2019" = "#F781BF", "2020" = "#999999",
  "2021" = "#66C2A5", "2022" = "#FC8D62", "2023" = "#8DA0CB"
)

# ============================================================
# MAIN FIGURE 1: STROBE flow diagram
# ============================================================
cli_alert_info("Figure 1: Flow diagram")

n_video_excluded <- 48
n_scraped <- n_total + n_video_excluded
n_with_candidates <- sum(results$n_candidates > 0, na.rm = TRUE)
n_definite_fig <- sum(results$classification == "definite", na.rm = TRUE)
n_probable_fig <- sum(results$classification == "probable", na.rm = TRUE)
n_possible_fig <- sum(results$classification == "possible", na.rm = TRUE)
n_no_match_fig <- sum(results$classification %in% c("no_match", "no_candidates"), na.rm = TRUE)
n_excluded_fig <- sum(results$classification == "excluded", na.rm = TRUE)

flow <- tibble::tibble(
  step = c("Total abstracts parsed", "Video excluded", "Oral included",
           "Searched", "With candidates", "No candidates",
           # n_no_match_fig folds classification == "no_candidates" into
           # classification == "no_match". Naming the step "No match" made the
           # label disagree with the quantity and double-counted the
           # no-candidate abstracts against the separate step above.
           "Definite", "Probable", "Possible", "Excluded",
           "No match or no candidates"),
  n = c(n_scraped, n_video_excluded, n_total, n_total,
        n_with_candidates, n_total - n_with_candidates,
        n_definite_fig, n_probable_fig, n_possible_fig,
        n_excluded_fig, n_no_match_fig)
)
write_csv(flow, here("output", "figures", "classification_tiers.csv"))

tryCatch({
  if (requireNamespace("DiagrammeR", quietly = TRUE)) {
    grViz_code <- sprintf('
    digraph flow {
      graph [rankdir=TB, fontname="Arial", fontsize=12, nodesep=0.5, ranksep=0.6,
             bgcolor=white, splines=ortho]
      node [shape=box, style="filled", fontname="Arial", fontsize=11,
            width=3.2, height=0.7, penwidth=1.5, color="#333333"]
      edge [arrowsize=0.8, color="#333333", penwidth=1.2]

      id [label="Abstracts identified from JMIG\\nsupplement issues, 2012-2023\\n(12 congresses)\\nn = %d", fillcolor="white"]
      ex [label="Excluded: video presentations\\nn = %d", fillcolor="white"]
      inc [label="Oral presentations included\\nn = %d", fillcolor="white"]
      search [label="Publication search\\n6 databases: PubMed, CrossRef,\\nEurope PMC, OpenAlex,\\nSemantic Scholar, DOI-chain\\nreverse citations", fillcolor="white"]
      cand [label="Abstracts with candidate\\npublications identified\\nn = %d", fillcolor="white"]
      nocand [label="No candidates\\nidentified\\nn = %d", fillcolor="white"]
      score [label="Composite scoring\\n(10 components: title, abstract,\\nauthor, journal, date matching)", fillcolor="white"]
      def [label="Definite match\\n(score >= 7, text evidence)\\nn = %d", fillcolor="#D5E8D4", color="#82B366"]
      prob [label="Probable match\\n(score 3-7, text evidence)\\nn = %d", fillcolor="#FFF2CC", color="#D6B656"]
      poss [label="Possible match\\n(weak evidence or ties)\\nn = %d", fillcolor="#FFE6CC", color="#D79B00"]
      nomatch [label="No match or no candidates\\nn = %d", fillcolor="#F8CECC", color="#B85450"]
      excl [label="Excluded\\n(pre-conference\\npublication)\\nn = %d", fillcolor="#E1D5E7", color="#9673A6"]

      id -> inc
      id -> ex [style=dashed, constraint=false]
      inc -> search
      search -> cand
      search -> nocand [style=dashed, constraint=false]
      cand -> score
      score -> def
      score -> prob
      score -> poss
      score -> nomatch
      score -> excl [style=dashed]

      {rank=same; id; ex}
      {rank=same; cand; nocand}
      {rank=same; def; prob; poss; nomatch; excl}
    }',
    n_scraped, n_video_excluded, n_total,
    n_with_candidates, n_total - n_with_candidates,
    n_definite_fig, n_probable_fig, n_possible_fig,
    n_no_match_fig, n_excluded_fig)

    g <- DiagrammeR::grViz(grViz_code)
    html_file <- tempfile(fileext = ".html")
    htmlwidgets::saveWidget(g, html_file, selfcontained = TRUE)
    if (requireNamespace("webshot2", quietly = TRUE)) {
      webshot2::webshot(html_file, here("output", "figures", "classification_tiers.png"),
                        vwidth = 1000, vheight = 900, zoom = 3)
      cli_alert_success("Figure 1 saved")
    }
  }
}, error = function(e) cli_alert_warning("Flow diagram failed: {e$message}"))

# ============================================================
# MAIN FIGURE 2: Kaplan-Meier cumulative publication curve (pooled)
# ============================================================
cli_alert_info("Figure 2: KM curve (pooled)")

km_data <- results |>
  filter(!is.na(final_published)) |>
  mutate(
    time = if_else(final_published & !is.na(months_to_pub),
                   months_to_pub,
                   as.numeric(difftime(as.Date(cfg$pubmed$date_end, "%Y/%m/%d"),
                                       conference_date_for(congress_year, cfg),
                                       units = "days")) / 30.44),
    event = as.integer(final_published)
  ) |>
  filter(time > 0)

if (nrow(km_data) > 0) {
  km_fit <- survfit(Surv(time, event) ~ 1, data = km_data)
  km_df <- tibble(time = km_fit$time, surv = 1 - km_fit$surv,
                  lower = 1 - km_fit$upper, upper = 1 - km_fit$lower)

  last_event_time <- max(km_df$time[c(TRUE, diff(km_df$surv) > 0)], na.rm = TRUE)
  x_max <- min(last_event_time + 12, max(km_df$time))
  km_df_trunc <- km_df |> filter(time <= x_max)

  fig2 <- ggplot(km_df_trunc, aes(x = time, y = surv)) +
    geom_step(linewidth = 1, color = "#2166AC") +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#2166AC") +
    scale_y_continuous(labels = scales::percent_format(), limits = c(0, NA)) +
    scale_x_continuous(breaks = seq(0, 120, by = 12)) +
    labs(
      title = "Cumulative Publication Rate Over Time",
      subtitle = sprintf("AAGL %s - %d published; %d unresolved (excluded from denominator)",
                         year_range, sum(km_data$event == 1), n_unresolved),
      x = "Months Since Conference",
      y = "Cumulative Publication Rate"
    ) +
    theme_pub

  ggsave(here("output", "figures", "figure2_km_curve.png"), fig2,
         width = 8, height = 5, dpi = 300)
  ggsave(here("output", "figures", "figure2_km_curve.pdf"), fig2,
         width = 8, height = 5)
  cli_alert_success("Figure 2 saved")
}

# ============================================================
# MAIN FIGURE 3: KM curves stratified by congress year
# ============================================================
cli_alert_info("Figure 3: KM curves by congress year")

if (nrow(km_data) > 0 && "congress_year" %in% names(km_data)) {
  year_counts <- km_data |> count(congress_year)
  viable_years <- year_counts$congress_year[year_counts$n >= 10]
  km_strat <- km_data |> filter(congress_year %in% viable_years)

  if (length(viable_years) >= 2) {
    km_fit_strat <- survfit(Surv(time, event) ~ congress_year, data = km_strat)
    strata_names <- names(km_fit_strat$strata)
    km_strat_df <- list()
    idx <- 0
    for (s_i in seq_along(strata_names)) {
      n_s <- km_fit_strat$strata[s_i]
      rows <- (idx + 1):(idx + n_s)
      yr <- gsub("congress_year=", "", strata_names[s_i])
      km_strat_df[[s_i]] <- tibble(time = km_fit_strat$time[rows],
                                    surv = 1 - km_fit_strat$surv[rows],
                                    congress_year = yr)
      idx <- idx + n_s
    }
    km_strat_df <- bind_rows(km_strat_df)

    # Truncate
    km_strat_df <- km_strat_df |> filter(time <= x_max)

    fig3 <- ggplot(km_strat_df, aes(x = time, y = surv, color = congress_year)) +
      geom_step(linewidth = 0.8, alpha = 0.85) +
      scale_y_continuous(labels = scales::percent_format(), limits = c(0, NA)) +
      scale_x_continuous(breaks = seq(0, 120, by = 12)) +
      scale_color_manual(values = congress_colors) +
      labs(
        title = "Cumulative Publication Rate by Congress Year",
        subtitle = sprintf("AAGL %s - %d abstracts across %d congresses",
                           year_range, nrow(km_strat), length(viable_years)),
        x = "Months Since Conference",
        y = "Cumulative Publication Rate",
        color = "Congress Year"
      ) +
      theme_pub +
      theme(legend.position = "right")

    ggsave(here("output", "figures", "figure3_km_by_year.png"), fig3,
           width = 10, height = 6, dpi = 300)
    ggsave(here("output", "figures", "figure3_km_by_year.pdf"), fig3,
           width = 10, height = 6)
    cli_alert_success("Figure 3 saved")
  }
}

# ============================================================
# MAIN FIGURE 4: Publication rate by subgroup (combined panel)
# ============================================================
cli_alert_info("Figure 4: Publication rate by subgroup")

subgroup_data <- list()

# By study design (top 6)
if ("study_design" %in% names(results)) {
  sd <- results |>
    filter(!is.na(final_published)) |>
    group_by(study_design) |>
    summarise(n = n(), rate = mean(final_published) * 100, .groups = "drop") |>
    filter(n >= 10) |>
    arrange(desc(rate)) |>
    head(6) |>
    mutate(category = "Study Design", subgroup = study_design)
  subgroup_data <- c(subgroup_data, list(sd))
}

# By practice type
if ("practice_type" %in% names(results)) {
  pt <- results |>
    filter(!is.na(final_published), !is.na(practice_type)) |>
    group_by(practice_type) |>
    summarise(n = n(), rate = mean(final_published) * 100, .groups = "drop") |>
    filter(n >= 5) |>
    arrange(desc(rate)) |>
    mutate(category = "Practice Type", subgroup = practice_type)
  subgroup_data <- c(subgroup_data, list(pt))
}

# By subspecialty (top 6)
if ("subspecialty" %in% names(results)) {
  sp <- results |>
    filter(!is.na(final_published), !is.na(subspecialty)) |>
    group_by(subspecialty) |>
    summarise(n = n(), rate = mean(final_published) * 100, .groups = "drop") |>
    filter(n >= 5) |>
    arrange(desc(rate)) |>
    head(6) |>
    mutate(category = "Subspecialty", subgroup = subspecialty)
  subgroup_data <- c(subgroup_data, list(sp))
}

# By US vs international
by_us <- results |>
  filter(!is.na(final_published)) |>
  group_by(is_us_based) |>
  summarise(n = n(), rate = mean(final_published) * 100, .groups = "drop") |>
  mutate(category = "Geography",
         subgroup = if_else(is_us_based, "US-based", "International"))
subgroup_data <- c(subgroup_data, list(by_us))

# By gender
if ("gender_unified" %in% names(results)) {
  by_gen <- results |>
    filter(!is.na(final_published), !is.na(gender_unified)) |>
    group_by(gender_unified) |>
    summarise(n = n(), rate = mean(final_published) * 100, .groups = "drop") |>
    mutate(category = "First Author Gender", subgroup = gender_unified)
  subgroup_data <- c(subgroup_data, list(by_gen))
}

if (length(subgroup_data) > 0) {
  all_sub <- bind_rows(subgroup_data) |>
    mutate(
      label = paste0(subgroup, " (n=", n, ")"),
      category = factor(category, levels = unique(category))
    )

  fig4 <- ggplot(all_sub, aes(x = reorder(label, rate), y = rate)) +
    geom_col(fill = "#2166AC", alpha = 0.8, width = 0.7) +
    geom_text(aes(label = sprintf("%.1f%%", rate)), hjust = -0.1, size = 3) +
    coord_flip() +
    facet_wrap(~ category, scales = "free_y", ncol = 1) +
    labs(
      title = "Publication Rate by Subgroup",
      subtitle = sprintf("AAGL %s - definite + reviewer-confirmed matches", year_range),
      x = "",
      y = "Publication Rate (%)"
    ) +
    theme_pub +
    theme(
      strip.text = element_text(face = "bold", size = 11),
      panel.grid.major.y = element_blank()
    )

  ggsave(here("output", "figures", "figure4_subgroup_rates.png"), fig4,
         width = 10, height = 12, dpi = 300)
  ggsave(here("output", "figures", "figure4_subgroup_rates.pdf"), fig4,
         width = 10, height = 12)
  cli_alert_success("Figure 4 saved")
}

# ============================================================
# MAIN FIGURE 5: Cox PH forest plot
# ============================================================
cli_alert_info("Figure 5: Cox PH forest plot")

cox_path <- here("output", "aim2b_cox_regression.csv")
if (file.exists(cox_path)) {
  cox <- read_csv(cox_path, show_col_types = FALSE) |>
    filter(term != "(Intercept)") |>
    mutate(
      label = case_when(
        term == "is_rctTRUE" ~ "RCT design",
        term == "log_sample_size" ~ "Sample size (log)",
        term == "is_academicTRUE" ~ "Academic affiliation",
        term == "is_us_basedTRUE" ~ "US-based",
        term == "n_authors" ~ "Number of authors",
        term == "gender_unifiedmale" ~ "Male first author",
        term == "practice_typecommunity" ~ "Community (vs Academic)",
        term == "practice_typemilitary_va" ~ "Military/VA (vs Academic)",
        term == "practice_typeprivate_practice" ~ "Private practice (vs Academic)",
        term == "practice_typeresearch_institute" ~ "Research institute (vs Academic)",
        term == "is_multicenterTRUE" ~ "Multicenter study",
        term == "has_fundingTRUE" ~ "Funding reported",
        TRUE ~ gsub("TRUE$", "", gsub("_", " ", term))
      ),
      label = factor(label, levels = rev(label)),
      significant = p.value < 0.05
    ) |>
    filter(!is.na(estimate), estimate > 0, !is.na(conf.low))

  if (nrow(cox) > 0) {
    fig5 <- ggplot(cox, aes(x = estimate, y = label)) +
      geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
      geom_errorbar(aes(xmin = conf.low, xmax = pmin(conf.high, 15)),
                    width = 0.25, linewidth = 0.6, orientation = "y") +
      geom_point(aes(color = significant), size = 3) +
      scale_color_manual(values = c("TRUE" = "#D32F2F", "FALSE" = "#333333"),
                         labels = c("TRUE" = "p < 0.05", "FALSE" = "NS"),
                         name = "") +
      scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 8)) +
      labs(
        title = "Predictors of Time to Publication",
        subtitle = "Cox Proportional Hazards Model - Hazard Ratios with 95% CI",
        x = "Hazard Ratio (log scale)",
        y = ""
      ) +
      theme_pub +
      theme(panel.grid.major.y = element_blank(),
            legend.position = "bottom",
            legend.justification = "center")

    ggsave(here("output", "figures", "figure5_cox_forest.png"), fig5,
           width = 9, height = 6, dpi = 300)
    ggsave(here("output", "figures", "figure5_cox_forest.pdf"), fig5,
           width = 9, height = 6)
    cli_alert_success("Figure 5 saved")
  }
}

# ============================================================
# MAIN FIGURE 6: Time to publication histogram
# ============================================================
cli_alert_info("Figure 6: Time to publication histogram")

published <- results |>
  filter(final_published & !is.na(months_to_pub) & months_to_pub > 0)

if (nrow(published) > 0) {
  med_ttp <- median(published$months_to_pub)

  fig6 <- ggplot(published, aes(x = months_to_pub)) +
    geom_histogram(binwidth = 3, fill = "#2166AC", color = "white", alpha = 0.8) +
    geom_vline(aes(xintercept = med_ttp), linetype = "dashed",
               color = "#B2182B", linewidth = 1) +
    labs(
      title = "Time from Conference Presentation to Full Publication",
      subtitle = sprintf("AAGL %s (n = %d published; %d unresolved, excluded from denominator)",
                         year_range, nrow(published), n_unresolved),
      x = "Months to Publication",
      y = "Number of Abstracts"
    ) +
    theme_pub +
    annotate("text", x = med_ttp + 1, y = Inf, vjust = 2, hjust = 0,
             label = sprintf("Median: %.1f mo", med_ttp),
             color = "#B2182B", fontface = "italic")

  ggsave(here("output", "figures", "figure6_time_to_pub.png"), fig6,
         width = 8, height = 5, dpi = 300)
  ggsave(here("output", "figures", "figure6_time_to_pub.pdf"), fig6,
         width = 8, height = 5)
  cli_alert_success("Figure 6 saved")
}

# ============================================================
# SUPPLEMENTARY FIGURES
# ============================================================
cli_h3("Supplementary Figures")

# S1: Publication rate by congress year
cli_alert_info("Figure S1: Publication rate by year")
if ("congress_year" %in% names(results)) {
  year_rates <- results |>
    filter(!is.na(final_published)) |>
    group_by(congress_year) |>
    summarise(n = n(), n_published = sum(final_published),
              rate = mean(final_published) * 100, .groups = "drop") |>
    mutate(congress_year = factor(congress_year))

  figS1 <- ggplot(year_rates, aes(x = congress_year, y = rate, fill = congress_year)) +
    geom_col(alpha = 0.85, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.0f%%\n(%d/%d)", rate, n_published, n)),
              vjust = -0.3, size = 3) +
    scale_fill_manual(values = congress_colors) +
    scale_y_continuous(limits = c(0, max(year_rates$rate, na.rm = TRUE) * 1.3),
                       labels = scales::percent_format(scale = 1)) +
    labs(title = "Publication Rate by AAGL Congress Year",
         subtitle = sprintf("Definite + reviewer-confirmed matches (n = %d)", n_total),
         x = "Congress Year", y = "Publication Rate") +
    theme_pub

  ggsave(here("output", "figures", "figureS1_pub_rate_by_year.png"), figS1,
         width = 10, height = 6, dpi = 300)
  ggsave(here("output", "figures", "figureS1_pub_rate_by_year.pdf"), figS1,
         width = 10, height = 6)
  cli_alert_success("Figure S1 saved")
}

# S2: Search strategy comparison
cli_alert_info("Figure S2: Search strategy performance")
strat_path <- here("output", "aim4_strategy_performance.csv")
if (file.exists(strat_path)) {
  strat <- read_csv(strat_path, show_col_types = FALSE) |>
    filter(!is.na(n_found_correct)) |>
    mutate(strategy = factor(strategy, levels = strategy[order(n_found_correct)]))

  figS2 <- ggplot(strat, aes(x = strategy, y = n_found_correct)) +
    geom_col(fill = "#2166AC", alpha = 0.8) +
    geom_text(aes(label = sprintf("%d (%.0f%%)", n_found_correct, pct_found)),
              hjust = -0.1, size = 3.5) +
    coord_flip() +
    labs(title = "Search Strategy Contribution to Correct Matches",
         x = "Search Strategy", y = "Number of Correct Matches Found") +
    theme_pub + theme(panel.grid.major.y = element_blank())

  ggsave(here("output", "figures", "figureS2_strategy_perf.png"), figS2,
         width = 8, height = 5, dpi = 300)
  ggsave(here("output", "figures", "figureS2_strategy_perf.pdf"), figS2,
         width = 8, height = 5)
  cli_alert_success("Figure S2 saved")
}

# S3: Score distribution
cli_alert_info("Figure S3: Score distribution")
scores <- results |> filter(!is.na(best_score) & best_score > 0)
if (nrow(scores) > 0) {
  figS3 <- ggplot(scores, aes(x = best_score, fill = classification)) +
    geom_histogram(binwidth = 0.5, color = "white", alpha = 0.8) +
    scale_fill_manual(values = c(
      "definite" = "#1B9E77", "probable" = "#D95F02", "possible" = "#E7298A",
      "no_match" = "#7570B3", "excluded" = "#666666", "no_candidates" = "#999999"
    )) +
    geom_vline(xintercept = cfg$scoring$auto_accept, linetype = "dashed", color = "#1B9E77") +
    geom_vline(xintercept = cfg$scoring$manual_review, linetype = "dashed", color = "#D95F02") +
    labs(title = "Distribution of Best Match Scores",
         subtitle = "Dashed lines show definite and probable thresholds",
         x = "Match Score", y = "Count", fill = "Classification") +
    theme_pub

  ggsave(here("output", "figures", "figureS3_score_dist.png"), figS3,
         width = 8, height = 5, dpi = 300)
  ggsave(here("output", "figures", "figureS3_score_dist.pdf"), figS3,
         width = 8, height = 5)
  cli_alert_success("Figure S3 saved")
}

# S4: Classification by year
cli_alert_info("Figure S4: Classification by year")
if ("congress_year" %in% names(results)) {
  class_by_year <- results |>
    filter(!is.na(congress_year), !is.na(classification)) |>
    count(congress_year, classification) |>
    mutate(congress_year = factor(congress_year),
           classification = factor(classification,
             levels = c("definite", "probable", "possible", "no_match", "excluded", "no_candidates")))

  figS4 <- ggplot(class_by_year, aes(x = congress_year, y = n, fill = classification)) +
    geom_col(position = "fill", alpha = 0.85) +
    scale_fill_manual(values = c(
      "definite" = "#1B9E77", "probable" = "#D95F02", "possible" = "#E7298A",
      "no_match" = "#7570B3", "excluded" = "#666666", "no_candidates" = "#999999"
    )) +
    scale_y_continuous(labels = scales::percent_format()) +
    labs(title = "Match Classification Breakdown by Congress Year",
         x = "Congress Year", y = "Proportion", fill = "Classification") +
    theme_pub

  ggsave(here("output", "figures", "figureS4_class_by_year.png"), figS4,
         width = 10, height = 6, dpi = 300)
  ggsave(here("output", "figures", "figureS4_class_by_year.pdf"), figS4,
         width = 10, height = 6)
  cli_alert_success("Figure S4 saved")
}

cli_alert_success("All figures generated in output/figures/")

# ============================================================
# Figure 7: Predictor stability
# ============================================================
# The regression tables report point estimates and intervals. Neither says how
# much a term depends on which abstracts happened to be sampled. This plots the
# bootstrap retention frequencies from R/06d_model_stability.R so the reader can
# see which terms are robust.
stab_path <- here("output", "model_predictor_stability.csv")
if (file.exists(stab_path)) {
  stab <- read_csv(stab_path, show_col_types = FALSE)

  LABELS <- c(
    n_authors       = "Number of authors",
    is_rct          = "Randomized trial",
    is_academic     = "Academic affiliation",
    is_us_based     = "US-based",
    log_sample_size = "log(sample size)",
    is_multicenter  = "Multicenter",
    gender_unified  = "First-author gender (inferred)"
  )

  stab_plot <- stab |>
    mutate(
      label = ifelse(predictor %in% names(LABELS), LABELS[predictor], predictor),
      label = factor(label, levels = label[order(retention_frequency)]),
      band = case_when(retention_frequency >= 90 ~ "Robust (>=90%)",
                       retention_frequency >= 70 ~ "Moderate (70-89%)",
                       TRUE ~ "Unstable (<70%)"),
      band = factor(band, levels = c("Robust (>=90%)", "Moderate (70-89%)",
                                     "Unstable (<70%)"))
    )

  p7 <- ggplot(stab_plot, aes(x = retention_frequency, y = label, fill = band)) +
    geom_col(width = 0.68) +
    geom_vline(xintercept = c(70, 90), linetype = "dashed",
               colour = "grey40", linewidth = 0.4) +
    geom_text(aes(label = sprintf("%.1f%%", retention_frequency)),
              hjust = -0.15, size = 3.4, colour = "grey20") +
    scale_x_continuous(limits = c(0, 108), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0))) +
    scale_fill_manual(values = c("Robust (>=90%)" = "#1B5E20",
                                 "Moderate (70-89%)" = "#F9A825",
                                 "Unstable (<70%)" = "#B71C1C"),
                      drop = FALSE) +
    labs(
      title = sprintf(
        "Predictors that stay significant when the sample changes: %d of %d",
        sum(stab_plot$retention_frequency >= 70), nrow(stab_plot)),
      subtitle = sprintf(
        "Share of %s bootstrap refits in which each term stays significant at p < 0.05",
        format(stab$n_boot[1], big.mark = ",")),
      x = "Retention frequency", y = NULL, fill = NULL,
      caption = "Logistic model of publication. Source: output/model_predictor_stability.csv"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      plot.title = element_text(face = "bold"),
      plot.caption = element_text(colour = "grey45", size = 8)
    )

  ggsave(here("output", "figures", "figure7_predictor_stability.png"), p7,
         width = 8, height = 4.6, dpi = 300, bg = "white")
  ggsave(here("output", "figures", "figure7_predictor_stability.pdf"), p7,
         width = 8, height = 4.6)
  cli_alert_success("Figure 7 saved: predictor stability")
} else {
  cli_alert_info("No model_predictor_stability.csv - skipping figure 7")
}

# ---------------------------------------------------------------
# Figure 8: The hazard ratio the PH model was averaging
# ---------------------------------------------------------------
# A term that violates proportional hazards has one hazard ratio in the Cox
# table, which is an average over follow-up. This plots what that average
# conceals. The constant is drawn as a reference line so the gap is visible
# rather than asserted.
tv_path <- here("output", "cox_time_varying_hr.csv")
ph_path <- here("output", "aim2b_cox_regression.csv")
zph_path <- here("output", "cox_ph_terms.csv")

if (file.exists(tv_path) && file.exists(ph_path) && file.exists(zph_path)) {
  tv <- read_csv(tv_path, show_col_types = FALSE)
  ph <- read_csv(ph_path, show_col_types = FALSE)
  zph <- read_csv(zph_path, show_col_types = FALSE)

  for (v in unique(tv$term)) {
    d8 <- tv |> filter(term == v)
    const <- ph$estimate[ph$term == v]
    one_more <- if (v == "n_authors") "additional author" else paste("unit of", v)

    p8 <- ggplot(d8, aes(x = months, y = hazard_ratio)) +
      geom_hline(yintercept = 1, linetype = "dotted", colour = "grey40") +
      geom_ribbon(aes(ymin = conf_low, ymax = conf_high),
                  fill = "#1B5E20", alpha = 0.15) +
      geom_line(colour = "#1B5E20", linewidth = 0.9) +
      geom_point(colour = "#1B5E20", size = 2) +
      scale_x_continuous(breaks = d8$months) +
      labs(
        title = sprintf("How the effect of each %s changes with time", one_more),
        subtitle = if (length(const) == 1) sprintf(
          paste0("Green: the hazard ratio at each time, with its 95%% confidence interval.",
                 "\nRed dashes: one value for all times, %.2f. Dotted line: no effect."),
          const) else "Hazard ratio at each time, with its 95% confidence interval",
        x = "Months since the congress",
        y = sprintf("Hazard ratio of publication\nper %s", one_more),
        caption = sprintf(
          "Cox model with a log-time interaction. Test of a constant effect: p = %.3f. Source: output/cox_time_varying_hr.csv",
          zph$p[zph$term == v])
      ) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(colour = "grey45", size = 8)
      )

    if (length(const) == 1) {
      p8 <- p8 + geom_hline(yintercept = const, linetype = "dashed",
                            colour = "#B71C1C", linewidth = 0.7)
    }

    stem <- here("output", "figures", sprintf("figure8_timevarying_%s", v))
    ggsave(paste0(stem, ".png"), p8, width = 8, height = 4.6, dpi = 300, bg = "white")
    ggsave(paste0(stem, ".pdf"), p8, width = 8, height = 4.6)
    cli_alert_success("Figure 8 saved: time-varying HR for {v}")
  }
} else {
  cli_alert_info("No cox_time_varying_hr.csv - skipping figure 8")
}
