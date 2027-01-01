# 06c_session_snapshot.R - record the R version and packages of a run
#
# Why this exists
# ---------------
# When a later run disagrees with the committed outputs, this record shows
# whether R or a package has changed in between.
#
# mysterycall::mysterycall_session_snapshot() writes R version, platform, the
# seed and every loaded package version. It is base-R only.
#
# It records what was used and does not let anyone reinstall it. renv.lock,
# which scripts/build_lockfile.R writes, is for that.
#
# Reads:  config.yml
# Writes: output/session_snapshot.txt
# Needs:  the mysterycall package
# Run:    Rscript R/06c_session_snapshot.R

suppressPackageStartupMessages({
  library(here); library(cli); library(config)
})

cli_h2("Session snapshot")

snapshot_path <- here("output", "session_snapshot.txt")
cfg <- config::get(file = here("config.yml"))

if (requireNamespace("mysterycall", quietly = TRUE)) {
  mysterycall::mysterycall_session_snapshot(
    file  = snapshot_path,
    seeds = cfg$pipeline$seed,
    notes = paste0(
      "abstract_lifetime pipeline. Cohort and outputs under output/. ",
      "mysterycall pinned at 42d66d92 (see docs/REPRODUCIBILITY.md)."
    ),
    quiet = TRUE
  )
  cli_alert_success("Wrote {snapshot_path}")
} else {
  # A plain fallback so a machine without the package still leaves a record.
  cli_alert_warning("mysterycall not installed - writing a reduced snapshot")
  si <- utils::sessionInfo()
  writeLines(c(
    "=== REPRODUCIBILITY SNAPSHOT (reduced) ===",
    paste("Date/Time:", format(Sys.time())),
    paste("R Version:", si$R.version$version.string),
    paste("Platform: ", si$platform),
    paste("Seed:     ", cfg$pipeline$seed),
    "",
    "=== LOADED PACKAGES ===",
    vapply(c(si$otherPkgs, si$loadedOnly),
           function(p) sprintf("%-30s %s", p$Package, p$Version), character(1))
  ), snapshot_path)
  cli_alert_success("Wrote {snapshot_path} (reduced)")
}
