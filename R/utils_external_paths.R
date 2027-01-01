# utils_external_paths.R — resolve paths to data that lives outside the repo.
#
# These files (the ABOG NPI export, the NPPES/Open Payments DuckDB mirror) are
# large, licensed, or both, so they sit on the operator's machine rather than in
# version control. The paths to them are therefore machine-specific, and a
# machine-specific path embedded in a script is two problems at once: it makes
# the script non-portable, and it publishes the operator's username, home
# directory layout and external volume names to anyone who reads the repository.
#
# Resolution order, highest first:
#   1. the named environment variable (set it in .Renviron, which is gitignored)
#   2. config.yml: external_data$<key>
#   3. "" — treated as absent
#
# Every caller must degrade gracefully when the result is "" or does not exist.
# None of these inputs is required to reproduce the headline results; they
# enrich author demographics only. See docs/REPRODUCIBILITY.md.

#' Resolve an external data path without hard-coding a personal location.
#'
#' @param key Character scalar. Name under `external_data:` in config.yml, such
#'   as `"nppes_duckdb_path"`.
#' @param env_var Character scalar. Environment variable that overrides it, such
#'   as `"NPPES_DUCKDB_PATH"`.
#' @param cfg List or `NULL`. The parsed config. Read from config.yml when
#'   `NULL`.
#' @return Character scalar. The path as it was set, with `~` expanded, or `""`
#'   when it is set nowhere. The file is not checked: see
#'   [external_available()].
#'
#' @importFrom config get
#' @importFrom here here
#'
#' @examples
#' # 1. The path set in config.yml.
#' machine_config <- list(external_data = list(nppes_duckdb_path = "data/n.db"))
#' external_path(key = "nppes_duckdb_path", env_var = "NPPES_EXAMPLE_PATH",
#'               cfg = machine_config)
#' #> [1] "data/n.db"
#'
#' # 2. The environment variable wins over config.yml.
#' Sys.setenv(NPPES_EXAMPLE_PATH = "elsewhere/nppes.duckdb")
#' external_path(key = "nppes_duckdb_path", env_var = "NPPES_EXAMPLE_PATH",
#'               cfg = machine_config)
#' #> [1] "elsewhere/nppes.duckdb"
#' Sys.unsetenv("NPPES_EXAMPLE_PATH")
#'
#' # 3. Set in neither place: an empty string, which callers treat as absent.
#' external_path(key = "abog_npi_path", env_var = "ABOG_EXAMPLE_PATH",
#'               cfg = machine_config)
#' #> [1] ""
external_path <- function(key, env_var, cfg = NULL) {
  if (is.null(cfg)) {
    cfg <- tryCatch(config::get(file = here::here("config.yml")),
                    error = function(e) NULL)
  }
  from_cfg <- tryCatch(cfg$external_data[[key]], error = function(e) NULL)
  if (is.null(from_cfg) || length(from_cfg) == 0 || is.na(from_cfg[1])) {
    from_cfg <- ""
  }
  p <- Sys.getenv(env_var, unset = from_cfg)
  if (!nzchar(p)) return("")
  path.expand(p)
}

#' Is an external input actually available on this machine?
#'
#' @param path Character scalar. A path from [external_path()].
#' @return Logical scalar. `FALSE` for `""` and for a path that does not exist.
#'
#' @examples
#' # 1. A file that is there.
#' present_file <- tempfile(fileext = ".csv")
#' writeLines("npi", present_file)
#' external_available(path = present_file)
#' #> [1] TRUE
#'
#' # 2. An unset path, as external_path() returns it.
#' external_available(path = "")
#' #> [1] FALSE
#'
#' # 3. A path that points at nothing, such as an unplugged drive.
#' external_available(path = "no_such_drive/npi.csv")
#' #> [1] FALSE
external_available <- function(path) nzchar(path) && file.exists(path)
