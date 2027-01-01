# utils_chance_labels.R - the words for each group in sentences and figures.
#
# Kept apart from the code that writes the sentences, so that a change of words
# is a change in one place.

#' The name of each group of the AAGL study, as a reader should see it
#' @return A tibble with the columns `predictor`, `group` and `group_name`.
#' @noRd
aagl_group_names <- function() {
  tibble::tribble(
    ~predictor,       ~group,   ~group_name,
    "is_rct",         "TRUE",   "randomized trials",
    "is_rct",         "FALSE",  "all other study designs",
    "is_academic",    "TRUE",   "abstracts from academic centers",
    "is_academic",    "FALSE",  "abstracts from other institutions",
    "is_us_based",    "TRUE",   "abstracts from the United States",
    "is_us_based",    "FALSE",  "abstracts from other countries",
    "gender_unified", "male",   "abstracts with a male first author",
    "gender_unified", "female", "abstracts with a female first author",
    "is_multicenter", "TRUE",   "abstracts that describe a multicenter study",
    "is_multicenter", "FALSE",  "all other abstracts")
}
