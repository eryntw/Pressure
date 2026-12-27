#' Summarise IUCN threat impacts
#'
#' Aggregates IUCN Level-2 threat scores into Level-1 categories and
#' computes species-level cumulative threat pressure.
#'
#' Species that have not been assessed by the IUCN get `NA` for every threat
#' metric, because their threats are unknown. Species that have been assessed
#' but have no listed threat get 0.
#'
#' @param scored_threat A data.frame containing IUCN threat scoring output.
#' Must contain columns:
#' `scientific_name`, `common`, `code`, `threat_lv1`,
#' `severity_score`, `scope_score`, `timing_score`,
#' `score_amean`, and `score_gmean`.
#' Which codes count as "not assessed" is set by [clean_redlist_code()].
#'
#' @return A named list with two data.frames:
#' \describe{
#'   \item{Lv1_summary}{One row per species x Level-1 threat category}
#'   \item{species_summary}{One row per species}
#' }
#' Both include `iucn_assessed` (logical).
#' @export
#'
#' @importFrom dplyr mutate group_by ungroup summarise if_else coalesce first
summarise_iucn_threat <- function(scored_threat){
  
  required_cols <- c(
    "scientific_name",
    "common",
    "code",
    "threat_lv1",
    "severity_score",
    "scope_score",
    "timing_score",
    "score_amean",
    "score_gmean"
  )
  
  missing_cols <- setdiff(required_cols, names(scored_threat))
  
  if(length(missing_cols) > 0){
    stop(
      "Input data is missing columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  # Step 1: Flag assessed species ----------
  # A species counts as assessed if any of its rows has a valid Red List code
  flagged <- scored_threat |>
    dplyr::mutate(
      iucn_assessed = !is.na(clean_redlist_code(code))
    ) |>
    dplyr::group_by(scientific_name, common) |>
    dplyr::mutate(iucn_assessed = any(iucn_assessed)) |>
    dplyr::ungroup() |>
    # Step 2: Missing score = 0 if assessed, NA if not assessed ----------
  dplyr::mutate(
    score_gmean = dplyr::if_else(
      iucn_assessed,
      dplyr::coalesce(as.numeric(score_gmean), 0),
      NA_real_
    )
  )
  
  # Step 3: Level 1 threat summary ----------
  # No na.rm here: the only NAs left are unassessed species, and they must
  # carry through (sum(NA, na.rm = TRUE) would turn them back into 0)
  Lv1_summary <- flagged |>
    dplyr::group_by(scientific_name, common, iucn_assessed, threat_lv1) |>
    dplyr::summarise(
      score_sum_lv1 = sum(score_gmean),       # cumulative Lv1 pressure
      score_max_lv1 = max(score_gmean),       # strongest Lv1 threat
      n_lv2         = sum(score_gmean > 0),   # how many specific processes
      .groups = "drop"
    )
  
  # Step 4: Species summary ----------
  species_summary <- Lv1_summary |>
    dplyr::group_by(scientific_name, common, iucn_assessed) |>
    dplyr::summarise(
      score_sum_sp = sum(score_sum_lv1),      # total cumulative pressure
      score_max_sp = max(score_max_lv1),      # strongest single threat
      n_lv1        = dplyr::if_else(          # number of major threat types
        dplyr::first(iucn_assessed),
        sum(!is.na(threat_lv1)),
        NA_integer_
      ),
      n_lv2_total  = sum(n_lv2),              # number of specific threats
      .groups = "drop"
    )
  
  # Step 5: Return both ----------
  list(
    Lv1_summary = Lv1_summary,
    species_summary = species_summary
  )
}