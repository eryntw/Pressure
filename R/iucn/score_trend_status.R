#' Score population trend and IUCN conservation status
#'
#' Converts IUCN population trend and Red List category into numeric scores
#' suitable for threat or vulnerability analyses.
#'
#' @param data A data frame.
#' @param trend_col Column containing population trend.
#' @param status_col Column containing IUCN Red List status.
#' @param unknown_trend Score given to an assessed species whose trend is
#' "Unknown" or missing. Default 2 (same as stable); use `NA_real_` to treat
#' it as missing.
#'
#' @return The input data frame with three new columns:
#'   `trend_score`, `status_score` and `TrendxStatus`.
#'
#' @details
#' Population trend scoring:
#'   Decreasing = 3, Stable = 2, Increasing = 1, Unknown = `unknown_trend`
#'
#' IUCN status scoring (legacy codes mapped by [clean_redlist_code()]):
#'   CR = 5, EN = 4, VU = 3, NT = 2, LC = 1
#'
#' Species not assessed (code `NA`, "NA", "NE" or blank) get `NA` for all
#' three scores. `DD`, `EX` and `EW` get `NA` for `status_score` and
#' `TrendxStatus`, since they are not threat categories.
#' @export
score_trend_status <- function(data, trend_col, status_col, unknown_trend = 2){
  
  trend_col  <- rlang::ensym(trend_col)
  status_col <- rlang::ensym(status_col)
  
  # Step 1: Lookup tables ----------
  trend_lookup <- c(
    "decreasing" = 3,
    "stable"     = 2,
    "increasing" = 1,
    "unknown"    = unknown_trend
  )
  
  status_lookup <- c(
    "CR" = 5,
    "EN" = 4,
    "VU" = 3,
    "NT" = 2,
    "LC" = 1
  )
  
  data |>
    dplyr::mutate(
      
      # Step 2: Flag assessed species ----------
      .code     = clean_redlist_code(!!status_col),
      .assessed = !is.na(.code),
      
      # Step 3: Population trend (missing trend = unknown) ----------
      .trend = stringr::str_to_lower(trimws(as.character(!!trend_col))),
      .trend = dplyr::coalesce(.trend, "unknown"),
      trend_score = dplyr::if_else(
        .assessed,
        unname(trend_lookup[.trend]),
        NA_real_
      ),
      
      # Step 4: Red List status (DD, EX, EW and not assessed fall to NA) ----------
      status_score = unname(status_lookup[.code]),
      
      # Step 5: Combined ----------
      TrendxStatus = trend_score * status_score
    ) |>
    dplyr::select(-c(.code, .assessed, .trend))
}