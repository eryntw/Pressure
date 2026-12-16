# Fill missing Status indicators with the median of species in the same listing
# group; fall back to the overall median when the group has < min_group_n values.
# Returns list($data, $diagnostics) so imputed cells stay queryable.
impute_status_by_group <- function(idata, status_cols, group_col, min_group_n = 5) {
  status_cols <- intersect(status_cols, names(idata))
  
  long <- idata |>
    dplyr::mutate(grp = dplyr::coalesce(as.character(.data[[group_col]]), "unlisted")) |>
    dplyr::select(uCode, grp, dplyr::all_of(status_cols)) |>
    tidyr::pivot_longer(dplyr::all_of(status_cols), names_to = "iCode", values_to = "value")
  
  ## group and overall medians per indicator ##
  grp_stats <- long |>
    dplyr::group_by(iCode, grp) |>
    dplyr::summarise(
      grp_median = stats::median(value, na.rm = TRUE),
      grp_n = sum(!is.na(value)),
      .groups = "drop",
    )
  all_stats <- long |>
    dplyr::group_by(iCode) |>
    dplyr::summarise(all_median = stats::median(value, na.rm = TRUE), .groups = "drop")
  
  filled <- long |>
    dplyr::left_join(grp_stats, by = c("iCode", "grp")) |>
    dplyr::left_join(all_stats, by = "iCode") |>
    dplyr::mutate(
      imputed_from = dplyr::case_when(
        !is.na(value) ~ NA_character_,
        grp_n >= min_group_n ~ "group_median",
        TRUE ~ "overall_median",
      ),
      # NA imputed_from falls through to the observed value
      value = dplyr::case_when(
        imputed_from == "group_median" ~ grp_median,
        imputed_from == "overall_median" ~ all_median,
        TRUE ~ value,
      )
    )
  
  wide <- filled |>
    dplyr::select(uCode, iCode, value) |>
    tidyr::pivot_wider(names_from = iCode, values_from = value)
  
  data <- idata |>
    dplyr::select(-dplyr::all_of(status_cols)) |>
    dplyr::left_join(wide, by = "uCode") |>
    dplyr::relocate(dplyr::all_of(names(idata)))
  stopifnot(nrow(data) == nrow(idata))
  
  diagnostics <- filled |>
    dplyr::filter(!is.na(imputed_from)) |>
    dplyr::select(uCode, grp, iCode, imputed_from, value)
  
  list(data = data, diagnostics = diagnostics)
}