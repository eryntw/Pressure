#' Get the latest global IUCN assessment ID for a species
#'
#' `iucnredlist::assessments_by_name()` returns every assessment IUCN holds for
#' a species: all years and all regions. This keeps the latest global one only,
#' so a regional status is never used by mistake.
#'
#' @param api IUCN API object
#' @param genus Character, genus name
#' @param species Character, species name
#' @return A single assessment ID, or NULL if there is no global assessment
#'
get_global_assessment_id <- function(api, genus, species) {
  
  # Step 1: Look up all assessments. Only a 404 means "not found"; any other
  # error (e.g. 429 rate limit) is passed on so map_iucn_data() can retry it
  assess <- tryCatch(
    iucnredlist::assessments_by_name(api, genus, species),
    error = function(e) {
      if (grepl("404", conditionMessage(e))) return(data.frame())
      stop(e)
    }
  )
  
  if (nrow(assess) == 0) {
    message("No IUCN assessment found for ", genus, " ", species)
    return(NULL)
  }
  
  # Step 2: Keep the latest global assessment (scope code 1 = Global)
  assess_global <- assess |>
    dplyr::filter(latest, as.character(scopes_code) == "1") |>
    dplyr::arrange(dplyr::desc(year_published))
  
  if (nrow(assess_global) == 0) {
    message("Only regional or historic IUCN assessments for ", genus, " ", species)
    return(NULL)
  }
  
  assess_global$assessment_id[1]
}