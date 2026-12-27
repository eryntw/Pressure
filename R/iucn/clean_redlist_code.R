#' Standardise IUCN Red List category codes
#'
#' Maps legacy categories to current ones and turns "not assessed" codes into
#' `NA`, so every function uses the same rule for what counts as assessed.
#'
#' @param code Character vector of Red List codes.
#'
#' @return Character vector of current codes (`CR`, `EN`, `VU`, `NT`, `LC`,
#' `DD`, `EX`, `EW`), with `NA` for species not assessed.
#' @export
clean_redlist_code <- function(code){
  
  # Step 1: Normalise case and whitespace ----------
  code <- toupper(trimws(as.character(code)))
  
  # Step 2: Legacy categories to current, not assessed to NA ----------
  dplyr::case_when(
    code == "LR/NT" ~ "NT",                       # 1994 Lower Risk/near threatened
    code == "LR/CD" ~ "NT",                       # 1994 conservation dependent
    code == "LR/LC" ~ "LC",                       # 1994 Lower Risk/least concern
    code == "E"     ~ "EN",                       # pre-1994 Endangered
    code == "V"     ~ "VU",                       # pre-1994 Vulnerable
    code %in% c("NA", "NE", "N/A", "") ~ NA_character_,
    .default = code
  )
}

