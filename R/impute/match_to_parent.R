match_to_parent <- function(data, name_col, ref_names, prefix) {
  
  # Step 1: Standardise names (whitespace, bracketed subgenus)
  clean_name <- data[[name_col]] |>
    stringr::str_remove("(?<=^[A-Z][a-z-]{1,40}) \\([A-Z][a-z]+\\)") |>
    stringr::str_squish()
  
  # Step 2: Extract "Genus species" only where something follows it.
  # Phrase names ("Acacia sp. Foo") and hybrids ("a x b") return NA.
  parent <- stringr::str_extract(
    clean_name,
    "^[A-Z][a-z-]+ (?!(?:sp|spp|cf|aff) )[a-z-]{2,}(?= \\S)"
  )
  parent[stringr::str_detect(clean_name, " [x\u00d7] ")] <- NA_character_
  
  # Step 3: Prefer an exact match, then fall back to the parent
  level <- dplyr::case_when(
    clean_name %in% ref_names ~ "exact",
    !is.na(parent) & parent %in% ref_names ~ "parent_species",
    .default = "none"
  )
  
  # Step 4: Add <prefix>_match_name (join key) and <prefix>_match_level (flag)
  data[[paste0(prefix, "_match_name")]] <- dplyr::case_when(
    level == "exact" ~ clean_name,
    level == "parent_species" ~ parent,
    .default = NA_character_
  )
  data[[paste0(prefix, "_match_level")]] <- level
  data
}