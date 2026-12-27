library(targets)
library(dplyr)
library(tarchetypes)
library(crew)

tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages, 
               controller = crew::crew_controller_local(workers = 2))

# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# tar source -------
tar_source()

regcontSA <- tar_read(regcontSA, store = tars$setup$store)
sdm_summary <- tar_read(sdm_summary, store = tars$sdmstats$store)
iucn_summary <- tar_read(iucn_summary, store = tars$iucn$store)

# targets -------

tar_plan(
  
  #### RegContSum ----
  
  ## RegCont bind to sdm_summary ----
  tar_target(
    regcont_summary,
    command = {
      
      epbc_levels <- c(CD = 1L, VU = 2L, EN = 3L, CR = 4L)
      
      regcontSA <- regcontSA |> ## State RegCont
        dplyr::rename_with(.fn = janitor::make_clean_names) |>
        dplyr::rename_with(.fn = \(x) paste0("sa_", x)) |> 
        dplyr::select("sa_taxa", "sa_common_name", "sa_kingdom",
                      contains("rating"),
                      contains("aoo"),
                      contains("eoo"),
        ) |> 
        dplyr::mutate(
          # if all of the EOO is in SA, the AOO must be too
          sa_aoo_region_contrib_percent = dplyr::if_else(
            sa_eoo_region_contrib_percent %in% 100, 100,
            sa_aoo_region_contrib_percent),
          epbc_score = dplyr::coalesce(unname(epbc_levels[sa_epbc_rating]), 0L),
          spatial_vacancy = sa_eoo_km_2/sa_aoo_km_2
        )
      
      # bind other regcont
    }
  ),
  
  tar_target(
    pressure,
    command = {
      # sibling subspecies can query the same binomial twice
      iucn_unique <- dplyr::distinct(iucn_summary)
      
      regcont_summary |>
        match_to_parent("sa_taxa", iucn_unique$search_term, prefix = "iucn") |>
        match_to_parent("sa_taxa", sdm_summary$search_term, prefix = "sdm") |>
        dplyr::left_join(
          iucn_unique,
          by = c("iucn_match_name" = "search_term"),
          relationship = "many-to-one",
          na_matches = "never"
        ) |>
        dplyr::left_join(
          sdm_summary,
          by = c("sdm_match_name" = "search_term"),
          relationship = "many-to-one",
          na_matches = "never"
        )
    }
  ),
  
  ## Status imputation ----
  
  status_cols = names(sdm_summary)[5:13],
  
  tar_target(
    pressure_imp_res,
    command = {
      # pivot_wider inside the imputation needs one row per species
      stopifnot("duplicate sa_taxa after joins" = !anyDuplicated(pressure$sa_taxa))
      
      pressure |>
        dplyr::mutate(
          uCode   = sa_taxa,                          # ID name the function expects
          grp_key = paste(sa_kingdom, epbc_score),    # kingdom x EPBC category
        ) |>
        impute_status_by_group(
          status_cols = status_cols,
          group_col   = "grp_key",
          min_group_n = 5
        )
    }
  ),
  
  tar_target(pressure_imp,     
             dplyr::select(pressure_imp_res$data, -uCode, -grp_key)),
  
  tar_target(pressure_imp_diag, 
             pressure_imp_res$diagnostics)
)
