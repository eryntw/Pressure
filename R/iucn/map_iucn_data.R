#' Retrieve IUCN Red List data with synonym retry
#'
#' Queries the IUCN API for a list of species and returns the cleaned main
#' records. Species that are not found are automatically re-queried using a
#' synonym lookup table. Every returned record keeps the name it was originally
#' requested under (`search_term`), including records found via a synonym.
#'
#' @param splist A data frame containing species names. Must include columns
#'   `Genus` and `Species`. `search_term` ("Genus species") is built from them.
#' @param synonym_path File path to a CSV containing synonym mappings.
#'   The CSV must include columns `id` (original name) and `name_bi`
#'   (accepted binomial name).
#' @param query_fn A function used to query the IUCN API. Must accept
#'   `(api, genus, species)` as arguments and return a list with elements
#'   `main` and `syms`. Defaults to `get_iucn_threat`. Can be swapped
#'   for `get_iucn_habitat` or any compatible function.
#' @param sci_name_col Character, name of the column in `query_fn`'s `main`
#'   output that holds the scientific name IUCN uses. Checked for existence
#'   only; joins use `search_term`. Defaults to `"scientific_name"`.
#' @param pause Numeric, seconds to wait before each API call, to respect
#'   IUCN's rate limit. Default 1.
#' @param max_retries Integer, attempts per species when rate-limited (429).
#'
#' @return A list with two elements:
#' \describe{
#'   \item{iucn_data}{All retrieved IUCN records, plus `search_term` (the
#'     original name) and `iucn_name_source` ("direct" or "synonym")}
#'   \item{splist_iucn}{Original species list joined with `iucn_data`}
#' }
#'
#' @examples
#' \dontrun{
#' output <- map_iucn_data(
#'   splist       = species_list,
#'   synonym_path = "data/synonyms.csv"
#' )
#'
#' iucn_data   <- output$iucn_data
#' splist_iucn <- output$splist_iucn
#' }
#'
#' @export
map_iucn_data <- function(splist,
                          synonym_path = "data/synonyms.csv",
                          query_fn     = get_iucn_threat,
                          sci_name_col = "scientific_name",
                          pause        = 1,
                          max_retries  = 5) {
  
  splist <- splist |>
    dplyr::mutate(search_term = paste(Genus, Species))
  
  query_iucn_safely <- function(api, g, s) {
    attempt <- 1
    repeat {
      Sys.sleep(pause)
      result <- tryCatch(query_fn(api, g, s), error = function(e) e)
      
      is_429 <- inherits(result, "error") && grepl("429", conditionMessage(result))
      
      # Any other error: record a warning, so a failed query is not mistaken
      # for a species that has no assessment
      if (inherits(result, "error") && !is_429) {
        warning(sprintf("Query failed for %s %s: %s", g, s, conditionMessage(result)))
        return(list(main = NULL, syms = NULL))
      }
      if (!is_429) return(result)
      
      if (attempt >= max_retries) {
        warning(sprintf("Giving up on %s %s after %d retries (429)", g, s, attempt))
        return(list(main = NULL, syms = NULL))
      }
      
      backoff <- pause * (2 ^ attempt)
      message(sprintf("429 for %s %s — backing off %.1fs (attempt %d)", g, s, backoff, attempt))
      Sys.sleep(backoff)
      attempt <- attempt + 1
    }
  }
  
  run_query <- function(df) {
    api <- iucnredlist::init_api(Sys.getenv("IUCN_REDLIST_KEY"))
    
    df |>
      dplyr::mutate(
        result = purrr::map2(
          Genus, Species,
          \(g, s) query_iucn_safely(api, g, s),
          .progress = TRUE
        )
      )
  }
  
  # Stamp each record with the name it was requested under, so records found
  # via a synonym can still be joined back to the original species list
  extract_mains <- function(results, source) {
    mains <- purrr::map2(
      results$result, results$search_term,
      \(res, term) {
        main <- res$main
        if (is.null(main) || nrow(main) == 0) return(NULL)
        dplyr::mutate(main, search_term = term, iucn_name_source = source)
      }
    ) |>
      dplyr::bind_rows()
    
    # Keep the join column even when nothing was found
    if (ncol(mains) == 0) {
      mains <- dplyr::tibble(search_term = character(), iucn_name_source = character())
    }
    mains
  }
  
  # Fail early with a clear message if query_fn's output is not as expected
  check_sci_name_col <- function(mains_df) {
    if (nrow(mains_df) > 0 && !sci_name_col %in% names(mains_df)) {
      stop(
        sprintf(
          "sci_name_col '%s' not found in query_fn's main output. Available columns: %s",
          sci_name_col, paste(names(mains_df), collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }
  
  # Step 1: Query each binomial once (sibling subspecies share a binomial)
  results <- splist |>
    dplyr::distinct(search_term, Genus, Species) |>
    run_query()
  mains_df <- extract_mains(results, source = "direct")
  check_sci_name_col(mains_df)
  
  # Step 2: Find species with no result
  not_found <- results |>
    dplyr::filter(
      purrr::map_lgl(result, \(x) is.null(x$main) && is.null(x$syms))
    ) |>
    dplyr::select(search_term)
  
  # Step 3: Look up accepted names. Genus/Species become the accepted name to
  # query, while search_term stays as the original name
  synonyms <- readr::read_csv(synonym_path, col_types = readr::cols()) |>
    dplyr::distinct(id, name_bi)
  
  synmatch <- not_found |>
    dplyr::inner_join(
      synonyms,
      by = c("search_term" = "id"),
      relationship = "many-to-many"
    ) |>
    tidyr::separate(
      name_bi, into = c("Genus", "Species"),
      sep = " ", extra = "drop", fill = "right"
    ) |>
    dplyr::filter(!is.na(Genus), !is.na(Species))
  
  # Step 4: Re-query with accepted names. If a name has several accepted names,
  # keep the first one that IUCN recognises
  results2 <- run_query(synmatch) |>
    dplyr::filter(purrr::map_lgl(result, \(x) !is.null(x$main) && nrow(x$main) > 0)) |>
    dplyr::distinct(search_term, .keep_all = TRUE)
  mains_df2 <- extract_mains(results2, source = "synonym")
  check_sci_name_col(mains_df2)
  
  # Step 5: Combine both passes, then join to the species list by original name
  iucn_data <- dplyr::bind_rows(mains_df, mains_df2) |>
    dplyr::relocate(search_term, iucn_name_source)
  
  splist_iucn <- splist |>
    dplyr::left_join(
      iucn_data,
      by = "search_term",
      relationship = "many-to-many"
    )
  
  list(
    iucn_data   = iucn_data,
    splist_iucn = splist_iucn
  )
}