# UN World Population Prospects (WPP) Data Portal API fetcher
# Source: https://population.un.org/dataportalapi/api/v1
# Auth:   Bearer token in WPP_API_TOKEN env var (set in .Renviron)
#
# WPP indicator IDs (from /api/v1/indicators):
#   49  Total population by sex             (sex: Male / Female / Both sexes)
#   47  Population by 1-year age group, sex (use for U5 / WRA via age sum)
#   55  Crude birth rate (per 1000 pop)
#   159 Live births by age of mother
#
# Output of fetch_wpp_population() is tidy: year, population_type, count
# Where population_type ∈ {total_population, u5, u1, wra, live_births, pregnant_women}
#
# These are the PIPELINE's own names. The FASTR platform's population store
# uses a different, fixed vocabulary (population_total, population_u5,
# population_u1, population_wra, population_births, population_pregnancies);
# R/write_platform_csv.R does that translation on export.

WPP_BASE   <- "https://population.un.org/dataportalapi/api/v1"
WB_BASE    <- "https://api.worldbank.org/v2"

# pop_type -> spec for how to compute it from WPP
WPP_POP_TYPES <- list(
  total_population = list(indicator = 49, sex = "Both sexes",
                          age_filter = function(r) r$ageLabel == "Total",
                          aggregator = sum),
  u5               = list(indicator = 47, sex = "Both sexes",
                          age_filter = function(r) r$ageStart >= 0 & r$ageStart <= 4,
                          aggregator = sum),
  # Under 1: same indicator and call as u5, age 0 only. Needed because the
  # platform's population vocabulary carries population_u1 (BCG, Penta-1 and
  # MCV-1 denominators) and the pipeline had no equivalent.
  u1               = list(indicator = 47, sex = "Both sexes",
                          age_filter = function(r) r$ageStart == 0,
                          aggregator = sum),
  wra              = list(indicator = 47, sex = "Female",
                          age_filter = function(r) r$ageStart >= 15 & r$ageStart <= 49,
                          aggregator = sum),
  # Pregnant women estimated from WRA × WPP-derived pregnancy rate.
  # Simpler proxy: live_births × 1.05 (1 birth ≈ 1 pregnancy after losses).
  # For v1, use CBR × total_population to approximate pregnancies/live births.
  live_births      = list(indicator = 55, sex = "Both sexes",  # CBR
                          age_filter = NULL,
                          aggregator = sum,
                          derived_from_cbr = TRUE),
  pregnant_women   = list(indicator = 55, sex = "Both sexes",
                          age_filter = NULL,
                          aggregator = sum,
                          derived_from_cbr = TRUE,
                          loss_factor_param = "pregnancy_multiplier")
  # WPP has no pregnancy indicator; pregnant_women = live_births x multiplier.
  # Default 1.05 = stillbirths + late spontaneous loss. WHO/UNICEF default
  # is 1.10. Override via PREGNANCY_MULTIPLIER param at the entry point.
)

.iso3_to_un_locid <- function(iso3) {
  as.integer(countrycode::countrycode(iso3, "iso3c", "un"))
}

#' Resolve the UN WPP Data Portal token.
#'
#' Two names are accepted: WPP_API_TOKEN and UNWPP_TOKEN (the name the
#' survey data fetcher uses). On a hosted app, set one of them as a secret.
#' Locally, a .Renviron in the app folder or the home folder is read.
#'
#' The stored value may already begin with "Bearer ", because the survey
#' fetcher passes it straight through as the whole Authorization header. This module
#' builds the header itself, so strip any prefix here and add it exactly
#' once at the call site. Without this the header reads
#' "Bearer Bearer eyJ..." and every request 401s.
.WPP_TOKEN_VARS <- c("WPP_API_TOKEN", "UNWPP_TOKEN")

.WPP_TOKEN_FALLBACK_ENVIRON <- c(
  ".Renviron",
  "~/.Renviron"
)

.wpp_get_token <- function() {
  read_any <- function() {
    for (v in .WPP_TOKEN_VARS) {
      tok <- Sys.getenv(v, unset = "")
      if (nchar(tok) > 0) return(tok)
    }
    ""
  }
  tok <- read_any()
  if (nchar(tok) == 0) {
    for (f in .WPP_TOKEN_FALLBACK_ENVIRON) {
      p <- path.expand(f)
      if (file.exists(p)) {
        readRenviron(p)
        tok <- read_any()
        if (nchar(tok) > 0) {
          message(sprintf("      [token] read from %s", f))
          break
        }
      }
    }
  }
  if (nchar(tok) == 0) {
    stop("No WPP token found. Set WPP_API_TOKEN or UNWPP_TOKEN, or put it in ",
         "one of: ", paste(.WPP_TOKEN_FALLBACK_ENVIRON, collapse = ", "), "\n",
         "Get a token at https://population.un.org/dataportal/about/dataapi")
  }
  # Normalise: the header is assembled once, at the request.
  sub("^[[:space:]]*[Bb]earer[[:space:]]+", "", trimws(tok))
}

#' Pull all pages of a WPP API endpoint
.wpp_paginate <- function(url, token) {
  all_data <- list()
  next_url <- url
  while (!is.null(next_url) && nchar(next_url) > 0) {
    resp <- httr::GET(
      next_url,
      httr::add_headers(Authorization = paste("Bearer", token)),
      httr::timeout(120)
    )
    if (httr::status_code(resp) != 200) {
      stop(sprintf("WPP API HTTP %d for %s", httr::status_code(resp), next_url))
    }
    parsed <- httr::content(resp, "parsed", simplifyVector = TRUE)
    if (is.data.frame(parsed$data)) {
      all_data[[length(all_data) + 1]] <- parsed$data
    }
    np <- parsed$nextPage
    next_url <- if (!is.null(np) && nchar(np) > 0) sub("^http://", "https://", np) else NULL
  }
  if (length(all_data) == 0) return(NULL)
  do.call(rbind, all_data)
}

#' Fetch a WPP indicator for a country and year range, with token auth.
.wpp_fetch_indicator <- function(loc_id, indicator_id, years, cache_file, token) {
  if (file.exists(cache_file)) {
    message(sprintf("      [cached] %s", basename(cache_file)))
    return(readRDS(cache_file))
  }
  url <- sprintf("%s/data/indicators/%d/locations/%d/start/%d/end/%d?pageSize=200",
                 WPP_BASE, indicator_id, loc_id, min(years), max(years))
  message(sprintf("      fetching WPP indicator %d for loc %d (%d-%d)...",
                  indicator_id, loc_id, min(years), max(years)))
  data <- .wpp_paginate(url, token)
  if (!is.null(data)) cache_save_rds(data, cache_file)
  data
}

#' Fetch national totals for the requested pop_types from WPP.
#'
#' @param pregnancy_multiplier numeric — applied to live_births to derive
#'   pregnant_women. Default 1.05 (stillbirths + late spontaneous loss).
#'   1.10 is the WHO/UNICEF guidance for HMIS denominators.
fetch_wpp_population <- function(iso3, years, pop_types,
                                 cache_dir = "cache",
                                 pregnancy_multiplier = 1.05) {
  token <- .wpp_get_token()
  loc_id <- .iso3_to_un_locid(iso3)
  if (is.na(loc_id)) stop("Cannot resolve UN location id for ISO3 ", iso3)

  # Group pop_types by indicator so we only fetch each indicator once
  needed_indicators <- unique(sapply(pop_types, function(pt) {
    spec <- WPP_POP_TYPES[[pt]]
    if (is.null(spec)) return(NA)
    spec$indicator
  }))
  needed_indicators <- needed_indicators[!is.na(needed_indicators)]

  raw_by_ind <- list()
  for (ind in needed_indicators) {
    cache_file <- file.path(cache_dir,
                            sprintf("wpp_%s_ind%d_%d-%d.rds",
                                    iso3, ind, min(years), max(years)))
    raw_by_ind[[as.character(ind)]] <- .wpp_fetch_indicator(loc_id, ind, years, cache_file, token)
  }

  # Need total population for derived pop_types (CBR-based). Always fetch ind 49.
  if (any(sapply(pop_types, function(pt) {
    spec <- WPP_POP_TYPES[[pt]]; !is.null(spec) && isTRUE(spec$derived_from_cbr)
  })) && is.null(raw_by_ind[["49"]])) {
    cache_file <- file.path(cache_dir,
                            sprintf("wpp_%s_ind49_%d-%d.rds",
                                    iso3, min(years), max(years)))
    raw_by_ind[["49"]] <- .wpp_fetch_indicator(loc_id, 49, years, cache_file, token)
  }

  out <- list()
  for (pt in pop_types) {
    spec <- WPP_POP_TYPES[[pt]]
    if (is.null(spec)) {
      warning(sprintf("Unknown pop_type '%s' — skipping", pt))
      next
    }
    raw <- raw_by_ind[[as.character(spec$indicator)]]
    if (is.null(raw) || nrow(raw) == 0) {
      warning(sprintf("No WPP data for %s/%s", iso3, pt))
      next
    }

    df <- raw |>
      dplyr::filter(variantLabel == "Median", sex == spec$sex)
    if (!is.null(spec$age_filter)) {
      keep <- spec$age_filter(df)
      df <- df[keep, ]
    }
    if (nrow(df) == 0) next

    yearly <- df |>
      dplyr::mutate(year = as.integer(timeLabel)) |>
      dplyr::group_by(year) |>
      dplyr::summarise(count = sum(value, na.rm = TRUE), .groups = "drop") |>
      dplyr::filter(year %in% years)

    # Apply CBR-derived calculation if needed
    if (isTRUE(spec$derived_from_cbr)) {
      pop49 <- raw_by_ind[["49"]] |>
        dplyr::filter(variantLabel == "Median", sex == "Both sexes",
                      ageLabel == "Total") |>
        dplyr::transmute(year = as.integer(timeLabel), pop = value)
      yearly <- dplyr::inner_join(yearly, pop49, by = "year") |>
        dplyr::mutate(count = (count / 1000) * pop) |>
        dplyr::select(year, count)
      if (!is.null(spec$loss_factor_param) &&
          spec$loss_factor_param == "pregnancy_multiplier") {
        yearly$count <- yearly$count * pregnancy_multiplier
      }
    }

    yearly$population_type <- pt
    out[[pt]] <- yearly[, c("year", "population_type", "count")]
  }

  result <- dplyr::bind_rows(out)
  if (nrow(result) == 0) stop("WPP fetch returned no rows for ", iso3)
  result$count <- as.numeric(result$count)
  result
}
