# WorldPop raster fetcher
# Source: https://www.worldpop.org/datacatalog/
#
# Approach: ALL pop_types use WorldPop 2020 rasters as spatial weights
# (frozen at 2020). National totals come from WPP at year y. This is the
# standard methodology used by IHME, GBD, and most academic sub-national
# population work.
#
# Tradeoff: post-2020 spatial shifts (urbanization) are not captured. The
# accepted error for FASTR-scale use is small enough not to matter for
# scorecard denominators.
#
# Two collections used:
#   - Global Project Population 2000-2020 (1km): for total_population and
#     CBR-derived pop_types (live_births, pregnant_women).
#       https://data.worldpop.org/GIS/Population/Global_2000_2020/
#         {year}/{ISO}/{iso}_ppp_{year}.tif
#
#   - AgeSex structures 2000-2020 (1km): for u5 / wra spatial weights.
#       https://data.worldpop.org/GIS/AgeSex_structures/Global_2000_2020/
#         {year}/{ISO}/{iso}_{sex}_{age}_{year}.tif
#
# Year always clamped to 2020 — even when called with year=2026, we pull
# the 2020 raster. Spatial pattern frozen, scale comes from WPP.

WORLDPOP_GLOBAL_BASE <- "https://data.worldpop.org/GIS/Population/Global_2000_2020"
WORLDPOP_AGESEX_BASE <- "https://data.worldpop.org/GIS/AgeSex_structures/Global_2000_2020"

# R2024B 1 km release. Same quantity, aggregated to 1 km instead of 100 m, and
# about 85x smaller: Chad is 6.6 MB against 561 MB, and one age-sex band is
# 6.3 MB against roughly 500 MB. A full six-type country run at 100 m is
# several GB and takes many hours; at 1 km it is about 90 MB and a couple of
# minutes.
#
# Why this is acceptable here: the rasters are used ONLY to compute each
# polygon's share of the national pixel sum. At ADM1, polygons are thousands
# of square km, so 1 km cells versus 100 m cells changes a province's share
# only through edge effects. The 100 m detail buys nothing that survives the
# aggregation. It WOULD matter if weights were ever computed for very small
# areas, so if you move to ADM3/ADM4 weighting, revisit this.
WORLDPOP_R2024B_POP_BASE <-
  "https://data.worldpop.org/GIS/Population/Global_2015_2030/R2024B"
WORLDPOP_R2024B_AGESEX_BASE <-
  "https://data.worldpop.org/GIS/AgeSex_structures/Global_2015_2030/R2024B"

# "1km" = R2024B (default, feasible). "100m" = the legacy Global_2000_2020
# collection the ETH/NGA/UGA/ZMB outputs in output/ were built from. Set
# WORLDPOP_RESOLUTION <- "100m" before sourcing to reproduce those exactly.
if (!exists("WORLDPOP_RESOLUTION")) WORLDPOP_RESOLUTION <- "1km"

# Reference year for spatial weights — frozen at 2020 across all pop_types
WORLDPOP_REFERENCE_YEAR <- 2020

# WorldPop age-sex bands we care about for our pop_types.
# Bands are lower bounds: 0 = age 0, 1 = ages 1-4, 5 = 5-9, and so on.
.wp_age_bands_for <- function(pop_type) {
  switch(pop_type,
    total_population = NULL,                                      # use total raster
    u5               = list(sex = c("m","f"), age = c(0, 1)),     # 0-1, 1-5
    # Under 1 is band 0 only. Without this entry u1 fell through to NULL and
    # silently took the TOTAL population raster as its spatial weight, which
    # distributes infants by where people live rather than where infants are.
    u1               = list(sex = c("m","f"), age = c(0)),
    wra              = list(sex = "f",       age = c(15, 20, 25, 30, 35, 40, 45)),
    pregnant_women   = NULL,
    live_births      = NULL,
    NULL
  )
}

# R2024B pads the age band to two digits (tcd_f_00, tcd_f_01, tcd_f_15);
# the legacy collection does not (eth_f_0, eth_f_15).
.wp_urls <- function(iso3, pop_type, sex = NULL, age = NULL) {
  iso_low <- tolower(iso3); iso_up <- toupper(iso3)
  yr <- WORLDPOP_REFERENCE_YEAR
  if (identical(WORLDPOP_RESOLUTION, "1km")) {
    tail <- sprintf("%d/%s/v1/1km_ua/unconstrained", yr, iso_up)
    if (is.null(sex)) {
      fname <- sprintf("%s_pop_%d_UC_1km_R2024B_UA_v1.tif", iso_low, yr)
      list(url = sprintf("%s/%s/%s", WORLDPOP_R2024B_POP_BASE, tail, fname),
           dest = fname)
    } else {
      fname <- sprintf("%s_%s_%02d_%d_UC_1km_R2024B_UA_v1.tif", iso_low, sex, age, yr)
      list(url = sprintf("%s/%s/%s", WORLDPOP_R2024B_AGESEX_BASE, tail, fname),
           dest = fname)
    }
  } else {
    if (is.null(sex)) {
      fname <- sprintf("%s_ppp_%d.tif", iso_low, yr)
      list(url = sprintf("%s/%d/%s/%s", WORLDPOP_GLOBAL_BASE, yr, iso_up, fname),
           dest = fname)
    } else {
      fname <- sprintf("%s_%s_%d_%d.tif", iso_low, sex, age, yr)
      list(url = sprintf("%s/%d/%s/%s", WORLDPOP_AGESEX_BASE, yr, iso_up, fname),
           dest = fname)
    }
  }
}

# TRUE if the raster's last rows can be read. A cut-off download still opens
# normally and only fails when the missing part is read.
.raster_is_complete <- function(path) {
  tryCatch({
    r <- terra::rast(path)
    n <- min(5, terra::nrow(r))
    withCallingHandlers({
      terra::readStart(r)
      on.exit(terra::readStop(r), add = TRUE)
      v <- terra::readValues(r, row = terra::nrow(r) - n + 1, nrows = n)
      length(v) == n * terra::ncol(r)
    }, warning = function(w) stop(conditionMessage(w)))
  }, error = function(e) FALSE)
}

# Download to a .part file, check it, then move it into place, so a broken
# download can never be taken for a finished one. A cached file that fails the
# check is downloaded again (found 2026-12-12: eth_f_20_2020.tif was cut off at
# 73% and gave wrong wra figures for southern Ethiopia).
.download_if_missing <- function(url, dest) {
  if (file.exists(dest) && file.size(dest) > 0) {
    if (.raster_is_complete(dest)) return(invisible(dest))
    message(sprintf("      %s is incomplete, downloading again", basename(dest)))
  }
  message(sprintf("      downloading %s", basename(url)))
  part <- cache_tmp_path(dest)
  on.exit(if (file.exists(part)) file.remove(part), add = TRUE)
  resp <- httr::GET(url, httr::write_disk(part, overwrite = TRUE),
                    httr::timeout(3600))
  if (httr::status_code(resp) != 200) {
    stop(sprintf("WorldPop download failed (HTTP %d): %s",
                 httr::status_code(resp), url))
  }
  expected <- suppressWarnings(as.numeric(httr::headers(resp)[["content-length"]]))
  if (length(expected) == 1 && !is.na(expected) && file.size(part) != expected) {
    stop(sprintf("WorldPop download incomplete (%.0f of %.0f bytes): %s",
                 file.size(part), expected, url))
  }
  if (!.raster_is_complete(part)) {
    stop(sprintf("WorldPop download cannot be read to the end: %s", url))
  }
  if (!file.rename(part, dest)) stop("Could not save ", dest)
  invisible(dest)
}

#' Get path to a WorldPop raster for a country/year/pop_type.
#'
#' Spatial pattern is frozen at WORLDPOP_REFERENCE_YEAR (2020). The `year`
#' argument is accepted but ignored — kept for API compatibility.
get_worldpop_raster_paths <- function(iso3, year, pop_type, cache_dir = "cache") {
  iso_low <- tolower(iso3); iso_up <- toupper(iso3)
  yr <- WORLDPOP_REFERENCE_YEAR

  if (pop_type == "total_population" || is.null(.wp_age_bands_for(pop_type))) {
    u <- .wp_urls(iso3, pop_type)
    dest <- file.path(cache_dir, u$dest)
    .download_if_missing(u$url, dest)
    return(list(dest))
  }

  bands <- .wp_age_bands_for(pop_type)
  paths <- list()
  for (sex in bands$sex) {
    for (age in bands$age) {
      u <- .wp_urls(iso3, pop_type, sex = sex, age = age)
      dest <- file.path(cache_dir, u$dest)
      # Stop if one age band is missing: leaving it out would give wrong
      # weights without any visible error.
      .download_if_missing(u$url, dest)
      paths <- c(paths, dest)
    }
  }
  paths
}

#' Compute spatial weights per admin polygon for each year+pop_type
#'
#' Returns a tidy data.frame: admin_id, year, population_type, weight.
#' Weights sum to 1 within (year, population_type) per admin level.
#'
#' Note: although `years` is passed in as a vector, the spatial pattern is
#' the same for all years (frozen at 2020). We compute the weights once and
#' replicate per year so the downstream join with WPP's per-year national
#' totals still works without special-casing.
compute_worldpop_weights <- function(iso3, admin_sf, years, pop_types,
                                     cache_dir = "cache") {
  out <- list()
  # Compute weights once per pop_type (since spatial is frozen)
  per_pop_weights <- list()
  for (pt in pop_types) {
    paths <- get_worldpop_raster_paths(iso3, WORLDPOP_REFERENCE_YEAR, pt,
                                       cache_dir = cache_dir)
    if (length(paths) == 0) {
      warning(sprintf("No raster available for %s/%s — skipping",
                      iso3, pt))
      next
    }
    r <- terra::rast(unlist(paths))
    if (terra::nlyr(r) > 1) r <- sum(r, na.rm = TRUE)

    poly <- terra::vect(sf::st_transform(admin_sf, terra::crs(r)))
    sums <- terra::extract(r, poly, fun = sum, na.rm = TRUE, ID = FALSE)
    vals <- sums[[1]]; vals[is.na(vals)] <- 0
    total <- sum(vals)
    if (total <= 0) {
      warning(sprintf("WorldPop sum is 0 for %s/%s — weights skipped",
                      iso3, pt))
      next
    }
    per_pop_weights[[pt]] <- data.frame(
      admin_id = admin_sf$admin_id,
      weight   = vals / total,
      stringsAsFactors = FALSE
    )
  }

  # Replicate per year (same weight, repeated)
  for (yr in years) {
    for (pt in names(per_pop_weights)) {
      w <- per_pop_weights[[pt]]
      out[[length(out) + 1]] <- data.frame(
        admin_id        = w$admin_id,
        year            = yr,
        population_type = pt,
        weight          = w$weight,
        stringsAsFactors = FALSE
      )
    }
  }
  dplyr::bind_rows(out)
}
