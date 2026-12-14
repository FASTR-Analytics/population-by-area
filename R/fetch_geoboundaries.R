# geoBoundaries.org GeoJSON fetcher
#
# API: https://www.geoboundaries.org/api/current/gbOpen/{ISO3}/ADM{N}/
#   -> JSON with metadata + gjDownloadURL pointing to the GeoJSON
#
# admUnitCount in the metadata tells you how many polygons are in the file.
# Some countries have stale boundaries (Ethiopia for example) — check this
# field before relying on the data.
#
# Output: sf object with columns
#   admin_id    (geoBoundaries shapeID — stable across releases)
#   admin_name  (shapeName)
#   admin_area_1..{level}  (where level = adm_level + 1, country at level 1)

GEOBOUND_API <- "https://www.geoboundaries.org/api/current/gbOpen"

#' Fetch a country's admin boundaries from geoBoundaries.
#'
#' @param iso3      ISO3 country code
#' @param adm_level Integer (0 = country, 1 = first subdivision, 2, 3, ...)
#' @param cache_dir Directory for cached GeoJSON files
#' @return sf object
fetch_geoboundaries <- function(iso3, adm_level, cache_dir = "cache") {
  iso3 <- toupper(iso3)
  cache_geojson <- file.path(cache_dir,
                             sprintf("geoboundaries_%s_ADM%d.geojson",
                                     iso3, adm_level))
  meta_file <- file.path(cache_dir,
                         sprintf("geoboundaries_%s_ADM%d_meta.json",
                                 iso3, adm_level))

  if (!file.exists(cache_geojson)) {
    api_url <- sprintf("%s/%s/ADM%d/", GEOBOUND_API, iso3, adm_level)
    message(sprintf("      hitting geoBoundaries metadata: %s", api_url))
    resp <- httr::GET(api_url, httr::timeout(60))
    if (httr::status_code(resp) != 200) {
      stop(sprintf("geoBoundaries API HTTP %d for %s/ADM%d",
                   httr::status_code(resp), iso3, adm_level))
    }
    meta <- httr::content(resp, "parsed", simplifyVector = TRUE)
    if (is.null(meta$gjDownloadURL)) {
      stop(sprintf("No gjDownloadURL in geoBoundaries metadata for %s/ADM%d",
                   iso3, adm_level))
    }
    cache_write_lines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE), meta_file)
    message(sprintf("      year=%s  source_updated=%s  admUnitCount=%s",
                    meta$boundaryYearRepresented %||% "?",
                    meta$sourceDataUpdateDate %||% "?",
                    meta$admUnitCount %||% "?"))
    message(sprintf("      downloading %s", basename(meta$gjDownloadURL)))
    tmp <- cache_tmp_path(cache_geojson)
    on.exit(if (file.exists(tmp)) file.remove(tmp), add = TRUE)
    dl <- httr::GET(meta$gjDownloadURL,
                    httr::write_disk(tmp, overwrite = TRUE),
                    httr::timeout(600))
    if (httr::status_code(dl) != 200) {
      stop(sprintf("geoBoundaries GeoJSON download failed: HTTP %d",
                   httr::status_code(dl)))
    }
    expected <- suppressWarnings(as.numeric(httr::headers(dl)[["content-length"]]))
    if (length(expected) == 1 && !is.na(expected) && file.size(tmp) != expected) {
      stop(sprintf("geoBoundaries download incomplete (%.0f of %.0f bytes)",
                   file.size(tmp), expected))
    }
    cache_commit(tmp, cache_geojson)
  } else {
    message(sprintf("      [cached] %s", basename(cache_geojson)))
  }

  gj <- sf::st_read(cache_geojson, quiet = TRUE)

  # geoBoundaries column conventions: shapeID, shapeName, shapeType
  if (!"shapeName" %in% names(gj)) {
    stop("Unexpected geoBoundaries schema — missing 'shapeName' column")
  }

  gj$admin_id     <- gj$shapeID
  gj$admin_name   <- trimws(gj$shapeName)

  # Build admin_area_1..N — country at L1, ADM1 at L2, etc.
  output_level <- adm_level + 1
  if (adm_level == 0) {
    gj$admin_area_1 <- gj$admin_name
  } else {
    # Country name from countrycode
    country_name <- countrycode::countrycode(iso3, "iso3c", "country.name")
    gj$admin_area_1 <- country_name
    gj[[sprintf("admin_area_%d", output_level)]] <- gj$admin_name
    # Note: geoBoundaries doesn't always store parent admin names in the
    # GeoJSON, so admin_area_2..(N-1) intermediates are left NA. To populate
    # them, fetch ADM(level-1) too and spatial-join.
  }

  gj <- sf::st_make_valid(gj)
  keep_cols <- c("admin_id", "admin_name",
                 sprintf("admin_area_%d", seq_len(output_level)))
  keep_cols <- intersect(keep_cols, names(gj))
  gj[, c(keep_cols, attr(gj, "sf_column"))]
}

`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

#' Probe geoBoundaries to find which ADM levels exist for a country.
#'
#' Hits /api/.../{ISO3}/ADM0/ through /ADM4/. Returns a data.frame with
#' adm_level, available (TRUE/FALSE), admUnitCount, year, source_updated.
#'
#' Cached in JSON form so subsequent runs are free.
probe_geoboundaries_levels <- function(iso3, max_level = 4, cache_dir = "cache") {
  iso3 <- toupper(iso3)
  out <- list()
  for (lvl in 0:max_level) {
    cache_meta <- file.path(cache_dir,
                            sprintf("geoboundaries_%s_ADM%d_meta.json", iso3, lvl))
    meta <- NULL
    if (file.exists(cache_meta)) {
      meta <- tryCatch(jsonlite::fromJSON(cache_meta), error = function(e) NULL)
    }
    if (is.null(meta)) {
      api_url <- sprintf("%s/%s/ADM%d/", GEOBOUND_API, iso3, lvl)
      resp <- tryCatch(httr::GET(api_url, httr::timeout(60)),
                       error = function(e) NULL)
      if (is.null(resp) || httr::status_code(resp) != 200) {
        out[[length(out) + 1]] <- data.frame(
          iso3 = iso3, adm_level = lvl, available = FALSE,
          adm_unit_count = NA_integer_, year = NA_character_,
          source_updated = NA_character_, gj_url = NA_character_,
          unit_name = NA_character_
        )
        next
      }
      meta <- httr::content(resp, "parsed", simplifyVector = TRUE)
      cache_write_lines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE), cache_meta)
    }
    out[[length(out) + 1]] <- data.frame(
      iso3 = iso3, adm_level = lvl, available = TRUE,
      adm_unit_count = suppressWarnings(as.integer(meta$admUnitCount %||% NA)),
      year = meta$boundaryYearRepresented %||% NA_character_,
      source_updated = meta$sourceDataUpdateDate %||% NA_character_,
      gj_url = meta$gjDownloadURL %||% NA_character_,
      unit_name = meta$boundaryCanonical %||% NA_character_
    )
  }
  do.call(rbind, out)
}
