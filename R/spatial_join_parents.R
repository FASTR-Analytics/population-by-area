# Build full admin parent chain for each polygon at a given level.
#
# geoBoundaries GeoJSONs don't ship parent admin names — each ADM(N) feature
# only knows its own shapeName/shapeID. To populate admin_area_1..N for the
# stacked output we have to spatial-join children to parents geometrically.
#
# Approach: for each ADM(N) polygon, take its centroid and check which
# ADM(N-1), ADM(N-2), ... ADM0 polygon it falls inside. Use centroid (not
# the full polygon) to keep the join cheap — child polygons should always
# be strictly inside one parent so the centroid-test is unambiguous in
# practice.
#
# Returns a data.frame keyed by admin_id (the ADM(N) polygon ID) with
# columns admin_area_1..admin_area_(N+1) populated.

#' Build the parent-chain table for a list of admin levels.
#'
#' @param iso3       country ISO3
#' @param levels_df  output of probe_geoboundaries_levels(), filtered to
#'                   available rows
#' @param cache_dir  directory for cached GeoJSONs
#' @return list of sf objects, one per available ADM level, with columns
#'         admin_id, admin_area_1..admin_area_(adm_level+1), and geometry.
build_admin_chain <- function(iso3, levels_df, cache_dir = "cache") {
  iso3 <- toupper(iso3)
  available <- levels_df[levels_df$available, , drop = FALSE]
  if (nrow(available) == 0) {
    stop(sprintf("No geoBoundaries levels available for %s", iso3))
  }

  # 1. Fetch every level's polygons
  polys <- list()
  for (i in seq_len(nrow(available))) {
    lvl <- available$adm_level[i]
    polys[[as.character(lvl)]] <- fetch_geoboundaries(iso3, lvl, cache_dir)
  }

  # 2. For each polygon at level L, find its containing parent polygons at
  #    levels L-1, L-2, ..., 0 via centroid-in-polygon spatial join.
  #
  # We compute centroids once per level (cheap), then for each level pair
  # do an sf::st_join with the parent layer.

  # Country name (for admin_area_1 if ADM0 absent)
  country_name <- countrycode::countrycode(iso3, "iso3c", "country.name")

  out <- list()
  for (i in seq_len(nrow(available))) {
    lvl <- available$adm_level[i]
    this <- polys[[as.character(lvl)]]
    # admin_area_(lvl+1) = this layer's name (lvl=0 -> admin_area_1, lvl=1 -> admin_area_2 ...)
    out_col <- sprintf("admin_area_%d", lvl + 1)
    this[[out_col]] <- this$admin_name

    # Walk upward through parent levels
    if (lvl > 0) {
      cents <- sf::st_centroid(sf::st_geometry(this))
      cent_sf <- sf::st_sf(admin_id = this$admin_id, geometry = cents,
                           crs = sf::st_crs(this))
      for (parent_lvl in (lvl - 1):0) {
        parent <- polys[[as.character(parent_lvl)]]
        if (is.null(parent)) next
        parent_col <- sprintf("admin_area_%d", parent_lvl + 1)

        # Rename parent's admin_name to avoid column collision with cent_sf
        parent_to_join <- parent
        parent_to_join$parent_name <- parent$admin_name
        parent_to_join <- parent_to_join[, "parent_name", drop = FALSE]

        cent_proj <- sf::st_transform(cent_sf, sf::st_crs(parent_to_join))
        joined <- sf::st_join(cent_proj, parent_to_join, join = sf::st_intersects)
        # joined now has cent_sf's admin_id (child) + parent_name
        # Take first match per child (st_intersects can return multiple)
        joined_df <- sf::st_drop_geometry(joined) |>
          dplyr::group_by(admin_id) |>
          dplyr::slice(1) |>
          dplyr::ungroup()
        parent_lookup <- setNames(joined_df$parent_name, joined_df$admin_id)
        this[[parent_col]] <- parent_lookup[this$admin_id]
      }
    }

    # Always populate admin_area_1 with country name if ADM0 wasn't fetched
    if (!"admin_area_1" %in% names(this)) {
      this$admin_area_1 <- country_name
    } else {
      # If ADM0 polygon's name is something weird (e.g. "Ethiopia"), keep it,
      # but fill NAs with countrycode-derived name
      na_mask <- is.na(this$admin_area_1) | this$admin_area_1 == ""
      this$admin_area_1[na_mask] <- country_name
    }

    out[[as.character(lvl)]] <- this
  }
  out
}
