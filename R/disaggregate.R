# Apply WorldPop spatial weights to WPP national totals -> stacked admin output

#' Disaggregate WPP national totals to admin areas at multiple levels.
#'
#' @param wpp_df       year, population_type, count (national)
#' @param weights_list named list keyed by adm_level (character) with each
#'                    element a data.frame of admin_id, year, population_type,
#'                    weight (sums to 1 within year x pop_type x level).
#' @param admin_chain  named list of sf objects per level, output of
#'                    build_admin_chain(). Provides admin_area_1..N parent
#'                    chain per polygon.
#' @param max_level    integer, max admin level present (drives column count).
#'
#' @return data.frame with columns:
#'   admin_level, admin_area_1..admin_area_{max_level+1},
#'   period_id, population_type, count
#'
#'   Rows at adm_level=L populate admin_area_1..admin_area_(L+1) and leave
#'   admin_area_(L+2)..admin_area_(max_level+1) NA.
disaggregate_population <- function(wpp_df, weights_list, admin_chain, max_level) {
  total_cols <- sprintf("admin_area_%d", seq_len(max_level + 1))

  rows <- list()
  for (lvl_str in names(weights_list)) {
    lvl  <- as.integer(lvl_str)
    weights_df <- weights_list[[lvl_str]]
    chain      <- sf::st_drop_geometry(admin_chain[[lvl_str]])
    if (nrow(weights_df) == 0) next

    # Multiply weights x national totals
    j <- dplyr::inner_join(weights_df, wpp_df, by = c("year", "population_type")) |>
      dplyr::mutate(count = round(weight * count)) |>
      dplyr::select(admin_id, year, population_type, count)

    # Attach admin_area_1..(lvl+1) from chain
    chain_cols <- intersect(c("admin_id", sprintf("admin_area_%d", seq_len(lvl + 1))),
                            names(chain))
    j <- dplyr::left_join(j, chain[, chain_cols, drop = FALSE], by = "admin_id")
    # admin_level numbers our admin_area_N convention: 1=country, 2=ADM1...
    # so geoBoundaries ADM(N) -> admin_level (N+1).
    j$admin_level <- lvl + 1L

    # Pad missing deeper admin_area_N columns with NA so the row layout
    # matches the global schema
    for (col in total_cols) {
      if (!col %in% names(j)) j[[col]] <- NA_character_
    }

    rows[[lvl_str]] <- j
  }
  combined <- dplyr::bind_rows(rows)
  if (nrow(combined) == 0) return(combined)

  # Expand annual counts to 12 monthly period_ids
  monthly <- do.call(rbind, lapply(1:12, function(m) {
    out <- combined
    out$period_id <- sprintf("%d%02d", out$year, m)
    out
  }))

  # Order columns
  cols <- c("admin_level", total_cols, "period_id", "population_type", "count")
  monthly[, cols]
}
