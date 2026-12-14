# Exporter: pipeline output -> FASTR platform population-store CSV
#
# The platform's contract (verified against FASTR-Analytics/platform,
# branch version2: lib/types/population.ts and
# server/db/instance/population.ts parsePopulationCsv):
#
#   Required headers: admin_area_2, year, population_type, count
#   Optional:         admin_area_1, admin_area_3, admin_area_4
#
#   - The LEVEL IS INFERRED FROM WHICH COLUMNS EXIST, not from their values:
#       has(admin_area_4) ? 4 : has(admin_area_3) ? 3 : 2
#     So a file carrying all four admin columns with blanks in the unused
#     ones is read as level 4 and rejected. One level per file, and only the
#     columns for that level. This is why we do not simply rename the
#     pipeline's stacked output.
#   - Level 4 requires admin_area_3 to be present too.
#   - The level must equal the instance's stored population_level setting,
#     which CANNOT be changed once any row exists (delete all population
#     data first). Decide the level before the first import.
#   - Every area path must already exist in the instance's HMIS structure at
#     that level. admin_area_1, if present and non-empty, must match the
#     structure's level-1 name exactly, so we OMIT it by default rather than
#     risk failing the whole file on one name.
#   - population_type must be one of the six ids below; year is a 4-digit
#     year; count is a non-negative number; no repeated keys.
#
#   ANNUAL counts, not monthly. The app anchors each year at 1 July,
#   interpolates between anchors, extrapolates geometrically at most
#   +/-1 calendar year beyond the range, and divides by 12 to get monthly
#   person-years itself. Do NOT pre-divide.

# Pipeline name -> platform population-store id.
PLATFORM_TYPE_MAP <- c(
  total_population = "population_total",
  u5               = "population_u5",
  u1               = "population_u1",
  wra              = "population_wra",
  live_births      = "population_births",
  pregnant_women   = "population_pregnancies"
)

#' Collapse the pipeline's 12-month-per-year rows back to one row per year.
#'
#' disaggregate.R REPEATS each annual count across 12 period_ids rather than
#' dividing it, so this must take one value per year, never a sum. Disagreeing
#' months would mean that assumption has changed, so we stop rather than guess.
.collapse_to_year <- function(df, key_cols) {
  df$year <- as.integer(substr(as.character(df$period_id), 1, 4))
  chk <- dplyr::summarise(
    dplyr::group_by(df, dplyr::across(dplyr::all_of(c(key_cols, "year", "population_type")))),
    n_distinct = dplyr::n_distinct(round(count, 6)),
    count = dplyr::first(count),
    .groups = "drop"
  )
  bad <- chk[chk$n_distinct > 1, ]
  if (nrow(bad) > 0) {
    stop(sprintf(
      paste0("%d (area, year, type) group(s) have differing counts across months, ",
             "so the annual figure is ambiguous. disaggregate.R used to repeat the ",
             "annual count across 12 months; if that changed, this exporter needs ",
             "updating. First: %s %s %s"),
      nrow(bad), bad$year[1], bad$population_type[1],
      paste(unlist(bad[1, key_cols]), collapse = " / ")
    ))
  }
  chk$n_distinct <- NULL
  chk
}

#' Build a crosswalk template from the names actually present, for review.
#'
#' Deliberately does NOT guess. Fuzzy-matching admin names across sources
#' silently corrupts denominators: different vintages, different sampling
#' frames and genuine boundary changes all look like spelling differences.
#' Fill hmis_name by eye against the instance's real structure names.
write_crosswalk_template <- function(df, iso3, level, output_dir = "output") {
  col <- paste0("admin_area_", level)
  if (!col %in% names(df)) stop("No ", col, " in the pipeline output")
  src <- sort(unique(df[[col]][!is.na(df[[col]]) & df[[col]] != ""]))
  tmpl <- data.frame(
    level       = level,
    source_name = src,
    hmis_name   = "",
    stringsAsFactors = FALSE
  )
  path <- file.path(output_dir,
                    sprintf("crosswalk_%s_adm%d_TEMPLATE.csv", toupper(iso3), level))
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  write.csv(tmpl, path, row.names = FALSE, na = "")
  message(sprintf("Crosswalk template written (%d names to map): %s", nrow(tmpl), path))
  path
}

#' Compare the export's own sum against the pipeline's WPP national rows.
#'
#' Reports the worst gap per type rather than stopping: a small shortfall is
#' rounding, a large one means areas are missing from the export and every
#' national and Province figure built from it will be too low.
.reconcile_against_national <- function(df_all, exported, level, warn_pct = 0.5) {
  nat <- df_all[df_all$admin_level == 1, , drop = FALSE]
  if (nrow(nat) == 0) {
    message("No admin_level == 1 rows to reconcile against — skipping the WPP check")
    return(invisible(NULL))
  }
  nat <- .collapse_to_year(nat, character(0))
  nat$population_type <- unname(PLATFORM_TYPE_MAP[nat$population_type])
  nat <- nat[!is.na(nat$population_type), c("year", "population_type", "count")]
  names(nat)[names(nat) == "count"] <- "wpp_national"

  got <- dplyr::summarise(
    dplyr::group_by(exported, year, population_type),
    exported_sum = sum(count, na.rm = TRUE), .groups = "drop"
  )
  cmp <- dplyr::inner_join(got, nat, by = c("year", "population_type"))
  if (nrow(cmp) == 0) {
    message("Nothing comparable against the national rows — skipping the WPP check")
    return(invisible(NULL))
  }
  cmp$diff_pct <- 100 * (cmp$exported_sum - cmp$wpp_national) / cmp$wpp_national

  worst <- dplyr::slice_max(
    dplyr::group_by(cmp, population_type),
    abs(diff_pct), n = 1, with_ties = FALSE
  )
  message(sprintf("Reconciliation against WPP national (worst year per type, level %d):", level))
  for (i in seq_len(nrow(worst))) {
    w <- worst[i, ]
    flag <- if (abs(w$diff_pct) > warn_pct) "  <-- CHECK" else ""
    message(sprintf("  %-24s %d  export %-14s vs WPP %-14s  %+.2f%%%s",
                    w$population_type, w$year,
                    format(round(w$exported_sum), big.mark = ","),
                    format(round(w$wpp_national), big.mark = ","),
                    w$diff_pct, flag))
  }
  if (any(abs(cmp$diff_pct) > warn_pct)) {
    message(sprintf(
      paste0("  A gap above %.1f%% usually means areas are missing from the export. ",
             "National and Province figures are SUMS of this file, so they inherit it."),
      warn_pct))
  }
  invisible(cmp)
}

#' Export one admin level as a platform population-store CSV.
#'
#' @param df           stacked pipeline output (admin_level, admin_area_*,
#'                     period_id, population_type, count)
#' @param iso3         country code, for the filename
#' @param level        2, 3 or 4 — must match the instance's population level
#' @param crosswalk    path to a CSV with columns level, source_name, hmis_name;
#'                     NULL exports the pipeline's own names unchanged
#' @param include_admin_area_1  FALSE by default: see the header note
#' @param strict       TRUE (default) stops when a crosswalk is given and any
#'                     name is unmapped, rather than shipping a file the
#'                     importer will reject line by line
write_platform_population_csv <- function(df, iso3, level,
                                          crosswalk = NULL,
                                          output_dir = "output",
                                          include_admin_area_1 = FALSE,
                                          strict = TRUE) {
  if (!level %in% 2:4) stop("level must be 2, 3 or 4 (the platform's population levels)")

  area_cols <- paste0("admin_area_", 2:level)
  missing_cols <- setdiff(area_cols, names(df))
  if (length(missing_cols) > 0) {
    stop("The pipeline output has no ", paste(missing_cols, collapse = ", "),
         " — did this country reach admin level ", level, "?")
  }

  # One level only. The stacked output carries every level; level N rows are
  # the ones whose admin_level says so.
  if (!"admin_level" %in% names(df)) stop("No admin_level column in the pipeline output")
  d <- df[df$admin_level == level, , drop = FALSE]
  if (nrow(d) == 0) stop("No rows at admin_level ", level)

  # Types the platform knows about; anything else is dropped loudly.
  unknown <- setdiff(unique(d$population_type), names(PLATFORM_TYPE_MAP))
  if (length(unknown) > 0) {
    message("Dropping population type(s) the platform has no id for: ",
            paste(unknown, collapse = ", "))
    d <- d[d$population_type %in% names(PLATFORM_TYPE_MAP), , drop = FALSE]
  }

  d <- .collapse_to_year(d, area_cols)
  d$population_type <- unname(PLATFORM_TYPE_MAP[d$population_type])

  # Area names -> the instance's HMIS structure names.
  if (!is.null(crosswalk)) {
    cw <- utils::read.csv(crosswalk, stringsAsFactors = FALSE, na.strings = "")
    need <- c("level", "source_name", "hmis_name")
    if (!all(need %in% names(cw))) {
      stop("Crosswalk needs columns: ", paste(need, collapse = ", "))
    }
    for (lv in 2:level) {
      col <- paste0("admin_area_", lv)
      map <- cw[cw$level == lv & !is.na(cw$hmis_name) & cw$hmis_name != "", ]
      if (nrow(map) == 0) {
        message("Crosswalk has no mapped rows for level ", lv, " — leaving those names as they are")
        next
      }
      lookup <- stats::setNames(map$hmis_name, map$source_name)
      hit <- d[[col]] %in% names(lookup)
      unmapped <- sort(unique(d[[col]][!hit]))
      if (length(unmapped) > 0) {
        msg <- sprintf("%d %s name(s) not in the crosswalk: %s",
                       length(unmapped), col, paste(unmapped, collapse = ", "))
        if (strict) stop(msg, "\nMap them, or pass strict = FALSE to export anyway.")
        message(msg)
      }
      d[[col]][hit] <- unname(lookup[d[[col]][hit]])
    }
  }

  if (include_admin_area_1) {
    if (!"admin_area_1" %in% names(df)) stop("No admin_area_1 to include")
    a1 <- unique(df$admin_area_1[!is.na(df$admin_area_1) & df$admin_area_1 != ""])
    if (length(a1) != 1) stop("Expected exactly one admin_area_1 value, found ", length(a1))
    d$admin_area_1 <- a1
  }

  out_cols <- c(if (include_admin_area_1) "admin_area_1",
                area_cols, "year", "population_type", "count")
  d <- d[, out_cols, drop = FALSE]

  # The importer refuses repeated keys.
  key <- do.call(paste, c(d[, c(area_cols, "year", "population_type")], sep = "\r"))
  if (anyDuplicated(key)) {
    dup <- key[duplicated(key)][1]
    stop("Duplicate key in the export: ", gsub("\r", " / ", dup))
  }
  if (any(is.na(d$count) | d$count < 0)) stop("count has NA or negative values")

  d <- d[do.call(order, d[, c(area_cols, "year", "population_type")]), , drop = FALSE]

  # Reconcile against WPP. National is never imported: the platform's
  # population level is 2, 3 or 4, and admin_area_1 figures are computed by
  # summing person-years upward. So the national total a chart shows IS this
  # file's sum, and one missing area silently shrinks it. The pipeline's own
  # admin_level == 1 rows are the WPP totals, so compare against them.
  .reconcile_against_national(df, d, level)

  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(output_dir,
                    sprintf("population_store_%s_adm%d.csv", toupper(iso3), level))
  write.csv(d, path, row.names = FALSE, na = "")
  message(sprintf("Wrote %s: %d rows | %d areas | years %d-%d | types: %s",
                  path, nrow(d), length(unique(d[[paste0("admin_area_", level)]])),
                  min(d$year), max(d$year),
                  paste(sort(unique(d$population_type)), collapse = ", ")))
  path
}
