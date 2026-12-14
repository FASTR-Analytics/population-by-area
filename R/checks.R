# Checks on a built population file, shown before anything is downloaded.

#' @param result stacked pipeline output
#' @param tolerance_pct gap between a level's sum and the national total that
#'   counts as a problem
#' @return list of checks, each list(title, ok, detail, areas) where areas is a
#'   character vector of offending area paths (may be empty)
run_population_checks <- function(result, level_names, tolerance_pct = 0.5) {
  checks <- list()
  area_cols <- grep("^admin_area_", names(result), value = TRUE)
  levels <- sort(unique(result$admin_level))
  sub_levels <- levels[levels > 1]
  nat <- result[result$admin_level == 1, c("period_id", "population_type", "count")]
  names(nat)[3] <- "national"

  path_of <- function(d, lvl) {
    cols <- area_cols[2:lvl]
    do.call(paste, c(lapply(d[cols], function(x) ifelse(is.na(x) | x == "", "?", x)), sep = " / "))
  }
  lname <- function(lvl) level_names[[as.character(lvl)]] %||% paste("Level", lvl)

  # 1. Every level adds up to the national total
  for (lvl in sub_levels) {
    d <- result[result$admin_level == lvl, ]
    s <- stats::aggregate(count ~ period_id + population_type, data = d, FUN = sum)
    s <- merge(s, nat, by = c("period_id", "population_type"))
    s$gap <- 100 * (s$count - s$national) / s$national
    worst <- s[which.max(abs(s$gap)), ]
    ok <- abs(worst$gap) <= tolerance_pct
    checks[[length(checks) + 1]] <- list(
      title = sprintf("%s: areas add up to the national total", lname(lvl)),
      ok = ok,
      detail = if (ok) { if (abs(worst$gap) < 0.01) "Largest gap under 0.01%" else sprintf("Largest gap %+.2f%%", worst$gap) }
               else sprintf("%s %s: %s against %s national (%+.1f%%)",
                            POP_TYPE_LABELS[[worst$population_type]] %||% worst$population_type,
                            substr(worst$period_id, 1, 4),
                            fmt_count(worst$count), fmt_count(worst$national), worst$gap),
      areas = character(0))
  }

  # One row per area for the remaining checks: first type, first period
  first_type <- unique(result$population_type)[1]
  first_period <- min(result$period_id)
  one <- result[result$population_type == first_type & result$period_id == first_period, ]

  # 2. Each area appears once
  dup_areas <- character(0)
  for (lvl in sub_levels) {
    p <- path_of(one[one$admin_level == lvl, ], lvl)
    dup_areas <- c(dup_areas, unique(p[duplicated(p)]))
  }
  checks[[length(checks) + 1]] <- list(
    title = "Each area appears once",
    ok = length(dup_areas) == 0,
    detail = if (length(dup_areas) == 0) "No repeated area names under the same parent"
             else sprintf("%d area names repeat under the same parent", length(dup_areas)),
    areas = dup_areas)

  # 3. Every area has its parent areas
  orphans <- character(0)
  for (lvl in sub_levels[sub_levels > 2]) {
    d <- one[one$admin_level == lvl, ]
    miss <- Reduce(`|`, lapply(d[area_cols[2:(lvl - 1)]], function(x) is.na(x) | x == ""))
    orphans <- c(orphans, path_of(d[miss, ], lvl))
  }
  checks[[length(checks) + 1]] <- list(
    title = "Every area sits inside a parent area",
    ok = length(orphans) == 0,
    detail = if (length(orphans) == 0) "All parents found"
             else sprintf("%d areas have no parent", length(orphans)),
    areas = orphans)

  # 4. No empty areas
  empty <- character(0)
  for (lvl in sub_levels) {
    d <- one[one$admin_level == lvl, ]
    empty <- c(empty, path_of(d[is.na(d$count) | d$count <= 0, ], lvl))
  }
  checks[[length(checks) + 1]] <- list(
    title = "Every area has people",
    ok = length(empty) == 0,
    detail = if (length(empty) == 0) "No area with zero population"
             else sprintf("%d areas with zero population", length(empty)),
    areas = empty)

  checks
}

fmt_count <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
