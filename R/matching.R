# Matching population areas to the instance's HMIS area names, and the
# platform population-store export built from those matches.
#
# Names are only filled in automatically when they are the same apart from
# case, accents, spaces, punctuation, a DHIS2 two-letter prefix or an admin
# type word (Province, State, District...). Everything else is chosen by the
# person. Different spellings can be different places.

ADMIN_TYPE_WORDS <- c("province", "provincia", "state", "region",
                      "district", "county", "zone", "prefecture",
                      "department", "departement", "governorate", "lga")

LEAVE_OUT <- "(leave out)"

normalise_area_name <- function(x) {
  y <- ifelse(is.na(x), "", x)
  y <- sub("^[a-z]{2} (?=[A-Z])", "", y, perl = TRUE)     # DHIS2 prefix: "me Mashonaland"
  y <- iconv(y, to = "ASCII//TRANSLIT", sub = "")
  y <- tolower(y)
  y <- gsub("[^a-z0-9 ]", " ", y)
  words <- strsplit(y, " +")
  vapply(words, function(w) paste(w[nzchar(w) & !w %in% ADMIN_TYPE_WORDS], collapse = ""),
         character(1))
}

#' Read the HMIS area paths from an uploaded CSV.
#' @return data.frame with admin_area_2..admin_area_<level>, one row per area
read_hmis_areas <- function(path, level) {
  cols <- paste0("admin_area_", 2:level)
  head_names <- names(data.table::fread(path, nrows = 0))
  missing <- setdiff(cols, head_names)
  if (length(missing) > 0) {
    stop(sprintf("The file has no %s column. It needs %s.",
                 paste(missing, collapse = ", "), paste(cols, collapse = ", ")))
  }
  d <- unique(data.table::fread(path, select = cols, colClasses = "character",
                                encoding = "UTF-8"))
  d <- as.data.frame(d)
  keep <- Reduce(`&`, lapply(d[cols], function(x) !is.na(x) & nzchar(trimws(x))))
  d <- d[keep, , drop = FALSE]
  d[do.call(order, d[cols]), , drop = FALSE]
}

area_path <- function(d, cols) do.call(paste, c(d[cols], sep = " / "))

#' Population areas at one level, with the latest-year total for display.
population_areas <- function(result, level) {
  cols <- paste0("admin_area_", 2:level)
  d <- result[result$admin_level == level, , drop = FALSE]
  pid <- as.integer(d$period_id)
  latest <- max(pid[pid %% 100 == 1])
  first_type <- if ("total_population" %in% d$population_type) "total_population" else d$population_type[1]
  d <- d[pid == latest & d$population_type == first_type, c(cols, "count"), drop = FALSE]
  d$source_path <- area_path(d, cols)
  d[order(d$source_path), , drop = FALSE]
}

#' Suggested matches: only names that are the same after normalising, within
#' the matched parent, and only when exactly one HMIS name fits.
#' @return data.frame source_path, hmis_path, how ("same name" or "")
suggest_matches <- function(pop_areas, hmis_areas, level) {
  out <- data.frame(source_path = pop_areas$source_path, hmis_path = "", how = "",
                    stringsAsFactors = FALSE)
  parent_match <- list()  # source parent path -> hmis parent path
  for (lv in 2:level) {
    cols <- paste0("admin_area_", 2:lv)
    src <- unique(pop_areas[cols])
    hm  <- unique(hmis_areas[cols])
    src_path <- area_path(src, cols); hm_path <- area_path(hm, cols)
    src_par  <- if (lv > 2) area_path(src, cols[-length(cols)]) else rep("", nrow(src))
    hm_par   <- if (lv > 2) area_path(hm,  cols[-length(cols)]) else rep("", nrow(hm))
    src_key  <- normalise_area_name(src[[cols[length(cols)]]])
    hm_key   <- normalise_area_name(hm[[cols[length(cols)]]])
    m <- list()
    for (i in seq_len(nrow(src))) {
      target_parent <- if (lv > 2) parent_match[[src_par[i]]] else ""
      if (is.null(target_parent)) next
      cand <- which(hm_par == target_parent & hm_key == src_key[i] & nzchar(src_key[i]))
      if (length(cand) == 1) m[[src_path[i]]] <- hm_path[cand]
    }
    parent_match <- m
  }
  hit <- out$source_path %in% names(parent_match)
  out$hmis_path[hit] <- unlist(parent_match[out$source_path[hit]])
  out$how[hit] <- "same name"
  out
}

#' HMIS names to offer for one population area, closest spelling first,
#' within the matched parent when there is one.
candidate_names <- function(source_path, hmis_paths, matches, level) {
  parts <- strsplit(source_path, " / ", fixed = TRUE)[[1]]
  pool <- hmis_paths
  if (level > 2) {
    parent_src <- paste(parts[-length(parts)], collapse = " / ")
    # The parent's match is implied by any matched sibling
    sib <- matches$hmis_path[startsWith(matches$source_path, paste0(parent_src, " / ")) &
                             nzchar(matches$hmis_path) & matches$hmis_path != LEAVE_OUT]
    if (length(sib) > 0) {
      hp <- sub(" / [^/]+$", "", sib[1])
      within <- pool[startsWith(pool, paste0(hp, " / "))]
      if (length(within) > 0) pool <- c(within, setdiff(pool, within))
    }
  }
  last <- function(p) sub("^.* / ", "", p)
  d <- utils::adist(normalise_area_name(parts[length(parts)]), normalise_area_name(last(pool)))[1, ]
  pool[order(d, seq_along(pool))]
}

#' Platform population-store CSV from the matches.
#'
#' Areas matched to the same HMIS area are added together (a merged district).
#' Areas left out are dropped, and the people in them are reported.
build_platform_file <- function(result, level, matches) {
  cols <- paste0("admin_area_", 2:level)
  d <- result[result$admin_level == level & result$population_type %in% names(PLATFORM_TYPE_MAP), , drop = FALSE]
  d <- .collapse_to_year(d, cols)
  d$source_path <- area_path(d, cols)
  m <- matches[nzchar(matches$hmis_path) & matches$hmis_path != LEAVE_OUT, ]
  d$hmis_path <- m$hmis_path[match(d$source_path, m$source_path)]
  left_out <- d[is.na(d$hmis_path), , drop = FALSE]
  d <- d[!is.na(d$hmis_path), , drop = FALSE]
  parts <- do.call(rbind, strsplit(d$hmis_path, " / ", fixed = TRUE))
  for (i in seq_along(cols)) d[[cols[i]]] <- parts[, i]
  out <- stats::aggregate(d["count"], by = d[c(cols, "year", "population_type")], FUN = sum)
  out$population_type <- unname(PLATFORM_TYPE_MAP[out$population_type])
  out <- out[do.call(order, out[c(cols, "year", "population_type")]), c(cols, "year", "population_type", "count")]
  out$count <- round(out$count)
  list(file = out, left_out = unique(left_out$source_path))
}
