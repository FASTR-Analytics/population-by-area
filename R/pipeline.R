# Population pipeline as one function, shared by the app and the command line.
#
# Sources: UN WPP Data Portal (national totals), geoBoundaries (admin
# polygons), WorldPop R2024B 2020 rasters (spatial shares). Output is the
# stacked CSV described in run_population_pipeline.R.

POP_TYPE_LABELS <- c(
  total_population = "Total population",
  u5               = "Children under 5",
  u1               = "Children under 1",
  wra              = "Women 15 to 49",
  live_births      = "Live births",
  pregnant_women   = "Pregnant women"
)

PIPELINE_STEPS <- c(
  outlines = "Area outlines",
  totals   = "UN national totals",
  maps     = "WorldPop maps",
  shares   = "Population by area",
  file     = "File"
)

#' Run the pipeline for one country.
#'
#' @param progress function(step, status, detail) called as each step starts
#'   ("running") and ends ("done"). step is a name of PIPELINE_STEPS.
#' @return list(result, chain, levels, out_path)
build_population <- function(iso3, years, pop_types,
                             max_level = 4,
                             pregnancy_multiplier = 1.05,
                             cache_dir = "cache",
                             output_dir = "output",
                             progress = function(step, status, detail = "") NULL) {
  iso3 <- toupper(iso3)
  dir.create(cache_dir,  showWarnings = FALSE, recursive = TRUE)
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

  step <- function(name, detail_fn, expr) {
    progress(name, "running", "")
    value <- force(expr)
    progress(name, "done", detail_fn(value))
    value
  }

  progress("outlines", "running", "")
  levels_df <- probe_geoboundaries_levels(iso3, max_level = max_level,
                                          cache_dir = cache_dir)
  available <- levels_df$adm_level[levels_df$available]
  if (length(available) == 0) stop("geoBoundaries has no outlines for ", iso3)

  chain <- build_admin_chain(iso3, levels_df, cache_dir = cache_dir)
  progress("outlines", "done",
           sprintf("%s areas at the deepest level",
                   format(nrow(chain[[as.character(max(available))]]), big.mark = ",")))

  wpp <- step("totals",
    function(v) sprintf("%d years", length(unique(v$year))),
    fetch_wpp_population(iso3 = iso3, years = years, pop_types = pop_types,
                         cache_dir = cache_dir,
                         pregnancy_multiplier = pregnancy_multiplier))

  step("maps",
    function(v) sprintf("%d maps", v),
    {
      n <- 0
      for (pt in pop_types) {
        n <- n + length(get_worldpop_raster_paths(iso3, WORLDPOP_REFERENCE_YEAR, pt,
                                                  cache_dir = cache_dir))
      }
      n
    })

  weights <- step("shares",
    function(v) sprintf("%d admin levels", length(v)),
    {
      w <- list()
      for (lvl in available) {
        w[[as.character(lvl)]] <- compute_worldpop_weights(
          iso3 = iso3, admin_sf = chain[[as.character(lvl)]],
          years = years, pop_types = pop_types, cache_dir = cache_dir)
      }
      w
    })

  result <- disaggregate_population(wpp, weights, chain, max_level = max(available))

  out_path <- step("file",
    function(v) sprintf("%s rows", format(nrow(result), big.mark = ",")),
    write_population_csv(result, iso3, output_dir))

  list(result = result, chain = chain, levels = levels_df, out_path = out_path)
}
