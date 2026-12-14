# Population pipeline from the command line (the app runs the same function).
#
# Country-agnostic. No DHIS2 dependency. Uses three open data sources:
#   - UN WPP Data Portal API (national totals + age/sex)
#   - geoBoundaries.org (admin polygons, ADM0..ADM4)
#   - WorldPop R2024B 1 km, 2020 (spatial shares, frozen at 2020)
#
# Output: output/total_population_{ISO3}.csv with stacked rows at every
# admin level the country has, every year, every population type:
#   admin_level, admin_area_1..N, period_id (YYYYMM, annual values repeated
#   for each month), population_type, count
#
# Usage:
#   Rscript run_population_pipeline.R ZMB
#   or set COUNTRY_ISO3, YEARS, POP_TYPES ... then source() this file.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) COUNTRY_ISO3 <- toupper(args[1])

if (!exists("COUNTRY_ISO3"))         COUNTRY_ISO3         <- "ZMB"
if (!exists("YEARS"))                YEARS                <- 2018:2026
if (!exists("POP_TYPES"))            POP_TYPES            <- c("total_population")
if (!exists("PREGNANCY_MULTIPLIER")) PREGNANCY_MULTIPLIER <- 1.05
if (!exists("MAX_ADMIN_LEVEL"))      MAX_ADMIN_LEVEL      <- 4

source("R/setup.R")

message(sprintf("\nPopulation pipeline: %s | years %s | %s\n", COUNTRY_ISO3,
                paste(range(YEARS), collapse = "-"), paste(POP_TYPES, collapse = ", ")))

built <- build_population(
  iso3 = COUNTRY_ISO3, years = YEARS, pop_types = POP_TYPES,
  max_level = MAX_ADMIN_LEVEL, pregnancy_multiplier = PREGNANCY_MULTIPLIER,
  progress = function(step, status, detail = "") {
    if (status == "done") message(sprintf("  %-20s %s", PIPELINE_STEPS[[step]], detail))
  }
)
message(sprintf("\nWrote %s", built$out_path))

# QA: country totals by admin level for the first year, total population
qa <- built$result |>
  dplyr::filter(period_id == sprintf("%d01", min(YEARS)),
                population_type == POP_TYPES[1]) |>
  dplyr::group_by(admin_level) |>
  dplyr::summarise(country_total = sum(count, na.rm = TRUE),
                   n_units = dplyr::n(), .groups = "drop")
message(sprintf("QA: %s %d %s sums by admin level (should be about equal):",
                COUNTRY_ISO3, min(YEARS), POP_TYPES[1]))
print(qa, row.names = FALSE)
