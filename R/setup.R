# Loads packages, the UN key and every pipeline function. Sourced by the app,
# its background runs and the command-line runner, from the app folder.

if (file.exists(".Renviron")) readRenviron(".Renviron")

required_pkgs <- c("httr", "jsonlite", "dplyr", "sf", "terra", "countrycode")
missing <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("Missing packages: ", paste(missing, collapse = ", "))
}
suppressPackageStartupMessages({
  library(httr); library(jsonlite); library(dplyr); library(sf); library(terra)
})

for (f in c("cache_io", "fetch_wpp", "fetch_worldpop", "fetch_geoboundaries",
            "spatial_join_parents", "disaggregate", "write_output",
            "write_platform_csv", "pipeline", "checks", "matching")) {
  source(file.path("R", paste0(f, ".R")))
}
