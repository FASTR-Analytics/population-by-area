# Background runs: one R process per build, so the page stays responsive.
# The process writes progress lines and, at the end, an RDS with the result
# and simplified outlines for the map.

start_build_job <- function(app_dir, params) {
  job_dir <- tempfile("build_")
  dir.create(job_dir)
  proc <- callr::r_bg(
    function(app_dir, job_dir, params) {
      setwd(app_dir)
      source("R/setup.R")
      progress_file <- file.path(job_dir, "progress.tsv")
      progress <- function(step, status, detail = "") {
        cat(sprintf("%s\t%s\t%s\t%s\n", step, status,
                    format(Sys.time(), "%Y-%m-%d %H:%M:%OS3"),
                    gsub("[\t\n]", " ", detail)),
            file = progress_file, append = TRUE)
      }
      tryCatch({
        built <- build_population(
          iso3 = params$iso3, years = params$years, pop_types = params$pop_types,
          max_level = params$max_level,
          pregnancy_multiplier = params$pregnancy_multiplier,
          cache_dir = "cache", output_dir = job_dir, progress = progress)
        shapes <- lapply(built$chain, function(x) {
          x <- sf::st_transform(x, 4326)
          s <- tryCatch(sf::st_simplify(x, preserveTopology = TRUE, dTolerance = 250),
                        error = function(e) x)
          s[!sf::st_is_empty(s), c("admin_id", grep("^admin_area_", names(s), value = TRUE))]
        })
        saveRDS(list(result = built$result, shapes = shapes, levels = built$levels,
                     out_path = built$out_path),
                file.path(job_dir, "result.rds"))
      }, error = function(e) {
        writeLines(conditionMessage(e), file.path(job_dir, "error.txt"))
      })
      invisible(NULL)
    },
    args = list(app_dir = app_dir, job_dir = job_dir, params = params),
    stdout = file.path(job_dir, "log.txt"), stderr = "2>&1",
    supervise = TRUE
  )
  list(proc = proc, dir = job_dir, started = Sys.time(), params = params)
}

read_job_progress <- function(job) {
  f <- file.path(job$dir, "progress.tsv")
  steps <- data.frame(step = names(PIPELINE_STEPS), label = unname(PIPELINE_STEPS),
                      status = "waiting", detail = "", seconds = NA_real_,
                      stringsAsFactors = FALSE)
  if (!file.exists(f)) return(steps)
  lines <- readLines(f, warn = FALSE)
  starts <- list()
  for (ln in lines) {
    p <- strsplit(ln, "\t", fixed = TRUE)[[1]]
    if (length(p) < 3) next
    i <- match(p[1], steps$step)
    if (is.na(i)) next
    t <- as.POSIXct(p[3], format = "%Y-%m-%d %H:%M:%OS")
    steps$status[i] <- p[2]
    if (p[2] == "running") starts[[p[1]]] <- t
    if (p[2] == "done") {
      steps$detail[i] <- if (length(p) >= 4) p[4] else ""
      if (!is.null(starts[[p[1]]])) {
        steps$seconds[i] <- as.numeric(difftime(t, starts[[p[1]]], units = "secs"))
      }
    }
  }
  steps
}
