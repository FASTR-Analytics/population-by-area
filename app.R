# Population by area: builds sub-national population files from UN WPP,
# WorldPop and geoBoundaries, for any country.

library(shiny)
library(leaflet)

source("R/setup.R")
source("R/job.R")

APP_DIR <- normalizePath(".")
options(shiny.maxRequestSize = 1024^3)   # HMIS extracts can be several hundred MB

COUNTRIES <- c("AFG", "BGD", "BFA", "CMR", "CAF", "TCD", "COD", "CIV", "ETH",
               "GHA", "GIN", "HTI", "KEN", "LBR", "MDG", "MWI", "MLI", "MRT",
               "NGA", "SEN", "SLE", "SOM", "UGA", "ZMB")
COUNTRY_CHOICES <- setNames(COUNTRIES, countrycode::countrycode(COUNTRIES, "iso3c", "country.name"))
COUNTRY_CHOICES <- COUNTRY_CHOICES[order(names(COUNTRY_CHOICES))]

RAMP <- c("#E7EEE2", "#C6DABF", "#9BC0A0", "#6C9F86", "#43796C", "#1F4E4A", "#12312F")

fmt_n <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)

step_mark <- function(status) {
  switch(status,
    done    = tags$span(class = "mark mark-done", `aria-label` = "done"),
    running = tags$span(class = "mark mark-running", `aria-label` = "running"),
    failed  = tags$span(class = "mark mark-failed", `aria-label` = "failed"),
    tags$span(class = "mark", `aria-label` = "waiting"))
}

ui <- fluidPage(
  title = "Population by area",
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Public+Sans:wght@400;500;600;700&display=swap"),
    tags$link(rel = "stylesheet", href = "style.css")
  ),
  div(class = "shell",
    tags$aside(class = "side",
      tags$h1("Population by area"),
      selectizeInput("country", "Country", choices = c("Choose a country" = "", COUNTRY_CHOICES),
                     options = list(create = TRUE, createOnBlur = TRUE,
                                    render = I("{option_create: function(d, e) { return '<div class=\"create\">Use ISO3 code ' + e(d.input.toUpperCase()) + '</div>'; }}"))),
      uiOutput("level_ui"),
      sliderInput("years", "Years", min = 2015, max = 2030, value = c(2018, 2026),
                  step = 1, sep = "", ticks = FALSE),
      checkboxGroupInput("pop_types", "Population",
                         choiceNames = unname(POP_TYPE_LABELS),
                         choiceValues = names(POP_TYPE_LABELS),
                         selected = "total_population"),
      conditionalPanel("input.pop_types && input.pop_types.indexOf('pregnant_women') > -1",
        numericInput("preg_mult", "Pregnancies per live birth", value = 1.05,
                     min = 1, max = 1.3, step = 0.01)),
      actionButton("build", "Build population file", class = "btn-build"),
      uiOutput("steps_ui")
    ),
    tags$main(class = "stage",
      uiOutput("tabs_ui"),
      div(class = "stage-body",
        uiOutput("view_ui"),
        leafletOutput("map", height = "100%"),
        conditionalPanel("input.tab == 'checks'", class = "overlay",
          uiOutput("checks_ui")),
        conditionalPanel("input.tab == 'platform'", class = "overlay",
          div(class = "pf",
            div(class = "pf-inputs",
              uiOutput("pf_level_ui"),
              fileInput("hmis_file", "HMIS area names", accept = ".csv",
                        buttonLabel = "Choose CSV", placeholder = "admin_area_2, admin_area_3 ..."),
              fileInput("saved_matches", "Saved matches", accept = ".csv",
                        buttonLabel = "Choose CSV", placeholder = "Optional")
            ),
            uiOutput("pf_summary"),
            uiOutput("pf_editor"),
            DT::DTOutput("pf_table"),
            uiOutput("pf_downloads")
          ))
      )
    )
  )
)

server <- function(input, output, session) {
  job    <- reactiveVal(NULL)
  job_dirs <- character(0)   # this visit's build folders, removed when it ends
  steps  <- reactiveVal(NULL)
  built  <- reactiveVal(NULL)
  failed <- reactiveVal(NULL)

  iso3 <- reactive({
    x <- toupper(trimws(input$country %||% ""))
    if (grepl("^[A-Z]{3}$", x)) x else ""
  })

  levels_info <- reactive({
    req(nzchar(iso3()))
    tryCatch(probe_geoboundaries_levels(iso3(), max_level = 4, cache_dir = "cache"),
             error = function(e) NULL)
  })

  output$level_ui <- renderUI({
    req(nzchar(iso3()))
    lv <- levels_info()
    if (!is.null(lv)) lv <- lv[lv$available & lv$adm_level > 0, , drop = FALSE]
    if (is.null(lv) || nrow(lv) == 0) {
      return(p(class = "note-error", "geoBoundaries has no outlines for ", iso3(), "."))
    }
    nm <- ifelse(is.na(lv$unit_name) | !nzchar(lv$unit_name), paste0("ADM", lv$adm_level), lv$unit_name)
    labels <- sprintf("%s (%s)", nm, fmt_n(lv$adm_unit_count))
    radioButtons("max_level", "Deepest level", choiceNames = labels,
                 choiceValues = lv$adm_level, selected = max(lv$adm_level[lv$adm_level <= 2]))
  })

  # Country outline before any build
  observeEvent(iso3(), {
    built(NULL); failed(NULL); steps(NULL)
    req(nzchar(iso3()))
    outline <- tryCatch(sf::st_transform(fetch_geoboundaries(iso3(), 0, "cache"), 4326),
                        error = function(e) NULL)
    proxy <- leafletProxy("map") |> clearShapes() |> clearControls()
    if (!is.null(outline)) {
      bb <- sf::st_bbox(outline)
      proxy |> addPolygons(data = outline, color = "#56676D", weight = 1,
                           fillColor = "#E7EEE2", fillOpacity = 0.6) |>
        fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    }
  })

  observeEvent(input$build, {
    if (!nzchar(iso3())) {
      showNotification("Choose a country first.", type = "warning"); return()
    }
    if (length(input$pop_types) == 0) {
      showNotification("Choose at least one population.", type = "warning"); return()
    }
    if (!is.null(job()) && job()$proc$is_alive()) return()
    params <- list(iso3 = iso3(), years = seq(input$years[1], input$years[2]),
                   pop_types = input$pop_types,
                   max_level = as.integer(input$max_level %||% 4),
                   pregnancy_multiplier = input$preg_mult %||% 1.05)
    old <- built()
    if (!is.null(old)) unlink(dirname(old$out_path), recursive = TRUE)
    built(NULL); failed(NULL)
    j <- start_build_job(APP_DIR, params)
    job_dirs <<- c(job_dirs, j$dir)
    job(j)
    steps(read_job_progress(job()))
  })

  observe({
    j <- job(); req(j)
    st <- read_job_progress(j)
    alive <- j$proc$is_alive()
    if (alive) {
      invalidateLater(700)
    } else {
      res_file <- file.path(j$dir, "result.rds")
      err_file <- file.path(j$dir, "error.txt")
      if (file.exists(res_file)) {
        built(c(readRDS(res_file), list(params = j$params)))
      } else {
        msg <- if (file.exists(err_file)) paste(readLines(err_file, warn = FALSE), collapse = " ")
               else "The build stopped without a result."
        st$status[st$status == "running"] <- "failed"
        failed(msg)
      }
      job(NULL)
    }
    steps(st)
  })

  output$steps_ui <- renderUI({
    st <- steps(); req(st)
    tagList(
      tags$ol(class = "steps",
        lapply(seq_len(nrow(st)), function(i) {
          tags$li(class = paste0("step step-", st$status[i]),
            step_mark(st$status[i]),
            span(class = "step-label", st$label[i]),
            span(class = "step-detail",
                 if (st$status[i] == "done") {
                   paste0(st$detail[i], if (!is.na(st$seconds[i])) sprintf(", %.0f s", st$seconds[i]) else "")
                 }))
        })),
      if (!is.null(failed())) p(class = "note-error", failed(), " Build again to retry.")
    )
  })

  # Map view controls, shown once a build is ready
  output$view_ui <- renderUI({
    b <- built(); req(b)
    lv <- b$levels[b$levels$available & b$levels$adm_level > 0 &
                   b$levels$adm_level <= b$params$max_level, , drop = FALSE]
    nm <- ifelse(is.na(lv$unit_name) | !nzchar(lv$unit_name), paste0("ADM", lv$adm_level), lv$unit_name)
    yrs <- b$params$years
    div(class = "view",
      selectInput("view_level", "Level", choices = setNames(lv$adm_level, nm),
                  selected = max(lv$adm_level), width = "200px"),
      selectInput("view_type", "Population",
                  choices = setNames(b$params$pop_types, POP_TYPE_LABELS[b$params$pop_types]),
                  width = "200px"),
      selectInput("view_year", "Year", choices = rev(yrs), selected = max(yrs), width = "110px"),
      div(class = "view-download",
          downloadButton("download", sprintf("Download %s", basename(b$out_path)),
                         class = "btn-download"))
    )
  })

  outputOptions(output, "view_ui", suspendWhenHidden = FALSE)

  output$download <- downloadHandler(
    filename = function() basename(built()$out_path),
    content  = function(file) file.copy(built()$out_path, file)
  )

  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(zoomSnap = 0.25, attributionControl = FALSE)) |>
      setView(lng = 20, lat = 5, zoom = 3)
  })

  fitted <- reactiveVal("")

  observe({
    b <- built(); req(b, input$view_level, input$view_type, input$view_year)
    lvl <- input$view_level
    shp <- b$shapes[[lvl]]; req(shp)
    area_col <- sprintf("admin_area_%d", as.integer(lvl) + 1)
    vals <- b$result[b$result$admin_level == as.integer(lvl) + 1 &
                     b$result$population_type == input$view_type &
                     b$result$period_id == as.integer(input$view_year) * 100 + 1, ]
    # Match on the full parent chain, since area names repeat across parents
    key_cols <- grep("^admin_area_", names(shp), value = TRUE)
    key_cols <- key_cols[key_cols %in% names(vals)]
    k_shp <- do.call(paste, c(sf::st_drop_geometry(shp)[key_cols], sep = "|"))
    k_val <- do.call(paste, c(vals[key_cols], sep = "|"))
    shp$count <- vals$count[match(k_shp, k_val)]

    finite <- shp$count[is.finite(shp$count)]
    req(length(finite) > 0)
    breaks <- unique(stats::quantile(finite, probs = seq(0, 1, length.out = 8), names = FALSE))
    if (length(breaks) < 2) breaks <- c(min(finite) - 1, max(finite) + 1)
    pal <- colorBin(RAMP[seq_len(length(breaks) - 1)], domain = finite, bins = breaks,
                    na.color = "#FFFFFF")
    labels <- lapply(sprintf("<strong>%s</strong><br>%s", htmltools::htmlEscape(shp[[area_col]]),
                             ifelse(is.na(shp$count), "No value", fmt_n(shp$count))), HTML)
    legend_labels <- sprintf("%s to %s", fmt_n(head(breaks, -1)), fmt_n(tail(breaks, -1)))
    bb <- sf::st_bbox(shp)
    fit_key <- paste(b$out_path, lvl)

    m <- leafletProxy("map") |> clearShapes() |> clearControls() |>
      addPolygons(data = shp, fillColor = pal(shp$count), fillOpacity = 0.92,
                  color = "#F4F6F5", weight = if (nrow(shp) > 300) 0.4 else 0.8,
                  label = labels,
                  labelOptions = labelOptions(className = "area-label", direction = "auto"),
                  highlightOptions = highlightOptions(color = "#17262B", weight = 2, bringToFront = TRUE)) |>
      addLegend("bottomleft", colors = RAMP[seq_len(length(breaks) - 1)],
                labels = legend_labels, opacity = 1,
                title = sprintf("%s, %s", POP_TYPE_LABELS[[input$view_type]], input$view_year)) |>
      addControl(HTML("Sources: UN World Population Prospects; WorldPop 2020, 1 km; geoBoundaries"),
                 position = "bottomright", className = "source")
    if (!identical(isolate(fitted()), fit_key)) {
      m |> fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
      fitted(fit_key)
    }
  })

  # ---- Tabs ------------------------------------------------------------------

  level_names <- reactive({
    b <- built(); req(b)
    lv <- b$levels[b$levels$available, , drop = FALSE]
    nm <- ifelse(is.na(lv$unit_name) | !nzchar(lv$unit_name), paste0("ADM", lv$adm_level), lv$unit_name)
    setNames(as.list(nm), lv$adm_level + 1)   # keyed by admin_level in the file
  })

  checks <- reactive({
    b <- built(); req(b)
    run_population_checks(b$result, level_names())
  })

  output$tabs_ui <- renderUI({
    b <- built(); req(b)
    n_flag <- sum(!vapply(checks(), `[[`, logical(1), "ok"))
    radioButtons("tab", NULL, inline = TRUE,
                 choiceNames = list("Map",
                                    if (n_flag == 0) "Checks" else sprintf("Checks (%d to look at)", n_flag),
                                    "Platform file"),
                 choiceValues = c("map", "checks", "platform"), selected = "map")
  })

  output$checks_ui <- renderUI({
    ck <- checks()
    tags$ul(class = "checks",
      lapply(ck, function(x) {
        tags$li(class = if (x$ok) "check check-ok" else "check check-flag",
          tags$span(class = if (x$ok) "mark mark-done" else "mark mark-flag"),
          div(
            div(class = "check-title", x$title),
            div(class = "check-detail", x$detail),
            if (length(x$areas) > 0) tags$ul(class = "check-areas",
              lapply(head(x$areas, 30), tags$li),
              if (length(x$areas) > 30) tags$li(sprintf("and %d more", length(x$areas) - 30)))
          ))
      }))
  })

  # ---- Platform file: match areas to HMIS names --------------------------------

  output$pf_level_ui <- renderUI({
    b <- built(); req(b)
    lv <- sort(unique(b$result$admin_level))
    lv <- lv[lv >= 2 & lv <= 4]
    nm <- vapply(as.character(lv), function(k) level_names()[[k]] %||% paste("Level", k), character(1))
    selectInput("pf_level", "Platform level", choices = setNames(lv, sprintf("%s (admin_area_%d)", nm, lv)),
                selected = max(lv), width = "260px")
  })

  pf_lvl <- reactive({ req(input$pf_level); as.integer(input$pf_level) })

  hmis_areas <- reactive({
    req(input$hmis_file)
    tryCatch(read_hmis_areas(input$hmis_file$datapath, pf_lvl()),
             error = function(e) structure(list(), message = conditionMessage(e)))
  })

  pop_areas <- reactive({ b <- built(); req(b); population_areas(b$result, pf_lvl()) })
  hmis_paths <- reactive({
    h <- hmis_areas(); req(is.data.frame(h))
    area_path(h, paste0("admin_area_", 2:pf_lvl()))
  })

  matches <- reactiveVal(NULL)
  observe({
    h <- hmis_areas(); pa <- pop_areas()
    if (!is.data.frame(h)) { matches(NULL); return() }
    matches(suggest_matches(pa, h, pf_lvl()))
  })

  observeEvent(input$saved_matches, {
    m <- matches()
    if (is.null(m)) { showNotification("Choose the HMIS area names first.", type = "warning"); return() }
    s <- tryCatch(utils::read.csv(input$saved_matches$datapath, stringsAsFactors = FALSE,
                                  na.strings = character(0)),
                  error = function(e) NULL)
    if (is.null(s) || !all(c("source_path", "hmis_path") %in% names(s))) {
      showNotification("That file has no source_path and hmis_path columns.", type = "error"); return()
    }
    ok <- s$source_path %in% m$source_path & (s$hmis_path %in% hmis_paths() | s$hmis_path == LEAVE_OUT)
    i <- match(s$source_path[ok], m$source_path)
    m$hmis_path[i] <- s$hmis_path[ok]; m$how[i] <- "saved"
    matches(m)
    showNotification(sprintf("%d of %d saved matches applied.", sum(ok), nrow(s)))
  })

  # Rows needing a choice first, then the rest, in a stable order
  pf_display <- reactive({
    m <- matches(); req(m)
    pa <- pop_areas()
    d <- data.frame(source_path = m$source_path,
                    people = pa$count[match(m$source_path, pa$source_path)],
                    hmis_path = m$hmis_path, how = m$how, stringsAsFactors = FALSE)
    d[order(nzchar(d$hmis_path), d$source_path), , drop = FALSE]
  })

  output$pf_summary <- renderUI({
    h <- hmis_areas()
    if (!is.null(attr(h, "message"))) return(p(class = "note-error", attr(h, "message")))
    m <- matches(); req(m)
    lvl_name <- tolower(level_names()[[as.character(pf_lvl())]] %||% "areas")
    todo <- sum(!nzchar(m$hmis_path))
    chosen <- m$hmis_path[nzchar(m$hmis_path) & m$hmis_path != LEAVE_OUT]
    no_pop <- setdiff(hmis_paths(), chosen)
    shared <- unique(chosen[duplicated(chosen)])
    left <- sum(m$hmis_path == LEAVE_OUT)
    div(class = "pf-summary",
      p(class = "pf-count", HTML(paste0(
        sprintf("%d of %d %s matched", nrow(m) - todo, nrow(m), htmltools::htmlEscape(lvl_name)),
        if (todo > 0) sprintf('<span class="pf-todo">, %d to choose</span>', todo)))),
      if (left > 0) p(sprintf("%d left out: their people are not in the platform file.", left)),
      if (length(shared) > 0) p(sprintf("%d HMIS areas receive more than one area, added together: %s.",
                                        length(shared), paste(shared, collapse = "; "))),
      if (length(no_pop) > 0 && todo == 0) p(class = "note-error",
        sprintf("%d HMIS areas get no population: %s.", length(no_pop),
                paste(head(no_pop, 12), collapse = "; ")),
        if (length(no_pop) > 12) sprintf(" And %d more.", length(no_pop) - 12))
    )
  })

  output$pf_table <- DT::renderDT({
    d <- pf_display()
    shown <- data.frame(
      Area = d$source_path,
      People = fmt_n(d$people),
      `HMIS area` = ifelse(nzchar(d$hmis_path), d$hmis_path, ""),
      Match = ifelse(d$how == "same name", "Same name",
              ifelse(d$hmis_path == LEAVE_OUT, "Left out",
              ifelse(nzchar(d$hmis_path), "Chosen", "To choose"))),
      check.names = FALSE, stringsAsFactors = FALSE)
    DT::datatable(shown, rownames = FALSE, selection = "single", class = "pf-table",
                  options = list(pageLength = 12, dom = "ftp", ordering = FALSE,
                                 language = list(search = "Find", zeroRecords = "No areas")))
  })
  pf_proxy <- DT::dataTableProxy("pf_table")

  pf_selected <- reactive({
    i <- input$pf_table_rows_selected; req(length(i) == 1)
    pf_display()$source_path[i]
  })

  output$pf_editor <- renderUI({
    src <- pf_selected(); m <- matches(); req(m)
    cand <- candidate_names(src, hmis_paths(), m, pf_lvl())
    current <- m$hmis_path[m$source_path == src]
    div(class = "pf-editor",
      div(class = "pf-editor-area", src),
      selectizeInput("pf_choice", NULL, choices = c(cand, LEAVE_OUT),
                     selected = if (nzchar(current)) current else cand[1], width = "100%"),
      actionButton("pf_apply", "Use this area", class = "btn-download")
    )
  })

  observeEvent(input$pf_apply, {
    src <- pf_selected(); m <- matches(); req(m, input$pf_choice)
    m$hmis_path[m$source_path == src] <- input$pf_choice
    m$how[m$source_path == src] <- "chosen"
    old <- pf_display()
    matches(m)
    # Move to the next area still to choose
    nxt <- which(!nzchar(m$hmis_path[match(old$source_path, m$source_path)]))
    new_order <- pf_display()
    if (length(nxt) > 0) {
      DT::selectRows(pf_proxy, match(old$source_path[nxt[1]], new_order$source_path))
    } else {
      DT::selectRows(pf_proxy, NULL)
    }
  })

  output$pf_downloads <- renderUI({
    m <- matches(); req(m)
    complete <- all(nzchar(m$hmis_path))
    div(class = "pf-downloads",
      downloadButton("dl_matches", "Download matches", class = "btn-download"),
      {
        label <- sprintf("Download population_store_%s_adm%d.csv", built()$params$iso3, pf_lvl())
        if (complete) downloadButton("dl_platform", label, class = "btn-download btn-primary-dl")
        else tags$button(type = "button", class = "btn btn-download btn-primary-dl", disabled = NA,
                         icon("download"), label)
      }
    )
  })

  output$dl_matches <- downloadHandler(
    filename = function() sprintf("matches_%s_adm%d.csv", built()$params$iso3, pf_lvl()),
    content = function(file) {
      m <- matches(); m$level <- pf_lvl()
      utils::write.csv(m[c("level", "source_path", "hmis_path", "how")], file, row.names = FALSE)
    })

  output$dl_platform <- downloadHandler(
    filename = function() sprintf("population_store_%s_adm%d.csv", built()$params$iso3, pf_lvl()),
    content = function(file) {
      pf <- build_platform_file(built()$result, pf_lvl(), matches())
      utils::write.csv(pf$file, file, row.names = FALSE, na = "")
    })

  session$onSessionEnded(function() {
    j <- isolate(job())
    if (!is.null(j) && j$proc$is_alive()) j$proc$kill()
    unlink(job_dirs, recursive = TRUE)
  })
}

shinyApp(ui, server)
