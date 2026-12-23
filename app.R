# ============================================================
#  RStone  -  lithic data entry
#  Run from this folder with:  shiny::runApp()
# ============================================================

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(shinyjs)
  library(shinyWidgets)        # pickerInput for multi-select filters
  library(DT)
  library(ggplot2)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(jsonlite)
  library(later)
  library(rlang)
  library(scales)
})
# The Schema file tab uses the Ace editor (line numbers, colours, find) when
# shinyAce is installed, and a plain text box otherwise.
HAS_ACE <- requireNamespace("shinyAce", quietly = TRUE)

source("helpers.R",                  local = TRUE)
source("modules/filter_module.R",    local = TRUE)
source("modules/analysis_code.R",    local = TRUE)
source("modules/ui_panels.R",        local = TRUE)
source("modules/server_wizard.R",    local = TRUE)
source("modules/server_view.R",      local = TRUE)
source("modules/server_reports.R",   local = TRUE)
source("modules/server_builder.R",   local = TRUE)
source("modules/server_schema.R",    local = TRUE)
source("modules/server_meta.R",      local = TRUE)
source("modules/codebook.R",         local = TRUE)
source("modules/import_data.R",      local = TRUE)
source("modules/xlsform.R",          local = TRUE)
source("modules/counts.R",           local = TRUE)
source("modules/ui_counts.R",        local = TRUE)
source("modules/server_counts.R",    local = TRUE)

options(shiny.sanitize.errors = FALSE)

# ── paths ────────────────────────────────────────────────────
CONFIG_FILE <- "config.json"
SCHEMAS_DIR <- "schemas"
DATA_DIR    <- "data"
DEFAULT_SCHEMA <- file.path(SCHEMAS_DIR, "default.cfg")
for (d in c(SCHEMAS_DIR, DATA_DIR, "log", "backups",
            file.path(DATA_DIR, "images"))) {        # images/
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}
log_info("RStone starting")

# ── CSS / JS ─────────────────────────────────────────────────
# Styles and browser behaviour live in www/rstone.css and www/rstone.js
# (Shiny serves the www/ folder automatically). Fonts are bundled in
# www/fonts so the app looks the same offline.
# The notice about new versions compares this with the tag of the latest
# release on GitHub (v2.1), so give a release the same number as here.
RSTONE_VERSION <- "2.1"
# Register www/ under its own prefix so the styles and scripts load however
# the app is started (runApp(), the RStudio button, or source("app.R")).
addResourcePath("rstone-static", normalizePath("www"))

# Figures shown with questions (FIGURE=) live in the schema folder.
addResourcePath("rstone-schemas", normalizePath(SCHEMAS_DIR))

# Serve files in assets/ to the browser at /assets/...
if (dir.exists("assets")) addResourcePath("assets", "assets")
# The documentation website (docs/index.html), opened from the sidebar.
if (file.exists(file.path("docs", "index.html"))) addResourcePath("rstone-docs", normalizePath("docs"))

# The RStone logo (www/rstone-logo.svg) and its small version for the header
# (www/rstone-mark.svg), put in the page so they take the accent colour.
rs_svg_inline <- function(file, class) {
  s <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  s <- sub("<title>[^<]*</title>\n?", "", s)
  s <- sub(' role="img" aria-label="RStone"', "", s, fixed = TRUE)
  HTML(sub("<svg ", sprintf('<svg class="%s" aria-hidden="true" ', class), s, fixed = TRUE))
}
RS_MARK <- rs_svg_inline(file.path("www", "rstone-mark.svg"), "rs-mark")
RS_LOGO <- rs_svg_inline(file.path("www", "rstone-logo.svg"), "rs-logo")

KEY_HELP <- div(id = "rs_help", class = "rs-overlay", `aria-hidden` = "true",
  div(class = "rs-help", role = "dialog", `aria-label` = "Keyboard shortcuts",
    h3("Keyboard shortcuts"),
    tags$table(tags$tbody(
      tags$tr(tags$td(span(class = "kc", "Enter")), tags$td("Next question (in notes: Enter too, Shift+Enter for a new line). On a list with nothing chosen yet, Enter takes the first option, unless switched off in Settings \u2192 Data entry")),
      tags$tr(tags$td(span(class = "kc", "Shift"), span(class = "kc", "Enter")), tags$td("Back one question, also with a dropdown list open")),
      tags$tr(tags$td(span(class = "kc", "Esc")), tags$td("Skip (questions that aren't required); close a figure or a dialog. In a dropdown, the first Esc closes the list")),
      tags$tr(tags$td(span(class = "kc", "1"), "\u2013", span(class = "kc", "9"), span(class = "kc", "0"), span(class = "kc", "a"), "\u2026"),
              tags$td("Choose the option with that key")),
      tags$tr(tags$td(span(class = "kc", "\u2190"), span(class = "kc", "\u2192"), span(class = "kc", "\u2191"), span(class = "kc", "\u2193")),
              tags$td("Move between options")),
      tags$tr(tags$td(span(class = "kc", "Ctrl"), span(class = "kc", "D")), tags$td("Start a new record from the last one (next ID)")),
      tags$tr(class = "rs-help-counts", tags$td(span(class = "kc", "+"), span(class = "kc", "\u2212")),
              tags$td("Bag counts: add 1 to the count in a cell, or take 1 away (Space adds 1 too)")),
      tags$tr(class = "rs-help-counts", tags$td(span(class = "kc", "Ctrl"), span(class = "kc", "S")),
              tags$td("Bag counts: save the bag")),
      tags$tr(tags$td(span(class = "kc", "?")), tags$td("Show or hide this list")))),
    div(class = "rs-help-foot",
        "To change an answer you've already given, click it in ",
        tags$em("This record"), ". Press ", span(class = "kc", "Esc"), " to close."),
    div(style = "text-align:right;margin-top:10px;",
        tags$button(type = "button", class = "btn rs-btn rs-close-help", "Close"))))

ui <- dashboardPage(
  skin = "blue",
  title = "RStone",
  dashboardHeader(
    title = uiOutput("app_brand", inline = TRUE),
    titleWidth = 230,
    tags$li(class = "dropdown", uiOutput("header_info", inline = TRUE))
  ),
  dashboardSidebar(
    width = 230,
    sidebarMenu(id = "tabs",
      menuItem("Data entry",   tabName = "entry",    icon = icon("pen-to-square")),
      menuItem("View records", tabName = "view",     icon = icon("table")),
      tagAppendAttributes(menuItem("Bag counts", tabName = "counts", icon = icon("boxes-stacked")),
                          class = "rs-counts-menu"),
      menuItem("Explore & check", tabName = "reports",  icon = icon("chart-bar")),
      menuItem("Schema",       tabName = "schema",   icon = icon("sliders")),
      menuItem("Settings",     tabName = "settings", icon = icon("gear")),
      menuItem("Export & Git", tabName = "export",   icon = icon("cloud-arrow-up"))
    ),
    div(class = "rs-side-actions",
        actionButton("btn_new_record", "New record", icon = icon("plus"), class = "rs-primary"),
        actionButton("btn_edit_last",  "Edit last record", icon = icon("pen"))),
    div(class = "rs-side-note",
        tags$a(class = "rs-open-help", href = "#", icon("keyboard"), " Keyboard shortcuts"),
        span(" (press ", span(class = "kc", "?"), ")")),
    if (file.exists(file.path("docs", "index.html")))
      div(class = "rs-side-note",
          tags$a(href = "rstone-docs/index.html", target = "_blank", rel = "noopener",
                 icon("book-open"), " User guide"),
          span(" and ", tags$a(href = "rstone-docs/SCHEMA_REFERENCE.html", target = "_blank", rel = "noopener", "schema reference"))),
    div(class = "rs-side-note",
        tags$a(href = paste0(RSTONE_SITE, "feedback.html"), target = "_blank", rel = "noopener",
               icon("comment"), " Feedback"),
        span(" and ", tags$a(href = rstone_problem_url(RSTONE_VERSION), target = "_blank", rel = "noopener",
                             "report a problem"))),
    # Shown by www/rstone.js when a newer version has been released.
    div(id = "rs_update", class = "rs-side-note rs-update", role = "status", `data-version` = RSTONE_VERSION,
        `data-releases` = sub("https://github.com/", "https://api.github.com/repos/", paste0(RSTONE_REPO, "/releases/latest"), fixed = TRUE),
        span(class = "rs-update-text"), " ",
        tags$a(href = paste0(RSTONE_SITE, "USER_GUIDE.html#updating-to-a-new-version"), target = "_blank", rel = "noopener",
               "How to update"))
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "stylesheet", href = paste0("rstone-static/rstone.css?v=", RSTONE_VERSION)),
      tags$link(rel = "icon", type = "image/svg+xml", href = "rstone-static/rstone-mark.svg"),
      tags$script(src = paste0("rstone-static/rstone.js?v=", RSTONE_VERSION)),
      tags$script(src = paste0("rstone-static/counts.js?v=", RSTONE_VERSION))),
    tags$script(HTML("document.body.classList.add('rs-keyhints','rs-size-m');")),
    div(id = "notif_ok",  class = "alert alert-success alert-float", style = "display:none;",
        role = "status", textOutput("notif_ok_txt")),
    div(id = "notif_err", class = "alert alert-danger alert-float",  style = "display:none;",
        role = "alert", textOutput("notif_err_txt")),
    KEY_HELP,
    tabItems(
      tabItem(tabName = "entry",    wizard_ui()),
      tabItem(tabName = "view",     view_ui()),
      tabItem(tabName = "counts",   counts_ui()),
      tabItem(tabName = "reports",  reports_ui()),
      tabItem(tabName = "schema",   schema_ui()),
      tabItem(tabName = "settings", settings_ui()),
      tabItem(tabName = "export",   export_ui())
    )
  )
)

# ── SERVER ───────────────────────────────────────────────────
server <- function(input, output, session) {

  rv <- reactiveValues(
    config        = NULL,
    schema        = NULL,
    data          = data.frame(),
    entries       = list(),
    confirmed     = character(),
    step          = 1L,
    notif_ok      = "", notif_err = "",
    git_log       = "Ready.",
    schema_status = "",
    setup_done    = FALSE,
    live_field    = NULL, live_value = "",
    captured_plots = normalize_captured(load_captured()),  # normalize on load
    save_status   = NULL,       # list(ok, time) of the last save attempt
    logo_version  = 0
  )

  shared <- new.env(parent = emptyenv())

  notify_ok <- function(msg) {
    rv$notif_ok <- msg
    shinyjs::show("notif_ok")
    shinyjs::delay(2500, shinyjs::hide("notif_ok"))
  }
  notify_err <- function(msg) {
    rv$notif_err <- msg
    shinyjs::show("notif_err")
    shinyjs::delay(4500, shinyjs::hide("notif_err"))
    log_warn(msg)
  }
  shared$notify_ok  <- notify_ok
  shared$notify_err <- notify_err

  # ----- the single, safe path for changing the data file -----
  # Every add / edit / delete / mass-edit calls this with a function that
  # transforms the CURRENT file contents (re-read from disk under the lock).
  # This stops two browser tabs, two RStone windows, or two people on a
  # shared drive from silently undoing each other's work.
  shared$file_sig <- ""
  data_path <- function() isolate(rv$config$database_file %||% rv$schema$suggested_db)
  data_cols <- function() isolate(c("DATEOFDATAENTRY", rv$schema$fields))
  shared$data_path <- data_path
  shared$apply_change <- function(change) {
    path <- data_path()
    res  <- modify_data_file(path, data_cols(), change)
    if (!is.null(res$data)) {
      rv$data <- res$data
      shared$file_sig <- data_file_signature(path)
    }
    if (isTRUE(res$ok) && nzchar(res$msg %||% "")) notify_err(res$msg)  # JSON-only warning
    if (!isTRUE(res$ok)) {
      log_warn(paste("Change not saved:", res$msg))
      session$sendCustomMessage("rstone_error_sound", list())
    }
    rv$save_status <- list(ok = isTRUE(res$ok), time = Sys.time())
    res
  }

  # Pick up changes written by another tab/window/user so this tab never
  # shows (or lets you act on) an out-of-date copy for long.
  observe({
    invalidateLater(3000)
    cfg <- rv$config; sch <- rv$schema
    if (is.null(cfg) || is.null(sch)) return()
    path <- cfg$database_file %||% sch$suggested_db
    sig <- data_file_signature(path)
    if (identical(sig, shared$file_sig)) return()
    df <- tryCatch(read_data_file(path, c("DATEOFDATAENTRY", sch$fields)),
                   error = function(e) NULL)
    if (is.null(df)) return()
    shared$file_sig <- sig
    if (!identical(df, isolate(rv$data))) {
      rv$data <- df
      log_info(sprintf("%s changed on disk - reloaded (%d records).", path, nrow(df)))
    }
  })

  output$notif_ok_txt  <- renderText(rv$notif_ok)
  output$notif_err_txt <- renderText(rv$notif_err)
  output$header_info <- renderUI({
    if (is.null(rv$config)) return(NULL)
    st <- rv$save_status
    chip <- if (is.null(st)) span(class = "rs-chip idle", icon("circle-check"), "No changes yet")
            else if (isTRUE(st$ok)) span(class = "rs-chip ok", icon("circle-check"),
                                         paste("Saved", format(st$time, "%H:%M")))
            else span(class = "rs-chip bad", icon("triangle-exclamation"), "Last save failed")
    div(class = "rs-status",
        span(class = "rs-hide-narrow", strong(rv$config$site_name %||% "RStone")),
        span(class = "rs-hide-narrow", sprintf("%d record%s", nrow(rv$data), if (nrow(rv$data) == 1) "" else "s")),
        if (isTRUE(rv$config$counts) && is.function(shared$counts_bags) && !is.null(nb <- shared$counts_bags()))
          span(class = "rs-hide-narrow", sprintf("%d bag%s", nrow(nb), if (nrow(nb) == 1) "" else "s")),
        if (nzchar(rv$config$analyst %||% ""))
          span(class = "rs-hide-narrow", icon("user"), " ", rv$config$analyst),
        chip)
  })

  # Header brand: project logo from assets/logo.* if present, else the mark.
  output$app_brand <- renderUI({
    rv$logo_version
    logo <- NULL
    for (ext in c("svg", "png", "jpg", "jpeg")) {
      pth <- file.path("assets", paste0("logo.", ext))
      if (file.exists(pth)) { logo <- pth; break }
    }
    span(class = "rs-brand",
         if (!is.null(logo))
           tags$img(src = sprintf("assets/%s?v=%s", basename(logo),
                                  as.numeric(file.mtime(logo))), alt = "")
         else RS_MARK,
         "RStone")
  })

  # Send the appearance settings to the browser (CSS variables + classes).
  apply_appearance <- function(cfg) {
    cfg <- cfg %||% list()
    a <- lapply(setNames(names(APPEARANCE_DEFAULTS), names(APPEARANCE_DEFAULTS)),
                function(k) appearance_value(cfg, k))
    a$palette <- accent_palette(a$accent)
    session$sendCustomMessage("rstone_appearance", a)
  }
  shared$apply_appearance <- apply_appearance

  # ----- config & schema bootstrap -----
  # cfg: the current settings when the dialog is run again from Settings, so
  # clicking Start straight away keeps the same site, data file and schema.
  show_welcome <- function(cfg = NULL) {
    showModal(modalDialog(
      title = tags$span(class = "rs-welcome-title", RS_LOGO, "Welcome to RStone"),
      p(class = "rs-welcome-lead", "RStone records lithic attributes piece by piece and lets you analyse them as you go: data checks, charts, tests and reports, each with the R code that reproduces it.",
        if (file.exists(file.path("docs", "index.html")))
          tags$a(href = "rstone-docs/index.html", target = "_blank", rel = "noopener", "Read the user guide.")),
      p("Set up your project. You can change everything later in Settings."),
      if (!is.null(cfg)) p(class = "rs-setting-note",
        "Start replaces this computer's settings, including appearance and table layout. ",
        "Cancel leaves them as they are. Your data isn't touched."),
      textInput("setup_site", "Site / project name:",
                value = cfg$site_name %||% "",
                placeholder = "e.g. Ksar Akil, Fumane Cave..."),
      textInput("setup_analyst", "Analyst name (for audit log):",
                value = cfg$analyst %||% "",
                placeholder = "Your name"),
      textInput("setup_db", "Data file (CSV path):",
                value = cfg$database_file %||% file.path(DATA_DIR, "data.csv")),
      selectInput("setup_schema", "Variable schema (.cfg):",
                  choices = list_schemas(SCHEMAS_DIR) %||%
                              setNames(DEFAULT_SCHEMA, basename(DEFAULT_SCHEMA)),
                  selected = cfg$schema_file %||% DEFAULT_SCHEMA),
      tags$small(
        "Start with the generic ", code("default.cfg"),
        " and adapt it in the Schema tab, or upload your own. ",
        "Coming from E5, E4 or a spreadsheet? Start with your own ", code(".cfg"),
        " (upload it in Settings), then bring your records in with Settings \u2192 Bring in existing data."),
      div(class = "rs-welcome-example",
        p(strong("Just looking?"), " Open the example project: 60 made-up stone tools recorded with ",
          code("default.cfg"), " and 16 bags of counted chips and debris, so every part of the app has something to show. ",
          "It opens a copy, ", code("data/example-data.csv"), ", and doesn't touch your own data."),
        actionButton("setup_example", "Open the example project", icon = icon("box-open"))),
      footer = tagList(modalButton("Cancel"),
                       actionButton("setup_save", "Start", icon = icon("play"),
                                    class = "btn-primary")),
      easyClose = FALSE
    ))
  }

  # Problems found in a schema as it is loaded: errors in a dialog (they break
  # data entry), warnings (probable typos) as a notification.
  announce_schema_problems <- function(sch, sf, missing_from = NULL) {
    e <- sch$problems$errors; w <- sch$problems$warnings
    if (!length(e) && !length(w) && is.null(missing_from)) return(invisible())
    if (!length(e) && is.null(missing_from)) {
      notify_err(sprintf("Check the schema %s: %s", basename(sf), paste(w, collapse = " ")))
      return(invisible())
    }
    showModal(modalDialog(
      title = "Check the schema before recording",
      if (!is.null(missing_from))
        p(class = "rs-err-text", sprintf(paste0(
          "The schema file %s wasn't found, so %s is open instead. Records you save now ",
          "follow this schema. Put the file back, or pick the right one in Settings, Active schema."),
          missing_from, basename(sf))),
      if (length(e)) tagList(
        p(sprintf("%s has %s that will stop some questions from working:", basename(sf),
                  if (length(e) == 1) "a problem" else paste(length(e), "problems"))),
        tags$ul(lapply(e, function(x) tags$li(class = "rs-err-text", x)))),
      if (length(w)) tagList(p("Please also check:"), tags$ul(lapply(w, tags$li))),
      if (length(e)) p(class = "rs-setting-note",
                       "Fix them in the Schema tab: edit the text, then Validate and Apply & save."),
      footer = tagList(modalButton("OK"),
                       actionButton("btn_goto_schema", "Open the Schema tab", class = "rs-primary")),
      easyClose = TRUE, size = "l"))
  }
  observeEvent(input$btn_goto_schema, {
    removeModal()
    shinydashboard::updateTabItems(session, "tabs", "schema")
  })

  apply_config <- function(cfg, announce = TRUE) {
    rv$config <- cfg
    session$userData$audit_file <- audit_file_for(cfg$database_file)
    sf <- cfg$schema_file %||% DEFAULT_SCHEMA
    missing_from <- NULL
    if (!file.exists(sf)) { missing_from <- sf; sf <- DEFAULT_SCHEMA }
    sch <- tryCatch(build_schema(sf, SCHEMAS_DIR),
                    error = function(e) {
                      notify_err(paste("Schema:", e$message)); NULL
                    })
    if (is.null(sch)) return(invisible())
    if (announce || !is.null(missing_from)) announce_schema_problems(sch, sf, missing_from)
    # Tag written into each record's SCHEMAVERSION column; a resolved copy of
    # the schema is kept in schemas/history/ for every tag ever used.
    sch$version_tag <- archive_schema(sch, sf) %||% schema_version_tag(sch)
    sch$schema_file <- sf
    rv$schema <- sch
    cfg$schema_file <- sf
    rv$config <- cfg
    db_path <- cfg$database_file %||% sch$suggested_db
    loaded <- load_data_for(db_path, c("DATEOFDATAENTRY", sch$fields))
    rv$data <- loaded
    shared$file_sig <- data_file_signature(db_path)
    if (!is.null(attr(loaded, "load_error"))) {
      msg <- sprintf("Could not read the data file %s: %s.", db_path, attr(loaded, "load_error"))
      log_warn(msg)
      showModal(modalDialog(
        title = "The data file can't be read",
        p(class = "rs-err-text", msg),
        p("RStone won't write to the file until it can be read, so nothing in it is lost. ",
          "After fixing it, reload this page."),
        footer = modalButton("OK"), easyClose = TRUE))
    }
    rv$fill <- NULL
    rv$entries <- list()
    rv$step <- 1L
    rv$confirmed <- character()
    rv$setup_done <- TRUE
    set_schema_text(session, paste(readLines(sf, warn = FALSE), collapse = "\n"))
    apply_appearance(cfg)
    log_info(sprintf("Loaded schema '%s' (%d fields), data file '%s' (%d rows)",
                     sf, length(sch$fields),
                     db_path, nrow(loaded)))
  }

  shared$reload_schema <- function(announce = TRUE) {
    cfg <- isolate(rv$config)
    apply_config(cfg, announce)
  }
  shared$reload_schema_with <- function(cfg) apply_config(cfg)

  observeEvent(input$setup_save, {
    site <- trimws(input$setup_site %||% "")
    if (!nzchar(site)) site <- "MyProject"
    cfg <- list(
      site_name     = site,
      analyst       = trimws(input$setup_analyst %||% ""),
      schema_file   = input$setup_schema %||% DEFAULT_SCHEMA,
      database_file = trimws(input$setup_db %||% "")
    )
    if (!nzchar(cfg$database_file)) cfg$database_file <- file.path(DATA_DIR, paste0(site, ".csv"))
    save_config(cfg, CONFIG_FILE)
    apply_config(cfg)
    removeModal()
    notify_ok(paste("Welcome,", site, "ready."))
  })

  # The example project: a copy of examples/example-data.csv, opened with
  # default.cfg. An existing copy is reopened as it is, so changes made while
  # trying the app are kept. Delete data/example-data.csv (and the folder
  # data/example-counts) to start it afresh.
  observeEvent(input$setup_example, {
    src  <- file.path("examples", "example-data.csv")
    dest <- EXAMPLE_DATA_FILE
    if (!file.exists(dest)) {
      if (!file.exists(src)) {
        notify_err("The example data file examples/example-data.csv is missing. Download RStone again to get it.")
        return()
      }
      if (!isTRUE(file.copy(src, dest))) { notify_err(paste("Could not copy the example data to", dest)); return() }
    }
    # Its bag counts: a copy of examples/example-counts, kept the same way.
    cdest <- EXAMPLE_COUNTS_FILE
    if (!file.exists(cdest) && dir.exists(EXAMPLE_COUNTS_SRC)) {
      dir.create(dirname(cdest), recursive = TRUE, showWarnings = FALSE)
      file.copy(file.path(EXAMPLE_COUNTS_SRC, "setup"), dirname(cdest), recursive = TRUE)
      file.copy(file.path(EXAMPLE_COUNTS_SRC, basename(cdest)), cdest)
    }
    cfg <- list(site_name = "Example site", analyst = trimws(input$setup_analyst %||% ""),
                schema_file = DEFAULT_SCHEMA, database_file = dest,
                counts = file.exists(cdest), counts_file = cdest)
    save_config(cfg, CONFIG_FILE)
    apply_config(cfg)
    removeModal()
    notify_ok(paste("The example project is open: Explore & check has charts and a data quality check to look at.",
                    "To start your own project, use Settings, Run welcome setup."))
  })

  # The settings are replaced only when the user clicks Start (setup_save
  # writes a fresh config); Cancel leaves everything as it was.
  observeEvent(input$btn_reset_config, show_welcome(isolate(rv$config)))
  observeEvent(input$btn_open_welcome, show_welcome(isolate(rv$config)))

  session$onFlushed(function() {
    setup_wizard_server(input, output, session, rv, shared)
    setup_view_server(input, output, session, rv, shared)
    setup_counts_server(input, output, session, rv, shared)
    setup_reports_server(input, output, session, rv, shared)
    setup_builder_server(input, output, session, rv, shared)
    setup_schema_server(input, output, session, rv, shared)
    setup_meta_server(input, output, session, rv, shared)
    cfg <- load_config(CONFIG_FILE)
    if (is.null(cfg)) show_welcome() else apply_config(cfg)
  }, once = TRUE)
}

shinyApp(ui, server)
