# modules/server_meta.R - settings, export, git

setup_meta_server <- function(input, output, session, rv, shared) {
  notify_ok  <- function(msg) {
    rv$notif_ok <- msg; shinyjs::show("notif_ok")
    shinyjs::delay(2500, shinyjs::hide("notif_ok"))
  }
  notify_err <- function(msg) {
    rv$notif_err <- msg; shinyjs::show("notif_err")
    shinyjs::delay(4500, shinyjs::hide("notif_err"))
    log_warn(msg)
  }

  # ===== Settings =====
  observe({
    cfg <- rv$config; if (is.null(cfg)) return()
    updateTextInput(session, "set_site",    value = cfg$site_name     %||% "")
    updateTextInput(session, "set_analyst", value = cfg$analyst       %||% "")
    updateTextInput(session, "set_db_file", value = cfg$database_file %||% "")
    av <- function(k) appearance_value(cfg, k)
    updateRadioButtons(session, "set_theme",      selected = av("theme"))
    updateRadioButtons(session, "set_text_size",  selected = av("text_size"))
    updateRadioButtons(session, "set_density",    selected = av("density"))
    updateCheckboxInput(session, "set_touch",     value = isTRUE(av("touch")))
    updateCheckboxInput(session, "set_key_hints", value = isTRUE(av("key_hints")))
    updateRadioButtons(session, "set_menu_style", selected = av("menu_style"))
    updateRadioButtons(session, "set_id_mode",    selected = av("id_mode"))
    updateRadioButtons(session, "set_carry_mode", selected = av("carry_mode"))
    updateRadioButtons(session, "set_enter_mode", selected = av("enter_mode"))
    updateRadioButtons(session, "set_feedback",   selected = av("feedback"))
    updateCheckboxInput(session, "set_update_check", value = isTRUE(av("update_check")))
    updateCheckboxInput(session, "set_counts_on", value = isTRUE(cfg$counts))
    updateTextInput(session, "set_counts_file", value = cfg$counts_file %||% COUNTS_DEFAULT_FILE)
    schemas <- list_schemas(SCHEMAS_DIR)
    if (!length(schemas)) schemas <- setNames(DEFAULT_SCHEMA, basename(DEFAULT_SCHEMA))
    updateSelectInput(session, "set_schema_file",
                      choices = schemas,
                      selected = cfg$schema_file %||% DEFAULT_SCHEMA)
  })

  # Save one preference to config.json (only if it changed) and re-apply the
  # look. Every appearance / data-entry option goes through here.
  set_pref <- function(key, value) {
    cfg <- rv$config %||% list()
    if (identical(appearance_value(cfg, key), value)) return(invisible(FALSE))
    cfg[[key]] <- value
    save_config(cfg, CONFIG_FILE)
    rv$config <- cfg
    shared$apply_appearance(cfg)
    invisible(TRUE)
  }
  pref_observer <- function(input_id, key, cast = identity, allowed = NULL) {
    observeEvent(input[[input_id]], {
      v <- cast(input[[input_id]])
      if (!is.null(allowed) && !(v %in% allowed)) return()
      set_pref(key, v)
    }, ignoreInit = TRUE)
  }
  pref_observer("set_theme",      "theme",      allowed = c("light", "dark"))
  pref_observer("set_text_size",  "text_size",  allowed = c("s", "m", "l", "xl"))
  pref_observer("set_density",    "density",    allowed = c("roomy", "compact"))
  pref_observer("set_touch",      "touch",      cast = isTRUE)
  pref_observer("set_key_hints",  "key_hints",  cast = isTRUE)
  pref_observer("set_menu_style", "menu_style", allowed = c("buttons", "auto", "dropdown"))
  pref_observer("set_id_mode",    "id_mode",    allowed = c("manual", "increment"))
  pref_observer("set_carry_mode", "carry_mode", allowed = c("ask", "accept"))
  pref_observer("set_enter_mode", "enter_mode", allowed = c("first", "choose"))
  pref_observer("set_feedback",   "feedback",   allowed = c("flash", "sound", "off"))
  pref_observer("set_update_check", "update_check", cast = isTRUE)
  observeEvent(input$set_accent, {
    v <- toupper(as.character(input$set_accent)[1])
    if (!.hex_ok(v)) return()
    set_pref("accent", v)
  }, ignoreInit = TRUE)

  # ----- Bag counts -----
  observeEvent(input$set_counts_on, {
    cfg <- rv$config; if (is.null(cfg)) return()
    on <- isTRUE(input$set_counts_on)
    if (identical(isTRUE(cfg$counts), on)) return()
    cfg$counts <- on
    if (is.null(cfg$counts_file)) cfg$counts_file <- COUNTS_DEFAULT_FILE
    save_config(cfg, CONFIG_FILE)
    rv$config <- cfg
    if (on) notify_ok(sprintf("Bag counts is in the menu now, under View records. The counts go to %s.", cfg$counts_file))
    else notify_ok("Bag counts is hidden. Its file and setup are kept as they are.")
  }, ignoreInit = TRUE)
  observeEvent(input$btn_counts_file, {
    cfg <- rv$config; if (is.null(cfg)) return()
    f <- gsub("\\\\", "/", trimws(input$set_counts_file %||% ""))
    if (!nzchar(f)) { notify_err("Enter the counts file, for example counts/bags.csv."); return() }
    if (!grepl("\\.csv$", f, ignore.case = TRUE)) f <- paste0(f, ".csv")
    if (identical(normalizePath(f, mustWork = FALSE), normalizePath(cfg$database_file %||% "", mustWork = FALSE))) {
      notify_err("That's the records file. The counts need a file of their own, for example counts/bags.csv."); return() }
    cfg$counts_file <- f
    save_config(cfg, CONFIG_FILE)
    rv$config <- cfg
    updateTextInput(session, "set_counts_file", value = f)
    notify_ok(sprintf("Bag counts now uses %s, with its setup in %s.", f, counts_setup_dir(f)))
  })

  # ----- project logo -----
  logo_files <- function() {
    if (!dir.exists("assets")) return(character(0))
    list.files("assets", pattern = "^logo\\.(svg|png|jpe?g)$", full.names = TRUE, ignore.case = TRUE)
  }
  output$logo_preview <- renderUI({
    rv$logo_version
    f <- logo_files()
    if (!length(f)) return(p(class = "rs-setting-note", "No logo yet - the RStone mark is shown."))
    div(style = "margin-bottom:8px;",
        tags$img(class = "rs-logo-preview",
                 src = sprintf("assets/%s?v=%s", basename(f[1]), as.numeric(file.mtime(f[1]))),
                 alt = "Current logo"))
  })
  observeEvent(input$upload_logo, {
    up <- input$upload_logo; if (is.null(up)) return()
    ext <- tolower(tools::file_ext(up$name))
    if (!ext %in% c("png", "jpg", "jpeg", "svg")) {
      notify_err("Use a PNG, JPG or SVG image for the logo."); return()
    }
    if (!dir.exists("assets")) dir.create("assets")
    old <- logo_files()
    dest <- file.path("assets", paste0("logo.", ext))
    ok <- isTRUE(file.copy(up$datapath, dest, overwrite = TRUE))
    if (!ok) { notify_err("Could not save the logo into the assets folder."); return() }
    for (f in setdiff(old, dest)) try(file.remove(f), silent = TRUE)
    rv$logo_version <- (rv$logo_version %||% 0) + 1
    notify_ok("Logo updated.")
  })
  observeEvent(input$btn_remove_logo, {
    f <- logo_files()
    if (!length(f)) { notify_err("There's no logo to remove."); return() }
    for (x in f) try(file.remove(x), silent = TRUE)
    rv$logo_version <- (rv$logo_version %||% 0) + 1
    notify_ok("Logo removed.")
  })

  # ----- audit log table (Settings) -----
  output$audit_table <- DT::renderDT({
    rv$data; rv$save_status          # refresh after every change
    a <- read_audit(300)
    if (!nrow(a)) return(DT::datatable(data.frame(Message = "No activity recorded yet."),
                                       rownames = FALSE, options = list(dom = "t")))
    a <- a[rev(seq_len(nrow(a))), intersect(c("ts", "action", "id", "user", "note"), names(a)), drop = FALSE]
    names(a) <- c(ts = "When", action = "Action", id = "Record", user = "Analyst", note = "Details")[names(a)]
    if ("Details" %in% names(a))
      a$Details <- ifelse(nchar(a$Details) > 90, paste0(substr(a$Details, 1, 90), "\u2026"), a$Details)
    DT::datatable(a, rownames = FALSE, selection = "none",
                  options = list(pageLength = 8, dom = "tp", scrollX = TRUE,
                                 columnDefs = list(list(targets = 2, className = "rs-mono"))))
  })

  observeEvent(input$btn_save_settings, {
    tryCatch({
      cfg <- rv$config %||% list()
      cfg$site_name     <- trimws(input$set_site    %||% "RStone")
      cfg$analyst       <- trimws(input$set_analyst %||% "")
      db <- trimws(input$set_db_file %||% "")
      if (!nzchar(db)) { notify_err("Enter the path of the data file, for example data/data.csv."); return() }
      cfg$database_file <- db
      save_config(cfg, CONFIG_FILE)
      rv$config <- cfg
      sch <- rv$schema
      if (!is.null(sch))
        rv$data <- load_data_for(cfg$database_file, c("DATEOFDATAENTRY", sch$fields))
      notify_ok("Settings saved.")
    }, error = function(e) notify_err(paste("Error:", e$message)))
  })

  observeEvent(input$btn_load_schema, {
    sf <- input$set_schema_file
    if (is.null(sf) || !file.exists(sf)) { notify_err("Schema file not found."); return() }
    cfg <- rv$config %||% list(); cfg$schema_file <- sf
    save_config(cfg, CONFIG_FILE)
    rv$config <- cfg
    shared$reload_schema()
    notify_ok(paste("Loaded schema:", basename(sf)))
  })

  observeEvent(input$upload_schema, {
    f <- input$upload_schema; if (is.null(f)) return()
    # Never overwrite an existing schema (it may be the one in use).
    dest <- file.path(SCHEMAS_DIR, f$name); k <- 1
    while (file.exists(dest)) {
      k <- k + 1
      dest <- file.path(SCHEMAS_DIR, sprintf("%s_%d.%s", tools::file_path_sans_ext(f$name), k,
                                             tools::file_ext(f$name)))
    }
    file.copy(f$datapath, dest)
    sch <- tryCatch(build_schema(dest, SCHEMAS_DIR),
                    error = function(e) { notify_err(paste("That file isn't a valid schema:", conditionMessage(e))); NULL })
    if (is.null(sch)) { file.remove(dest); return() }
    updateSelectInput(session, "set_schema_file",
                      choices = list_schemas(SCHEMAS_DIR), selected = dest)
    np <- length(sch$problems$errors) + length(sch$problems$warnings)
    if (np) notify_err(sprintf(paste0("Uploaded as %s, but RStone found %d thing%s to check (a menu file ",
                                      "that isn't in schemas/ yet, for example). They are listed when you ",
                                      "choose Load selected schema."), basename(dest), np, if (np == 1) "" else "s"))
    else notify_ok(sprintf("Uploaded as %s. Choose Load selected schema to use it.", basename(dest)))
  })

  # ----- XLSForm (ODK / KoboToolbox) import -----
  xls_state <- reactiveValues(path = NULL)
  observeEvent(input$upload_xlsform, {
    f <- input$upload_xlsform; if (is.null(f)) return()
    res <- tryCatch(xlsform_to_cfg(f$datapath, source_name = f$name),
                    error = function(e) { notify_err(paste("XLSForm import:", conditionMessage(e))); NULL })
    if (is.null(res)) return()
    path <- save_imported_schema(res, SCHEMAS_DIR)
    sch <- tryCatch(build_schema(path, SCHEMAS_DIR), error = function(e) e)
    if (inherits(sch, "error")) {
      notify_err(paste("The converted schema has a problem:", conditionMessage(sch)))
      return()
    }
    xls_state$path <- path
    updateSelectInput(session, "set_schema_file", choices = list_schemas(SCHEMAS_DIR), selected = path)
    showModal(modalDialog(
      title = sprintf("Imported %s", f$name),
      p(sprintf("%s Saved as %s. Read these notes before recording:",
                res$report[1], basename(path))),
      tags$ul(class = "rs-import-notes", lapply(res$report[-1], tags$li)),
      p(class = "rs-setting-note",
        "You can fine-tune the schema in the Schema tab afterwards. Your current schema and data are unchanged."),
      footer = tagList(modalButton("Not now"),
                       actionButton("btn_use_imported", "Use this schema", class = "rs-primary",
                                    icon = icon("check"))),
      size = "l", easyClose = TRUE))
  })
  # ----- Bring in existing data (E5, E4, spreadsheets) -----
  imp <- reactiveValues(out = NULL, name = NULL)
  observeEvent(input$import_data_file, {
    f <- input$import_data_file; sch <- rv$schema
    if (is.null(f) || is.null(sch)) return()
    df <- tryCatch(read_import_file(f$datapath, f$name, table = sch$site_name),
                   error = function(e) { notify_err(paste("Can't read the file:", conditionMessage(e))); NULL })
    if (is.null(df)) return()
    if (!nrow(df)) { notify_err("The file has no records."); return() }
    m <- match_import(sch, df)
    if (!length(m$map)) {
      notify_err(paste("None of the file's columns match a question of the active schema.",
                       "Load the schema that goes with this data first (Settings > Schema file)."))
      return()
    }
    out <- build_import(sch, df, m)
    probs <- import_problems(sch, out)
    imp$out <- out; imp$name <- f$name
    some <- function(x, k = 12) paste(c(utils::head(x, k), if (length(x) > k) sprintf("and %d more", length(x) - k)), collapse = ", ")
    showModal(modalDialog(
      title = tags$span(icon("file-import"), sprintf(" Bring in %s", f$name)),
      div(class = "rs-banner",
          sprintf("%d records read (%s). %d of the schema's %d questions have a column in the file.",
                  nrow(out), attr(df, "source") %||% "file", length(m$map), length(sch$fields))),
      if (length(m$unmatched))
        p(strong("Columns that aren't questions in the schema, left out: "), paste0(some(m$unmatched), ". "),
          span(class = "rs-setting-note", "To keep them, add them as questions in the Schema tab first, then bring the file in again.")),
      if (length(m$missing))
        p(strong("Questions with no column, left empty: "), paste0(some(m$missing), ".")),
      if (nrow(probs)) tagList(
        p(strong("To look at: "), "these records go in as they are, and Explore & check \u2192 Data quality lists them afterwards, so you can fix them there."),
        tags$table(class = "table table-condensed rs-import-problems",
          tags$thead(tags$tr(lapply(c("Question", "Problem", "Records", "For example"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(probs)), function(i) tags$tr(
            tags$td(probs$Question[i]), tags$td(probs$Problem[i]), tags$td(probs$Records[i]), tags$td(probs$Examples[i]))))))
      else p(strong("No problems found"), " in IDs, menu answers or numbers."),
      textInput("import_target", "New data file:", value = import_target_path(f$name), width = "100%"),
      p(class = "rs-setting-note", "Your current data file isn't changed. After the import RStone switches to the new file; ",
        "to go back, change the data file in Settings."),
      footer = tagList(modalButton("Cancel"),
                       actionButton("btn_import_go", sprintf("Bring in %d records", nrow(out)),
                                    class = "rs-primary", icon = icon("file-import"))),
      size = "l", easyClose = FALSE))
  })
  observeEvent(input$btn_import_go, {
    out <- imp$out; if (is.null(out)) return()
    path <- trimws(input$import_target %||% "")
    if (!nzchar(path)) { notify_err("Give the new data file a name."); return() }
    if (!grepl("\\.csv$", path, ignore.case = TRUE)) path <- paste0(path, ".csv")
    ok <- tryCatch({ write_import(out, path); TRUE },
                   error = function(e) { notify_err(paste("Not imported:", conditionMessage(e))); FALSE })
    if (!ok) return()
    removeModal()
    cfg <- rv$config; cfg$database_file <- path
    save_config(cfg, CONFIG_FILE)
    shared$reload_schema_with(cfg)
    audit("import", "", rv$config$analyst %||% "", note = sprintf("%d records from %s", nrow(out), imp$name))
    notify_ok(sprintf("Brought in %d records. RStone now uses %s.", nrow(out), path))
    imp$out <- NULL
  })

  observeEvent(input$btn_use_imported, {
    path <- xls_state$path; if (is.null(path)) return()
    removeModal()
    cfg <- rv$config
    sch <- build_schema(path, SCHEMAS_DIR)
    cfg$schema_file <- path
    cfg$database_file <- sch$suggested_db
    save_config(cfg, CONFIG_FILE)
    shared$reload_schema_with(cfg)
    notify_ok(sprintf("Now using %s. New records go to %s.", basename(path), sch$suggested_db))
  })

  # ===== Export =====
  output$dl_csv <- downloadHandler(
    filename = function() sprintf("%s_%s.csv",
                                  rv$config$site_name %||% "RStone",
                                  format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(f) readr::write_csv(rv$data, f, na = "")
  )
  output$dl_json <- downloadHandler(
    filename = function() sprintf("%s_%s.json",
                                  rv$config$site_name %||% "RStone",
                                  format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(f) jsonlite::write_json(rv$data, f, pretty = TRUE,
                                                na = "null", dataframe = "rows")
  )
  output$dl_codebook <- downloadHandler(
    filename = function() sprintf("%s_codebook_%s.html",
                                  .slug(rv$config$site_name %||% "rstone"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      sch <- rv$schema
      html <- codebook_html(sch, rv$data, site = rv$config$site_name,
                            data_file = rv$config$database_file %||% sch$suggested_db)
      writeLines(enc2utf8(html), file, useBytes = TRUE)
    })
  output$dl_datapackage <- downloadHandler(
    filename = function() sprintf("%s_datapackage_%s.zip",
                                  .slug(rv$config$site_name %||% "rstone"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      sch <- rv$schema
      tryCatch(
        write_data_package(file, sch, rv$data, site = rv$config$site_name,
                           data_file = rv$config$database_file %||% sch$suggested_db,
                           schema_file = sch$schema_file),
        error = function(e) { notify_err(paste("Data package:", conditionMessage(e))); stop(e) })
    })

  output$dl_audit <- downloadHandler(
    filename = function() sprintf("%s_audit_%s.log",
                                  rv$config$site_name %||% "RStone",
                                  format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(f) {
      if (file.exists(audit_file())) file.copy(audit_file(), f, overwrite = TRUE)
      else writeLines("", f)
    }
  )

  output$db_path_disp <- renderText({
    p <- rv$config$database_file %||% "-"
    json <- sub("\\.csv$", ".json", p, ignore.case = TRUE)
    paste0("CSV : ", p, "\nJSON: ", json,
           "\nBackups: backups/  (rolling, last 50) + backups/daily/ (one per day)",
           "\nAudit log: ", audit_file(),
           if (isTRUE(rv$config$counts)) {
             cf <- rv$config$counts_file %||% COUNTS_DEFAULT_FILE
             paste0("\nBag counts: ", cf, "\nIts setup: ", counts_setup_dir(cf), "/")
           })
  })

  # ===== Git =====
  # Run git with each argument quoted (paths and the commit message can
  # contain spaces). Returns the output, with attr "failed" when git failed.
  run_git <- function(...) {
    if (Sys.which("git") == "") return(structure("git not found - install git.", failed = TRUE))
    res <- tryCatch(suppressWarnings(system2("git", shQuote(c(...)), stdout = TRUE, stderr = TRUE)),
                    error = function(e) structure(e$message, status = 1L))
    out <- paste(res, collapse = "\n")
    st <- attr(res, "status")
    if (!is.null(st) && st != 0) attr(out, "failed") <- TRUE
    out
  }
  git_failed <- function(x) isTRUE(attr(x, "failed"))
  `%|e|%` <- function(a, b) if (nzchar(a)) a else b
  # A plain-language reason for the commonest failures, or "" if none applies.
  git_hint <- function(log) {
    if (grepl("git not found", log, fixed = TRUE))
      return("Git isn't installed on this computer, or R can't find it. Install Git and restart RStudio.")
    if (grepl("not a git repository", log, ignore.case = TRUE))
      return("This folder isn't a Git repository yet. DISTRIBUTION.md, in the RStone folder, explains how to set one up.")
    if (grepl("No configured push destination|does not appear to be a git repository|no upstream", log, ignore.case = TRUE))
      return("The repository isn't connected to GitHub yet. DISTRIBUTION.md, in the RStone folder, explains how.")
    if (grepl("index.lock", log, fixed = TRUE))
      return("Another Git command was running at the same time. Try again in a moment.")
    if (grepl("Authentication failed|could not read Username|returned error: 403", log, ignore.case = TRUE))
      return("GitHub refused the login: your token may have expired. Run gitcreds::gitcreds_set() with a new one.")
    if (grepl("rejected|fetch first|non-fast-forward", log, ignore.case = TRUE))
      return("GitHub has changes this computer doesn't have yet. Click Pull first, then Commit & push again.")
    ""
  }

  # A branch that has never been pushed has no upstream, and a plain
  # `git push` refuses; push it to the remote and remember it (-u).
  push_args <- function() {
    if (!git_failed(run_git("rev-parse", "--abbrev-ref", "--symbolic-full-name", "@{u}"))) return("push")
    r <- run_git("remote"); r <- trimws(strsplit(r, "\n", fixed = TRUE)[[1]]); r <- r[nzchar(r)]
    if (!length(r)) return("push")
    c("push", "-u", if ("origin" %in% r) "origin" else r[1], "HEAD")
  }

  observeEvent(input$git_push, {
    tryCatch({
      p <- rv$config$database_file %||% "."
      msg <- sprintf("data: %d records - %s by %s",
                     nrow(rv$data), format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                     rv$config$analyst %||% "unknown")
      json_p <- sub("\\.csv$", ".json", p, ignore.case = TRUE)
      steps <- list()     # the data file doesn't exist until the first record is saved
      if (file.exists(p)) steps <- c(steps, list(run_git("add", p)))
      if (file.exists(json_p)) steps <- c(steps, list(run_git("add", json_p)))
      if (file.exists(audit_file())) steps <- c(steps, list(run_git("add", audit_file())))
      # Schemas travel with the data: the CFG files, option lists, figures and
      # the archived versions in schemas/history/ give the codes their meaning.
      if (dir.exists(SCHEMAS_DIR)) steps <- c(steps, list(run_git("add", SCHEMAS_DIR)))
      # Bag counts, when they're used: the counts file and its setup.
      if (isTRUE(rv$config$counts)) {
        cf <- rv$config$counts_file %||% COUNTS_DEFAULT_FILE
        if (file.exists(cf)) steps <- c(steps, list(run_git("add", cf)))
        if (dir.exists(counts_setup_dir(cf))) steps <- c(steps, list(run_git("add", counts_setup_dir(cf))))
      }
      commit <- run_git("commit", "-m", msg)
      nothing <- grepl("nothing to commit|nothing added to commit|no changes added", commit)
      push <- if (git_failed(commit) && !nothing) structure("(not pushed: the commit failed)", failed = TRUE)
              else do.call(run_git, as.list(push_args()))
      rv$git_log <- paste(c(unlist(steps), commit, push), collapse = "\n---\n")
      bad <- Filter(git_failed, c(steps, list(if (!nothing) commit), list(push)))
      if (length(bad)) notify_err(paste("Git: not pushed.", git_hint(rv$git_log) %|e|% "The details are under the buttons."))
      else if (nothing) notify_ok("Nothing new to commit; pushed anything not yet pushed.")
      else notify_ok("Committed and pushed.")
    }, error = function(e) notify_err(paste("Git:", e$message)))
  })
  observeEvent(input$git_pull, {
    tryCatch({
      out <- run_git("pull")
      rv$git_log <- out
      if (git_failed(out)) { notify_err(paste("Git: pull failed.", git_hint(out) %|e|% "The details are under the buttons.")); return() }
      shared$reload_schema()     # the pull may bring schema changes as well as data
      if (is.function(shared$reload_counts)) shared$reload_counts()
      notify_ok("Pulled and refreshed.")
    }, error = function(e) notify_err(paste("Git:", e$message)))
  })

  output$git_log <- renderText(rv$git_log)
}
