# modules/server_reports.R
# Explore & check: Overview, Build your own and Data quality. Every chart,
# table and test comes from the code in modules/analysis_code.R, which is also
# what the R scripts and the Quarto report contain.

setup_reports_server <- function(input, output, session, rv, shared) {
  notify_ok  <- shared$notify_ok  %||% function(m) NULL
  notify_err <- shared$notify_err %||% function(m) NULL

  # Single-colour charts use the project's highlight colour (Settings >
  # Appearance); groups use the fixed palette in analysis_helpers.R.
  chart_col <- function() accent_palette(appearance_value(rv$config %||% list(), "accent"))$text

  # ---------- field type helpers ----------
  cat_fields <- reactive({
    sch <- rv$schema; if (is.null(sch)) return(character(0))
    sch$fields[vapply(sch$fields, function(f)
      toupper(sch$TYPES[[f]] %||% "TEXT") %in% c("MENU","TEXT"), logical(1))]
  })
  num_fields <- reactive({
    sch <- rv$schema; if (is.null(sch)) return(character(0))
    sch$fields[vapply(sch$fields, function(f)
      toupper(sch$TYPES[[f]] %||% "TEXT") %in% c("NUMERIC","INSTRUMENT"), logical(1))]
  })
  pretty_choices <- function(fields) {
    sch <- rv$schema
    setNames(fields, vapply(fields, function(f)
      prompt_label(sch$PROMPTS[[f]] %||% f), character(1)))
  }

  # ---------- the filter, shared by every tab ----------
  output$report_filters_ui <- renderUI({
    if (is.null(rv$schema)) return(NULL)
    filter_ui_block("rpt", label = "Filter records (applies to Overview, Build your own and the reports):")
  })
  rpt_filter <- setup_dynamic_filter(
    "rpt", input, output, session,
    data_r   = reactive(rv$data),
    schema_r = reactive(rv$schema)
  )
  rpt_df              <- rpt_filter$filtered
  active_filter_descr <- rpt_filter$descr
  active_filter_conds <- rpt_filter$conds
  output$bb_filter_status <- renderUI(filter_status_div(active_filter_descr(), nrow(rpt_df()), nrow(rv$data)))

  # The filter in words, for captions: "Artifact class is Blade or Bladelet".
  filter_text <- reactive({
    vapply(active_filter_descr(), function(p)
      sprintf("%s is %s", p$label, paste(p$values, collapse = " or ")), character(1))
  })

  spec_for <- function(type, x = "", y = "", g = "", facet = "", flip = FALSE, fields = character()) {
    chart_spec(rv$schema, type, x, y, g, facet, flip, accent = chart_col(),
               conds = active_filter_conds(), filter_text = filter_text(), fields = fields)
  }
  run_on_data <- function(spec) {
    df <- rv$data
    if (is.null(df) || !nrow(df))
      return(list(plot = message_plot("No records yet."), table = NULL, test = NA_character_, n = 0, error = "No records yet."))
    run_chart(spec, df)
  }
  export_meta <- function() {
    sch <- rv$schema; cfg <- rv$config %||% list()
    list(version = RSTONE_VERSION, site = cfg$site_name %||% "", analyst = cfg$analyst %||% "",
         data_file = cfg$database_file %||% "data/data.csv",
         schema = paste(basename(cfg$schema_file %||% "schema.cfg"),
                        sch$version_tag %||% schema_version_tag(sch)),
         n_records = nrow(rv$data %||% data.frame()), filter = filter_text())
  }
  shared$export_meta <- export_meta
  shared$chart_accent <- chart_col
  file_slug <- function(x) {
    x <- tolower(gsub("[^A-Za-z0-9]+", "_", x)); x <- gsub("^_|_$", "", x)
    if (nzchar(x)) substr(x, 1, 60) else "chart"
  }
  save_chart <- function(p, file, fmt) {
    if (fmt == "pdf") {
      dev <- if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"
      ggplot2::ggsave(file, p, device = dev, width = 8, height = 5)
    } else ggplot2::ggsave(file, p, device = "png", width = 8, height = 5, dpi = 300, bg = "white")
  }
  write_utf8 <- function(lines, file) writeLines(enc2utf8(lines), file, useBytes = TRUE)

  # ===== OVERVIEW =====
  ov_all_menu <- reactive({
    sch <- rv$schema; if (is.null(sch)) return(character(0))
    sch$fields[vapply(sch$fields, function(f)
      toupper(sch$TYPES[[f]] %||% "TEXT") == "MENU", logical(1))]
  })
  ov_all_num <- num_fields
  # What is shown: the user's picks, or a sensible default when empty.
  ov_bar_fields <- reactive({
    all <- ov_all_menu()
    sel <- intersect(input$ov_bar_fields, all)
    if (!length(sel)) head(all, 6) else sel
  })
  ov_meas_fields <- reactive({
    all <- ov_all_num()
    sel <- intersect(input$ov_meas_fields, all)
    if (!length(sel)) all else sel
  })

  output$ov_choice_summary <- renderText({
    nb <- length(ov_bar_fields()); nm <- length(ov_meas_fields())
    sprintf("%d question%s as bar charts, %d measurement%s", nb, if (nb == 1) "" else "s", nm, if (nm == 1) "" else "s")
  })
  output$ov_controls_ui <- renderUI({
    sch <- rv$schema
    if (is.null(sch)) return(tags$em("Load a schema to configure the overview."))
    menu <- ov_all_menu(); num <- ov_all_num()
    lbl <- function(f) prompt_label(sch$PROMPTS[[f]] %||% f)
    menu_choices <- setNames(menu, vapply(menu, lbl, character(1)))
    num_choices  <- setNames(num,  vapply(num,  lbl, character(1)))
    cfg <- isolate(rv$config %||% list())
    bar_sel  <- intersect(cfg$overview_bar_fields  %||% head(menu, 6), menu)
    if (!length(bar_sel))  bar_sel  <- head(menu, 6)
    meas_sel <- intersect(cfg$overview_meas_fields %||% num, num)
    if (!length(meas_sel)) meas_sel <- num
    fluidRow(
      column(6, shinyWidgets::pickerInput(
        "ov_bar_fields", "Questions shown as bar charts:",
        choices = menu_choices, selected = bar_sel, multiple = TRUE,
        options = shinyWidgets::pickerOptions(
          actionsBox = TRUE, liveSearch = TRUE, selectedTextFormat = "count > 2"))),
      column(6, shinyWidgets::pickerInput(
        "ov_meas_fields", "Measurements shown and summarised:",
        choices = num_choices, selected = meas_sel, multiple = TRUE,
        options = shinyWidgets::pickerOptions(
          actionsBox = TRUE, liveSearch = TRUE, selectedTextFormat = "count > 2")))
    )
  })

  # Remember the choices for this project (config.json).
  observeEvent(input$ov_bar_fields, {
    cfg <- rv$config %||% list(); cfg$overview_bar_fields <- input$ov_bar_fields
    rv$config <- cfg; save_config(cfg, CONFIG_FILE)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(input$ov_meas_fields, {
    cfg <- rv$config %||% list(); cfg$overview_meas_fields <- input$ov_meas_fields
    rv$config <- cfg; save_config(cfg, CONFIG_FILE)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  ov_bar_specs <- reactive({
    if (is.null(rv$schema)) return(list())
    lapply(ov_bar_fields(), function(f) spec_for("bar", x = f))
  })
  ov_meas_spec <- reactive({
    if (is.null(rv$schema) || !length(ov_meas_fields())) return(NULL)
    spec_for("measures", fields = ov_meas_fields())
  })
  ov_meas_result <- reactive({ s <- ov_meas_spec(); if (is.null(s)) NULL else run_on_data(s) })

  output$report_plots_ui <- renderUI({
    sch <- rv$schema; if (is.null(sch)) return(NULL)
    plot_fields <- ov_bar_fields()
    fr <- list()
    if (length(plot_fields)) for (i in seq(1, length(plot_fields), by = 2)) {
      pair <- plot_fields[i:min(i + 1, length(plot_fields))]
      fr[[length(fr) + 1]] <- do.call(fluidRow, lapply(pair, function(f)
        column(6, box(width = 12, status = "info", plotOutput(paste0("plt_", f), height = "300px")))))
    }
    if (length(ov_meas_fields()))
      fr[[length(fr) + 1]] <- fluidRow(column(12,
        box(width = 12, status = "success", plotOutput("plt_meas", height = "auto"))))
    do.call(tagList, fr)
  })

  observe({
    sch <- rv$schema; if (is.null(sch)) return()
    for (f in ov_bar_fields()) local({
      ff <- f
      output[[paste0("plt_", ff)]] <- renderPlot({ draw_plot(run_on_data(spec_for("bar", x = ff))$plot) })
    })
  })
  output$plt_meas <- renderPlot({ r <- ov_meas_result(); if (!is.null(r)) draw_plot(r$plot) },
                              height = function() 120 + 220 * ceiling(max(length(ov_meas_fields()), 1) / 3))

  stats_data <- reactive({ r <- ov_meas_result(); if (is.null(r)) NULL else r$table })
  output$tbl_stats <- renderTable({ stats_data() },
                                   striped = TRUE, hover = TRUE, bordered = FALSE, digits = 2, na = "")

  output$dl_stats_csv <- downloadHandler(
    filename = function() sprintf("measurements_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      d <- stats_data(); if (is.null(d)) d <- data.frame(message = "No measurements")
      utils::write.csv(d, file, row.names = FALSE, fileEncoding = "UTF-8")
    })
  output$dl_overview_r <- downloadHandler(
    filename = function() sprintf("overview_%s.R", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      specs <- c(ov_bar_specs(), Filter(Negate(is.null), list(ov_meas_spec())))
      write_utf8(charts_script(specs, export_meta(), "RStone overview"), file)
    })
  output$dl_report <- downloadHandler(
    filename = function() sprintf("%s_overview_%s.pdf", file_slug(rv$config$site_name %||% "rstone"),
                                  format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      meta <- export_meta()
      results <- lapply(ov_bar_specs(), run_on_data)
      meas <- ov_meas_result()
      rs_pdf_overview(file, meta, results, meas, accent = chart_col())
    })

  # ===== DATA QUALITY =====
  # Whole-dataset QC. Deliberately ignores the Overview filters - you want to see
  # every problem record, not just the filtered ones. Reuses the schema's own
  # rules so the checks match what the wizard enforces on entry.
  dq_issues <- reactive({
    sch <- rv$schema; df <- rv$data
    if (is.null(sch) || is.null(df) || !nrow(df)) return(NULL)
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    ids <- if (idf %in% names(df)) as.character(df[[idf]]) else as.character(seq_len(nrow(df)))
    out <- list()
    add <- function(rows, field, value, issue) {
      if (!length(rows)) return(invisible())
      out[[length(out) + 1]] <<- data.frame(
        Record = ids[rows], Field = field,
        Value = as.character(value), Issue = issue, stringsAsFactors = FALSE)
    }
    for (f in sch$fields) {
      if (!f %in% names(df)) next
      col <- as.character(df[[f]])
      filled <- !is.na(col) & nzchar(trimws(col))
      type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
      # Required = always required, or REQUIRED_IF met - but only where the
      # question was actually asked (its conditions hold for that record).
      if (f %in% sch$REQUIRED || !is.null(sch$REQUIRED_IF[[f]]))
        add(required_missing(sch, df, f, which(!filled)), f, "", "Required value missing")
      idx <- which(filled); if (!length(idx)) next
      v <- col[idx]
      if (type_ %in% c("NUMERIC","INSTRUMENT")) {
        n <- suppressWarnings(as.numeric(v))
        add(idx[is.na(n)], f, v[is.na(n)], "Not a number")
        mn <- sch$MIN[[f]]; mx <- sch$MAX[[f]]
        if (!is.null(mn) && !is.na(mn)) { sel <- !is.na(n) & n < mn
          add(idx[sel], f, v[sel], sprintf("Below minimum (%s)", mn)) }
        if (!is.null(mx) && !is.na(mx)) { sel <- !is.na(n) & n > mx
          add(idx[sel], f, v[sel], sprintf("Above maximum (%s)", mx)) }
      }
      if (type_ == "MENU") {
        opts <- sch$OPTS[[f]] %||% character()
        if (length(opts)) { sel <- !(v %in% opts)
          add(idx[sel], f, v[sel], "Not a valid menu option") }
      }
      pat <- sch$PATTERN[[f]]
      if (!is.null(pat) && nzchar(pat)) {
        sel <- !grepl(pat, v, perl = TRUE)
        add(idx[sel], f, v[sel], sch$PATTERN_MESSAGE[[f]] %||% sprintf("Doesn't match pattern %s", pat))
      }
    }
    if (idf %in% names(df)) {
      dup <- which(duplicated(ids) | duplicated(ids, fromLast = TRUE))
      add(dup, idf, ids[dup], "Duplicate ID")
    }
    # Soft checks (CHECK= in the schema): values kept despite a warning.
    if (length(sch$CHECKS)) {
      fc <- failed_checks_frame(sch, df)
      if (nrow(fc)) out[[length(out) + 1]] <- data.frame(
        Record = ids[fc$row], Field = fc$owner, Value = sprintf("%s vs %s", fc$left, fc$right),
        Issue = paste("Check:", sub("[.]$", "", fc$message)), stringsAsFactors = FALSE)
    }
    if (!length(out))
      return(data.frame(Record = character(0), Field = character(0),
                        Value = character(0), Issue = character(0)))
    do.call(rbind, out)
  })

  dq_ids <- reactive({
    sch <- rv$schema; df <- rv$data
    if (is.null(sch) || is.null(df) || !nrow(df)) return(character(0))
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    if (idf %in% names(df)) as.character(df[[idf]]) else as.character(seq_len(nrow(df)))
  })
  dq_blanks <- reactive({
    sch <- rv$schema; df <- rv$data
    if (is.null(sch) || is.null(df) || !nrow(df)) return(NULL)
    dq_blank_summary(sch, df, dq_ids())
  })
  dq_measures <- reactive({
    sch <- rv$schema; df <- rv$data
    if (is.null(sch) || is.null(df) || !nrow(df)) return(NULL)
    dq_measure_summary(sch, df, dq_ids())
  })
  dq_label <- function(f) prompt_label(rv$schema$PROMPTS[[f]] %||% f)
  dq_num <- function(x) if (is.na(x)) "-" else sub("\\.?0+$", "", sprintf("%.2f", x))
  # A record ID that opens the record when clicked (see rstone.js).
  dq_id_link <- function(id) tags$button(type = "button", class = "rs-dq-id", `data-id` = id, id)
  dq_id_list <- function(ids, extra = NULL, max_shown = 12) {
    if (!length(ids)) return(NULL)
    shown <- utils::head(seq_along(ids), max_shown)
    items <- lapply(shown, function(k) tagList(dq_id_link(ids[k]), if (!is.null(extra)) tags$span(class = "rs-dq-val", extra[k])))
    more <- length(ids) - length(shown)
    tags$span(class = "rs-dq-ids", items,
              if (more > 0) tags$span(class = "rs-dq-more", sprintf("and %d more (in the CSV)", more)))
  }

  # Open a record in the edit dialog, from its ID.
  open_dq_record <- function(id) {
    ids <- dq_ids(); r <- match(id, ids)
    if (is.na(r)) { notify_err(sprintf("Record %s wasn't found; it may have been changed or deleted.", id)); return() }
    if (is.null(shared$open_edit_modal)) return()
    shared$open_edit_modal(rv$data[r, , drop = FALSE])
  }
  observeEvent(input$dq_open, open_dq_record(as.character(input$dq_open$id %||% input$dq_open)))
  observeEvent(input$dq_issues_rows_selected, {
    iss <- dq_issues(); k <- input$dq_issues_rows_selected
    if (is.null(iss) || !length(k) || k[1] > nrow(iss)) return()
    DT::selectRows(DT::dataTableProxy("dq_issues"), NULL)
    open_dq_record(iss$Record[k[1]])
  })

  # Bag counts and records: the same bag field (square, layer...) spelled
  # differently on the two sides, which would split them in every total.
  output$dq_counts_ui <- renderUI({
    if (!isTRUE(rv$config$counts) || !is.function(shared$counts_bags)) return(NULL)
    bags <- shared$counts_bags(); s <- shared$counts_setup(); df <- rv$data
    if (is.null(bags) || is.null(s) || is.null(df)) return(NULL)
    sc <- intersect(setdiff(s$context$field, key_field(s)), names(df))
    pairs <- counts_spelling_pairs(bags, s, df)
    lab <- function(f) s$context$label[match(f, s$context$field)]
    body <- if (!length(sc)) p(class = "rs-setting-note",
                "The bag fields of the counts and the questions of the schema have no name in common, so there's nothing to compare.")
      else if (!nrow(pairs)) div(class = "rs-banner", icon("circle-check"),
                sprintf("No differences found: %s are spelled the same way in the counts and the records.",
                        paste(tolower(lab(sc)), collapse = " and ")))
      else tagList(
        p("These values look like the same thing spelled two ways. Totals keep them apart, so make them match: ",
          "in Bag counts, Bags, ", strong("Replace a value"), ", or in View records, ", strong("Change several records"), "."),
        tags$table(class = "table table-condensed rs-import-problems",
          tags$thead(tags$tr(lapply(c("Field", "In the counts", "Bags", "In the records", "Records"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(pairs)), function(i) tags$tr(
            tags$td(lab(pairs$FIELD[i])), tags$td(class = "rs-mono", pairs$COUNTS[i]), tags$td(pairs$BAGS[i]),
            tags$td(class = "rs-mono", pairs$RECORDS[i]), tags$td(pairs$N_RECORDS[i]))))))
    m <- if (!is.null(rv$schema)) schema_match(s, rv$schema) else NULL
    raw_note <- if (!is.null(m) && m$n_raw > 0) div(class = "rs-banner warn", icon("circle-exclamation"),
      sprintf(paste0("%s %s raw material%s in the counts but not in the schema, so %s counts are kept apart from the ",
                     "records when the two are totalled together. Bag counts, Setup, Match your schema changes %s."),
              paste(m$raws$code[!m$raws$ok], collapse = ", "), if (m$n_raw == 1) "is a" else "are",
              if (m$n_raw == 1) "" else "s", if (m$n_raw == 1) "its" else "their", if (m$n_raw == 1) "it" else "them"))
    fluidRow(column(12, box(width = 12, title = "Bag counts and records", status = "info", solidHeader = TRUE, raw_note, body)))
  })

  output$dq_summary <- renderUI({
    df <- rv$data
    if (is.null(df) || !nrow(df)) return(tags$em("No records yet."))
    iss <- dq_issues(); n_iss <- if (is.null(iss)) 0 else nrow(iss)
    n_rec <- if (n_iss) length(unique(iss$Record)) else 0
    b <- dq_blanks(); nb <- if (is.null(b)) 0 else sum(b$blank > 0)
    pl <- function(n, one, many) sprintf("%d %s", n, if (n == 1) one else many)
    tags$p(class = "rs-dq-summary",
      sprintf("%s checked. ", pl(nrow(df), "record", "records")),
      if (n_iss == 0) tags$strong(style = "color:var(--rs-ok);", "No rule broken.")
      else tags$strong(style = "color:var(--rs-danger);",
        sprintf("%s in %s to review.", pl(n_iss, "issue", "issues"), pl(n_rec, "record", "records"))),
      " ",
      if (nb == 0) "Every question was answered wherever it was asked."
      else sprintf("%s left blank in some records.", pl(nb, "question", "questions")))
  })

  output$dq_issues <- DT::renderDT({
    iss <- dq_issues()
    if (is.null(iss) || !nrow(iss))
      return(DT::datatable(data.frame(Message = "Nothing to review."),
                           rownames = FALSE, selection = "none", options = list(dom = "t")))
    show <- data.frame(Record = iss$Record,
                       Question = vapply(iss$Field, dq_label, ""),
                       Value = iss$Value, Issue = iss$Issue, stringsAsFactors = FALSE)
    DT::datatable(show, rownames = FALSE, selection = "single", class = "rs-dq-dt",
                  options = list(pageLength = 15, order = list(list(0, "asc")),
                                 dom = if (nrow(show) > 15) "ftip" else if (nrow(show) > 8) "ft" else "t"))
  })

  output$dq_blanks <- renderUI({
    b <- dq_blanks(); sch <- rv$schema
    if (is.null(b) || is.null(sch)) return(tags$em("No records yet."))
    all <- isTRUE(input$dq_show_all)
    never <- b$field[b$asked == 0]
    rows <- if (all) b[b$asked > 0, , drop = FALSE] else b[b$blank > 0, , drop = FALSE]
    body <- if (!nrow(rows)) tags$p(class = "rs-dq-allgood", "Every question was answered wherever it was asked.") else {
      sec_of <- function(f) as.character(sch$SECTIONS[[f]] %||% "")
      last_sec <- NULL; trs <- list()
      for (k in seq_len(nrow(rows))) {
        f <- rows$field[k]; sec <- sec_of(f)
        if (!identical(sec, last_sec) && nzchar(sec))
          trs[[length(trs) + 1]] <- tags$tr(class = "rs-dq-sec", tags$td(colspan = 4, sec))
        last_sec <- sec
        pct <- if (rows$asked[k]) round(100 * rows$answered[k] / rows$asked[k]) else 0
        trs[[length(trs) + 1]] <- tags$tr(
          tags$td(class = "rs-dq-q", dq_label(f)),
          tags$td(class = "rs-dq-n", rows$asked[k]),
          tags$td(class = "rs-dq-bar-cell",
            tags$span(class = "rs-dq-bar", tags$span(class = if (pct == 100) "fill full" else "fill",
                                                    style = sprintf("width:%d%%", pct))),
            tags$span(class = "rs-dq-frac", sprintf("%d of %d", rows$answered[k], rows$asked[k]))),
          tags$td(dq_id_list(rows$blank_ids[[k]])))
      }
      tags$table(class = "rs-dq-table",
        tags$thead(tags$tr(tags$th("Question"), tags$th(class = "rs-dq-n", "Asked in"),
                           tags$th("Answered"), tags$th("Left blank in"))),
        tags$tbody(trs))
    }
    tagList(body,
      if (length(never))
        tags$details(class = "rs-dq-never",
          tags$summary(sprintf("Not asked in any record yet: %d question%s", length(never), if (length(never) == 1) "" else "s")),
          tags$p(paste(vapply(never, dq_label, ""), collapse = ", "))))
  })

  output$dq_measures <- renderUI({
    m <- dq_measures()
    if (is.null(m) || !nrow(m)) return(tags$em("This schema has no measurements."))
    have <- m[m$n > 0, , drop = FALSE]; none <- m$field[m$n == 0]
    if (!nrow(have)) return(tags$em("No measurements recorded yet."))
    trs <- lapply(seq_len(nrow(have)), function(k) tags$tr(
      tags$td(class = "rs-dq-q", dq_label(have$field[k])),
      tags$td(class = "rs-dq-n", have$n[k]),
      tags$td(class = "rs-dq-n", dq_num(have$min[k])),
      tags$td(class = "rs-dq-n", dq_num(have$median[k])),
      tags$td(class = "rs-dq-n", dq_num(have$max[k])),
      tags$td(if (have$n[k] < 4) tags$span(class = "rs-dq-more", "fewer than 4 values")
              else if (!length(have$out_ids[[k]])) tags$span(class = "rs-dq-more", "none")
              else dq_id_list(have$out_ids[[k]], extra = vapply(have$out_vals[[k]], dq_num, ""), max_shown = 6))))
    tagList(
      tags$table(class = "rs-dq-table",
        tags$thead(tags$tr(tags$th("Measurement"), tags$th(class = "rs-dq-n", "Records"),
                           tags$th(class = "rs-dq-n", "Min"), tags$th(class = "rs-dq-n", "Median"),
                           tags$th(class = "rs-dq-n", "Max"), tags$th("Far from the rest"))),
        tags$tbody(trs)),
      if (length(none))
        tags$p(class = "rs-dq-more", sprintf("Not recorded yet: %s.", paste(vapply(none, dq_label, ""), collapse = ", "))))
  })

  output$dq_dl_csv <- downloadHandler(
    filename = function() sprintf("data_quality_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      iss <- dq_issues(); if (is.null(iss)) iss <- data.frame()
      if (nrow(iss)) iss <- data.frame(Record = iss$Record, Field = iss$Field,
                                       Question = vapply(iss$Field, dq_label, ""),
                                       Value = iss$Value, Issue = iss$Issue, stringsAsFactors = FALSE)
      utils::write.csv(iss, file, row.names = FALSE)
    })
  output$dq_dl_blanks <- downloadHandler(
    filename = function() sprintf("questions_left_blank_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      b <- dq_blanks(); if (is.null(b)) b <- data.frame(field = character(0))
      out <- if (nrow(b)) data.frame(Field = b$field, Question = vapply(b$field, dq_label, ""),
                                     Asked = b$asked, Answered = b$answered, Blank = b$blank,
                                     Records = vapply(b$blank_ids, paste, "", collapse = " "),
                                     stringsAsFactors = FALSE) else b
      utils::write.csv(out, file, row.names = FALSE)
    })

  # ===== BUILD YOUR OWN =====

  output$bb_var_ui <- renderUI({
    sch <- rv$schema; if (is.null(sch)) return(NULL)
    pt  <- input$bb_plot %||% "bar"
    cat_ch <- pretty_choices(cat_fields())
    num_ch <- pretty_choices(num_fields())
    # While a preset is being applied, the controls show its choices.
    pend <- isolate(bb_pending())
    want <- function(id) if (is.null(pend)) isolate(input[[id]]) else
      switch(id, bb_xvar = pend$x, bb_yvar = pend$y, bb_groupvar = pend$g, bb_facet = pend$facet)
    keep <- function(id, choices) { v <- want(id); if (!is.null(v) && v %in% choices) v else "" }
    sel <- function(id, label, choices, none = "(choose)") {
      ch <- c(setNames("", none), choices)
      selectInput(id, label, choices = ch, selected = keep(id, choices))
    }
    tagList(
      switch(pt,
        density = , hist = sel("bb_xvar", "Measurement:", num_ch),
        scatter = sel("bb_xvar", "Measurement on the X axis:", num_ch),
        box = , violin = sel("bb_xvar", "Groups (X axis):", cat_ch),
        stacked = , grouped = , proportional = sel("bb_xvar", "Categories (X axis):", cat_ch),
        sel("bb_xvar", "Question:", cat_ch)),
      if (pt == "scatter") sel("bb_yvar", "Measurement on the Y axis:", num_ch)
      else if (pt %in% c("box", "violin")) sel("bb_yvar", "Measurement (Y axis):", num_ch),
      if (pt %in% c("stacked", "grouped", "proportional")) sel("bb_groupvar", "Split each bar by:", cat_ch)
      else sel("bb_groupvar", "Colour by (optional):", cat_ch, none = "(none)"),
      sel("bb_facet", "Separate panels by (optional):", cat_ch, none = "(none)")
    )
  })

  pick_field <- function(candidates, type = c("cat","num")) {
    type <- match.arg(type)
    pool <- if (type == "cat") cat_fields() else num_fields()
    if (!length(pool)) return("")
    up <- toupper(pool)
    for (cand in candidates) {
      hit <- pool[which(up == toupper(cand))]
      if (length(hit)) return(hit[1])
    }
    for (cand in candidates) {
      hit <- pool[grepl(toupper(cand), up, fixed = TRUE)]
      if (length(hit)) return(hit[1])
    }
    ""
  }
  apply_preset <- function(plot, xvar = "", yvar = "", group = "") {
    target <- spec_for(plot, xvar, yvar, group, "", FALSE)
    bb_pending(target); bb_spec(target)
    later::later(function() if (identical(isolate(bb_pending()), target)) bb_pending(NULL), delay = 2)
    updateSelectInput(session, "bb_plot", selected = plot)
    updateSelectInput(session, "bb_xvar", selected = xvar)
    updateSelectInput(session, "bb_yvar", selected = yvar)
    updateSelectInput(session, "bb_groupvar", selected = group)
    updateSelectInput(session, "bb_facet", selected = "")
    updateCheckboxInput(session, "bb_flip", value = FALSE)
  }
  observeEvent(input$preset_strat, {
    x <- pick_field(c("Unit","Layer","Level","Stratum","Spit","Square"), "cat")
    g <- pick_field(c("LithicArtifactClass","ArtifactClass","Class","Category"), "cat")
    apply_preset("stacked", xvar = x, group = g)
  })
  observeEvent(input$preset_length, {
    x <- pick_field(c("Unit","Layer","Level","Stratum","Spit","Square"), "cat")
    y <- pick_field(c("MaxLength","Length","TechLength"), "num")
    apply_preset("box", xvar = x, yvar = y)
  })
  observeEvent(input$preset_rawmat, {
    x <- pick_field(c("Unit","Layer","Level","Stratum","Spit","Square"), "cat")
    g <- pick_field(c("RawMaterial","Material","Raw"), "cat")
    apply_preset("proportional", xvar = x, group = g)
  })
  observeEvent(input$preset_scatter, {
    x <- pick_field(c("MaxLength","Length","TechLength"), "num")
    y <- pick_field(c("MaxWidth","Width","TechWidth"), "num")
    g <- pick_field(c("LithicArtifactClass","ArtifactClass","Class","RawMaterial"), "cat")
    apply_preset("scatter", xvar = x, yvar = y, group = g)
  })

  # The chart is drawn again only when what it shows changes: controls for a
  # new chart type report their (often unchanged) values, and that alone
  # doesn't redraw it.
  bb_spec_now <- reactive({
    spec_for(input$bb_plot %||% "bar", input$bb_xvar %||% "", input$bb_yvar %||% "",
             input$bb_groupvar %||% "", input$bb_facet %||% "", isTRUE(input$bb_flip))
  })
  bb_spec <- reactiveVal(NULL)
  # A preset changes several controls one after another; its chart is drawn
  # once, straight away, and the steps in between are skipped. The wait ends
  # when the controls match, or after two seconds at most.
  bb_pending <- reactiveVal(NULL)
  observe({
    now <- bb_spec_now(); p <- bb_pending()
    if (!is.null(p)) { if (identical(now, p)) bb_pending(NULL) else return() }
    bb_spec(now)
  }, priority = 10)
  bb_res <- reactive({
    s <- bb_spec(); if (is.null(rv$schema) || is.null(s)) NULL else run_on_data(s)
  })

  output$bb_plot_out <- renderPlot({ r <- bb_res(); if (!is.null(r)) draw_plot(r$plot) })
  output$bb_test_ui <- renderUI({
    r <- bb_res()
    if (!isTRUE(input$bb_stats) || is.null(r) || !is.null(r$error)) return(NULL)
    if (is.na(r$test %||% NA))
      return(div(class = "rs-bb-test muted", "No test for a single question or measurement. Add a second one to compare."))
    div(class = "rs-bb-test", tags$strong("Exploratory test. "), r$test)
  })
  output$bb_table <- DT::renderDT({
    r <- bb_res(); tab <- if (is.null(r)) NULL else r$table
    if (is.null(tab)) tab <- data.frame(Table = "Choose the variables to see a table.", check.names = FALSE)
    dt <- DT::datatable(tab, rownames = FALSE, selection = "none",
                        options = list(dom = if (nrow(tab) > 15) "tip" else "t", pageLength = 15, scrollX = TRUE))
    dec <- names(tab)[vapply(tab, function(c) is.double(c), logical(1))]
    if (length(dec)) dt <- DT::formatRound(dt, dec, digits = 2)
    dt
  })

  bb_ready <- function() {
    miss <- chart_missing(bb_spec())
    if (!is.null(miss)) { notify_err(miss); FALSE } else TRUE
  }
  output$bb_dl_png <- downloadHandler(
    filename = function() paste0(file_slug(chart_title(bb_spec())), ".png"),
    content  = function(file) save_chart(bb_res()$plot, file, "png"))
  output$bb_dl_pdf <- downloadHandler(
    filename = function() paste0(file_slug(chart_title(bb_spec())), ".pdf"),
    content  = function(file) save_chart(bb_res()$plot, file, "pdf"))
  output$bb_dl_csv <- downloadHandler(
    filename = function() paste0(file_slug(chart_title(bb_spec())), ".csv"),
    content  = function(file) {
      d <- bb_res()$table; if (is.null(d)) d <- data.frame(message = "No table")
      utils::write.csv(d, file, row.names = FALSE, fileEncoding = "UTF-8")
    })
  output$bb_dl_r <- downloadHandler(
    filename = function() paste0(file_slug(chart_title(bb_spec())), ".R"),
    content  = function(file) write_utf8(chart_script(bb_spec(), export_meta()), file))

  observeEvent(input$bb_capture, {
    if (!bb_ready()) return()
    s <- bb_spec()
    rv$captured_plots[[length(rv$captured_plots) + 1]] <-
      normalize_captured_entry(list(
        id = new_capture_id(), label = chart_title(s), type = "plot", spec = s, text = "",
        filter_snapshot = active_filter_descr(), created = Sys.time(), include = TRUE))
    save_captured(rv$captured_plots)
    notify_ok(paste("Added to the report:", chart_title(s)))
  })
  output$bb_captured_count <- renderText({
    n <- sum(vapply(rv$captured_plots, function(it) !identical(it$type, "heading"), logical(1)))
    if (!n) "The report is empty." else sprintf("%d chart%s in the report.", n, if (n > 1) "s" else "")
  })

}

# ===== captured plots persistence =====
CAPTURED_FILE <- "captured_plots.rds"
save_captured <- function(plots) {
  tryCatch(saveRDS(plots, CAPTURED_FILE), error = function(e) NULL)
}
load_captured <- function() {
  if (!file.exists(CAPTURED_FILE)) return(list())
  tryCatch(readRDS(CAPTURED_FILE), error = function(e) list())
}
