# modules/server_builder.R
# Report builder: the charts added from Build your own, in order, with an
# optional title and paragraph each. They become a Quarto report (text plus
# the R code that makes every figure, table and test) or a PDF handout.
#
# Each item keeps its chart specification, not a picture, so the report is
# always made from the current data with the item's own filter.

# ---- items --------------------------------------------------------------------

normalize_captured_entry <- function(e, idx = 1L) {
  if (is.null(e)) return(NULL)
  list(
    id              = e$id %||% sprintf("cap_%d_%s", idx, format(Sys.time(), "%H%M%S")),
    label           = e$label %||% sprintf("Item %d", idx),
    type            = e$type %||% (if (!is.null(e$spec) || !is.null(e$plot)) "plot" else "heading"),
    spec            = e$spec,
    cspec           = e$cspec,                                # a table from Bag counts
    text            = e$text %||% "",
    plot            = if (is.null(e$spec)) e$plot else NULL,   # items from earlier versions
    filter_snapshot = e$filter_snapshot %||% list(),
    created         = e$created %||% Sys.time(),
    include         = if (is.null(e$include)) TRUE else isTRUE(e$include)
  )
}
normalize_captured <- function(lst) {
  if (!length(lst)) return(list())
  lapply(seq_along(lst), function(i) normalize_captured_entry(lst[[i]], i))
}
new_capture_id <- function() sprintf("cap_%s_%04d", format(Sys.time(), "%H%M%S"), sample.int(9999, 1))

# ---- PDF pages (A4 landscape) -----------------------------------------------

rs_pdf_open <- function(file) {
  if (capabilities("cairo")) grDevices::cairo_pdf(file, width = 11.69, height = 8.27, onefile = TRUE)
  else grDevices::pdf(file, width = 11.69, height = 8.27, onefile = TRUE)
}
.rs_footer <- function(meta, page) {
  grid::grid.text(sprintf("%s   %d", if (nzchar(meta$site %||% "")) meta$site else "RStone", page),
                  x = 0.97, y = 0.025, just = c("right", "bottom"),
                  gp = grid::gpar(fontsize = 8, col = "grey45"))
}
.rs_wrap <- function(x, width) paste(strwrap(x, width), collapse = "\n")

rs_pdf_cover <- function(meta, title, subtitle = "", accent = "#2C6E8F", extra = character()) {
  grid::grid.newpage()
  grid::grid.rect(x = 0.06, y = 0.5, width = 0.006, height = 0.62, just = c("left", "centre"),
                  gp = grid::gpar(fill = accent, col = NA))
  grid::grid.text(.rs_wrap(title, 48), x = 0.09, y = 0.74, just = c("left", "top"),
                  gp = grid::gpar(fontsize = 30, fontface = "bold", col = "grey10", lineheight = 1.05))
  if (nzchar(subtitle %||% ""))
    grid::grid.text(.rs_wrap(subtitle, 70), x = 0.09, y = 0.58, just = c("left", "top"),
                    gp = grid::gpar(fontsize = 16, col = "grey30"))
  rows <- c(Date = format(Sys.Date(), "%d %B %Y"),
            Analyst = meta$analyst %||% "",
            Records = format(meta$n_records %||% 0, big.mark = ","),
            Filter = if (length(meta$filter)) paste(meta$filter, collapse = "; ") else "",
            `Data file` = meta$data_file %||% "", Schema = meta$schema %||% "", extra)
  rows <- rows[nzchar(rows)]
  y <- 0.44
  for (k in names(rows)) {
    grid::grid.text(k, x = 0.09, y = y, just = "left", gp = grid::gpar(fontsize = 11, col = "grey45"))
    grid::grid.text(.rs_wrap(rows[[k]], 95), x = 0.21, y = y, just = c("left", "centre"),
                    gp = grid::gpar(fontsize = 11, col = "grey15"))
    y <- y - 0.045
  }
  grid::grid.text(.rs_wrap(paste0("Made with RStone ", meta$version %||% "",
                                  ". If you use RStone in your research, please cite: ",
                                  rstone_citation(meta$version %||% "")), 150),
                  x = 0.09, y = 0.07, just = c("left", "bottom"),
                  gp = grid::gpar(fontsize = 8.5, col = "grey40", lineheight = 1.2))
}

rs_pdf_contents <- function(lines, meta, page) {
  grid::grid.newpage()
  grid::grid.text("Contents", x = 0.08, y = 0.9, just = "left",
                  gp = grid::gpar(fontsize = 20, fontface = "bold", col = "grey10"))
  y <- 0.82
  for (ln in lines) {
    grid::grid.text(ln$text, x = if (ln$heading) 0.08 else 0.1, y = y, just = "left",
                    gp = grid::gpar(fontsize = 11.5, fontface = if (ln$heading) "bold" else "plain", col = "grey15"))
    grid::grid.text(ln$page, x = 0.9, y = y, just = "right", gp = grid::gpar(fontsize = 11, col = "grey40"))
    y <- y - 0.04
    if (y < 0.08) break
  }
  .rs_footer(meta, page)
}

# A page of text (the introduction).
rs_pdf_text <- function(text, title, meta, page) {
  grid::grid.newpage()
  grid::grid.text(title, x = 0.08, y = 0.9, just = "left", gp = grid::gpar(fontsize = 20, fontface = "bold", col = "grey10"))
  lines <- unlist(lapply(strsplit(text, "\n\\s*\n")[[1]], function(par) c(strwrap(par, 130), "")))
  if (length(lines) > 34) lines <- c(lines[1:33], "\u2026")
  grid::grid.text(paste(lines, collapse = "\n"), x = 0.08, y = 0.83, just = c("left", "top"),
                  gp = grid::gpar(fontsize = 11, col = "grey15", lineheight = 1.3))
  .rs_footer(meta, page)
}

rs_pdf_heading <- function(text, meta, page, accent = "#2C6E8F") {
  grid::grid.newpage()
  grid::grid.rect(x = 0.06, y = 0.5, width = 0.006, height = 0.12, gp = grid::gpar(fill = accent, col = NA))
  grid::grid.text(.rs_wrap(text, 50), x = 0.09, y = 0.5, just = "left",
                  gp = grid::gpar(fontsize = 28, fontface = "bold", col = "grey10"))
  .rs_footer(meta, page)
}

# A chart with its test and the item's text underneath.
rs_pdf_chart <- function(plot, meta, page, test = NA_character_, text = "") {
  notes <- c(if (nzchar(text %||% "")) text,
             if (!is.na(test %||% NA)) paste("Exploratory test.", test))
  grid::grid.newpage()
  plot <- plot + ggplot2::theme(text = ggplot2::element_text(size = 14))
  h_notes <- if (length(notes)) min(0.28, 0.035 + 0.026 * sum(vapply(notes, function(n) length(strwrap(n, 150)), 1L))) else 0
  vp <- grid::viewport(x = 0.5, y = 1, width = 0.94, height = 0.95 - h_notes, just = c("centre", "top"))
  tryCatch(print(plot, vp = vp), error = function(e)
    grid::grid.text(paste("This chart couldn't be drawn:", conditionMessage(e)), y = 0.6))
  if (length(notes))
    grid::grid.text(paste(vapply(notes, .rs_wrap, "", width = 150), collapse = "\n\n"),
                    x = 0.04, y = h_notes + 0.02, just = c("left", "top"),
                    gp = grid::gpar(fontsize = 10, col = "grey15", lineheight = 1.25))
  .rs_footer(meta, page)
}

# A table drawn with grid: header, light rules, as many pages as needed.
rs_pdf_table <- function(tab, title, meta, page, rows_per_page = 20, note = "") {
  tab <- as.data.frame(tab, check.names = FALSE)
  fmt <- lapply(tab, function(col) if (is.numeric(col) && !is.integer(col))
                                     formatC(col, format = "f", digits = 2) else as.character(col))
  cells <- as.data.frame(fmt, check.names = FALSE, stringsAsFactors = FALSE)
  widths <- pmax(nchar(names(cells)), vapply(cells, function(c) max(nchar(c), 0), 1))
  x <- cumsum(c(0, head(widths, -1) + 3)); x <- 0.06 + 0.88 * x / max(sum(widths + 3), 60)
  numeric_col <- vapply(tab, is.numeric, TRUE)
  starts <- seq(1, max(nrow(cells), 1), by = rows_per_page)
  for (s in starts) {
    grid::grid.newpage()
    grid::grid.text(title, x = 0.06, y = 0.92, just = "left",
                    gp = grid::gpar(fontsize = 16, fontface = "bold", col = "grey10"))
    rows <- if (nrow(cells)) s:min(s + rows_per_page - 1, nrow(cells)) else integer(0)
    y <- 0.84
    if (s == 1 && nzchar(note %||% "")) {
      lines <- strwrap(note, 150)
      if (length(lines) > 4) lines <- c(lines[1:3], paste0(lines[4], " \u2026"))
      grid::grid.text(paste(lines, collapse = "\n"), x = 0.06, y = 0.875, just = c("left", "top"),
                      gp = grid::gpar(fontsize = 10, col = "grey25", lineheight = 1.2))
      y <- y - 0.024 * length(lines)
    }
    for (j in seq_along(cells)) grid::grid.text(names(cells)[j], x = x[j], y = y, just = "left",
                                               gp = grid::gpar(fontsize = 10, fontface = "bold", col = "grey20"))
    grid::grid.lines(x = c(0.06, 0.94), y = y - 0.02, gp = grid::gpar(col = "grey40", lwd = 0.8))
    for (i in rows) {
      y <- y - 0.036
      for (j in seq_along(cells)) grid::grid.text(cells[i, j], x = x[j], y = y, just = "left",
                                                 gp = grid::gpar(fontsize = 10, col = "grey15"))
      grid::grid.lines(x = c(0.06, 0.94), y = y - 0.018, gp = grid::gpar(col = "grey88", lwd = 0.5))
    }
    .rs_footer(meta, page); page <- page + 1
  }
  page
}

# The Overview as a PDF: cover, the bar charts two per page, the
# measurements and their summary table.
rs_pdf_overview <- function(file, meta, results, meas, accent) {
  rs_pdf_open(file); on.exit(grDevices::dev.off(), add = TRUE)
  rs_pdf_cover(meta, if (nzchar(meta$site %||% "")) meta$site else "RStone",
               "Overview of the recorded data", accent)
  page <- 2
  for (k in seq(1, max(length(results), 1), by = 2)) {
    if (!length(results)) break
    grid::grid.newpage()
    for (m in 0:1) {
      r <- if (k + m <= length(results)) results[[k + m]] else NULL
      if (is.null(r)) next
      vp <- grid::viewport(x = 0.03 + m * 0.485, y = 0.52, width = 0.46, height = 0.86, just = c("left", "centre"))
      tryCatch(print(r$plot, vp = vp), error = function(e) NULL)
    }
    .rs_footer(meta, page); page <- page + 1
  }
  if (!is.null(meas)) {
    rs_pdf_chart(meas$plot, meta, page); page <- page + 1
    if (!is.null(meas$table) && nrow(meas$table)) rs_pdf_table(meas$table, "Measurements", meta, page)
  }
  invisible(file)
}

# ---- server -----------------------------------------------------------------

setup_builder_server <- function(input, output, session, rv, shared) {

  notify_ok  <- shared$notify_ok  %||% function(m) NULL
  notify_err <- shared$notify_err %||% function(m) NULL

  isolate({ rv$captured_plots <- normalize_captured(rv$captured_plots) })
  edit_state <- reactiveValues(id = NULL, rcode_id = NULL)

  # Saving is delayed half a second, so quick clicks become one write.
  save_pending <- FALSE
  schedule_save <- function() {
    if (save_pending) return(invisible())
    save_pending <<- TRUE
    later::later(function() {
      tryCatch(save_captured(isolate(rv$captured_plots)),
               error = function(e) log_warn(paste("save_captured:", e$message)))
      save_pending <<- FALSE
    }, delay = 0.5)
  }
  find_item <- function(cid) {
    items <- isolate(rv$captured_plots)
    which(vapply(items, function(it) identical(it$id, cid), logical(1)))
  }
  meta <- function() {
    m <- shared$export_meta()
    m$title <- trimws(input$builder_report_title %||% "")
    if (!nzchar(m$title)) m$title <- if (nzchar(m$site)) m$site else "RStone report"
    m$subtitle <- trimws(input$builder_report_subtitle %||% "")
    m$intro <- trimws(input$builder_report_intro %||% "")
    m
  }
  item_script <- function(it) if (identical(it$type, "counts")) counts_script(it$cspec, it$label, meta()) else chart_script(it$spec, meta())
  run_counts_item <- function(it) {
    r <- run_counts_table(it$cspec, rv$data %||% data.frame())
    if (is.null(r$error) && (is.null(r$table) || !nrow(r$table))) r$error <- "No pieces to show with these settings."
    r
  }
  run_item <- function(it) {
    df <- rv$data
    if (is.null(df) || !nrow(df)) return(list(plot = message_plot("No records yet."), test = NA_character_))
    run_chart(it$spec, df)
  }

  # ---- the list of items (plain HTML; one delegated observer handles clicks) ----
  output$builder_items_ui <- renderUI({
    items <- rv$captured_plots
    if (!length(items))
      return(div(class = "rs-rb-empty",
        tags$p(tags$strong("The report is empty.")),
        tags$p("Make a chart in Build your own, or a table in Bag counts \u2192 Summary, then choose Add to report.")))
    btn <- function(cid, action, ic, title, cls = "")
      sprintf('<button type="button" class="rs-rb-btn %s" title="%s" aria-label="%s" data-act="%s" data-id="%s"><i class="fa %s"></i></button>',
              cls, title, title, action, cid, ic)
    rows <- vapply(seq_along(items), function(i) {
      it <- items[[i]]; cid <- it$id
      is_head <- identical(it$type, "heading")
      is_cnt <- identical(it$type, "counts") && !is.null(it$cspec)
      legacy <- !is_head && !is_cnt && is.null(it$spec)
      sub <- if (is_head) "Section heading"
             else if (is_cnt) paste0(if (isTRUE(it$cspec$chart)) "Chart from Bag counts" else "Table from Bag counts",
                                     if (length(it$cspec$filters)) paste0(" \u00b7 only ", paste(vapply(names(it$cspec$filters), function(f)
                                       sprintf("%s %s", tolower(f), paste(it$cspec$filters[[f]], collapse = " or ")), ""), collapse = "; ")),
                                     "")
             else paste0(if (length(it$filter_snapshot)) paste("Filter:", paste(vapply(it$filter_snapshot, function(p)
                           sprintf("%s is %s", p$label, paste(p$values, collapse = " or ")), ""), collapse = "; "))
                         else "All records",
                         "",
                         if (legacy) " · made with an earlier version: add it again for the Quarto report" else "")
      sprintf('<div class="rs-rb-item%s%s">
  <input type="checkbox" class="rs-rb-inc" data-id="%s" %s aria-label="Include in the report">
  <div class="rs-rb-main"><div class="rs-rb-title"><i class="fa %s"></i> %s</div><div class="rs-rb-sub">%s</div>%s</div>
  <div class="rs-rb-actions">%s%s%s%s%s%s</div>
</div>',
        if (is_head) " heading" else "", if (isTRUE(it$include)) "" else " excluded",
        cid, if (isTRUE(it$include)) "checked" else "",
        if (is_head) "fa-heading" else if (is_cnt && !isTRUE(it$cspec$chart)) "fa-table" else "fa-chart-column",
        htmltools::htmlEscape(it$label %||% ""), htmltools::htmlEscape(sub),
        if (is_head) "" else {
          tx <- it$text %||% ""
          sprintf('<div class="rs-rb-text">%s<button type="button" class="rs-rb-btn rs-rb-link" data-act="edit" data-id="%s">%s</button></div>',
                  if (nzchar(tx)) sprintf('<span class="rs-rb-snippet">%s</span> ', htmltools::htmlEscape(if (nchar(tx) > 110) paste0(substr(tx, 1, 110), "\u2026") else tx)) else "",
                  cid, if (nzchar(tx)) "Edit the text" else "Write a paragraph about it")
        },
        btn(cid, "up", "fa-arrow-up", "Move up"), btn(cid, "down", "fa-arrow-down", "Move down"),
        btn(cid, "edit", "fa-pen", "Title and text"),
        if (!is_head && !legacy) btn(cid, "view", "fa-eye", "Preview") else "",
        if (!is_head && !legacy) btn(cid, "rcode", "fa-code", "R code") else "",
        btn(cid, "del", "fa-trash", "Remove", "danger"))
    }, character(1))
    HTML(paste(rows, collapse = ""))
  })

  observeEvent(input$builder_action, {
    act <- input$builder_action
    if (is.null(act$action) || is.null(act$id)) return()
    idx <- find_item(act$id); if (!length(idx)) return()
    it <- rv$captured_plots[[idx]]
    switch(act$action,
      inc = { rv$captured_plots[[idx]]$include <- isTRUE(act$value); schedule_save() },
      up = if (idx > 1) {
        o <- seq_along(rv$captured_plots); o[c(idx - 1, idx)] <- o[c(idx, idx - 1)]
        rv$captured_plots <- rv$captured_plots[o]; schedule_save()
      },
      down = if (idx < length(rv$captured_plots)) {
        o <- seq_along(rv$captured_plots); o[c(idx, idx + 1)] <- o[c(idx + 1, idx)]
        rv$captured_plots <- rv$captured_plots[o]; schedule_save()
      },
      edit = {
        edit_state$id <- act$id
        showModal(modalDialog(
          title = if (identical(it$type, "heading")) "Edit the heading" else "Title and text",
          textInput("builder_edit_title", "Title:", value = it$label, width = "100%"),
          if (!identical(it$type, "heading"))
            textAreaInput("builder_edit_text", "Text (optional):", value = it$text %||% "", width = "100%",
                          rows = 6, placeholder = if (identical(it$type, "counts")) "What the table shows. It appears with the table in the PDF and the Quarto report."
                                                  else "What the chart shows. It appears with the chart in the PDF and the Quarto report."),
          footer = tagList(modalButton("Cancel"),
                           actionButton("builder_edit_save", "Save", icon = icon("check"), class = "rs-primary")),
          size = "m", easyClose = TRUE))
      },
      view = if (identical(it$type, "counts")) {
        r <- run_counts_item(it)
        if (isTRUE(it$cspec$chart)) local({ pl <- r$plot; output$builder_preview_plot <- renderPlot(draw_plot(pl)) })
        else local({ tb <- r$table; output$builder_preview_table <- DT::renderDT(
          DT::datatable(tb, rownames = FALSE, selection = "none", options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))) })
        showModal(modalDialog(
          title = it$label,
          if (!is.null(r$error)) div(class = "rs-banner danger", r$error)
          else if (isTRUE(it$cspec$chart)) plotOutput("builder_preview_plot", height = "480px")
          else DT::DTOutput("builder_preview_table"),
          size = "l", easyClose = TRUE, footer = modalButton("Close")))
      } else {
        r <- run_item(it)
        local({ p <- r$plot; output$builder_preview_plot <- renderPlot(draw_plot(p)) })
        showModal(modalDialog(
          title = it$label,
          plotOutput("builder_preview_plot", height = "480px"),
          if (!is.na(r$test %||% NA)) div(class = "rs-bb-test", tags$strong("Exploratory test. "), r$test),
          size = "l", easyClose = TRUE, footer = modalButton("Close")))
      },
      rcode = {
        edit_state$rcode_id <- act$id
        showModal(modalDialog(
          title = paste("R code:", it$label),
          p(class = "rs-setting-note", if (identical(it$type, "counts")) sprintf("Run it from the RStone folder to make this %s.", if (isTRUE(it$cspec$chart)) "chart" else "table")
                                       else "Run it from the RStone folder to make this chart, its table and its test."),
          tags$pre(class = "rs-code", paste(item_script(it), collapse = "\n")),
          footer = tagList(downloadButton("builder_dl_selected_r", "Download as .R", icon = icon("download"), class = "rs-primary"),
                           modalButton("Close")),
          size = "l", easyClose = TRUE))
      },
      del = { rv$captured_plots <- rv$captured_plots[-idx]; schedule_save() })
  })

  observeEvent(input$builder_edit_save, {
    cid <- isolate(edit_state$id); removeModal()
    idx <- find_item(cid); if (!length(idx)) return()
    t <- trimws(input$builder_edit_title %||% "")
    if (nzchar(t)) rv$captured_plots[[idx]]$label <- t
    if (!is.null(input$builder_edit_text)) rv$captured_plots[[idx]]$text <- trimws(input$builder_edit_text)
    schedule_save()
  })

  output$builder_dl_selected_r <- downloadHandler(
    filename = function() {
      idx <- find_item(isolate(edit_state$rcode_id))
      lbl <- if (length(idx)) rv$captured_plots[[idx]]$label else "chart"
      paste0(gsub("^_|_$", "", tolower(gsub("[^A-Za-z0-9]+", "_", lbl))), ".R")
    },
    content = function(file) {
      idx <- find_item(isolate(edit_state$rcode_id))
      txt <- if (length(idx)) item_script(rv$captured_plots[[idx]]) else "# Item not found."
      writeLines(enc2utf8(txt), file, useBytes = TRUE)
    })

  observeEvent(input$builder_add_heading, {
    h <- trimws(input$builder_heading_text %||% "")
    if (!nzchar(h)) { notify_err("Type the heading first."); return() }
    rv$captured_plots[[length(rv$captured_plots) + 1]] <-
      normalize_captured_entry(list(id = new_capture_id(), label = h, type = "heading",
                                    created = Sys.time(), include = TRUE))
    schedule_save()
    updateTextInput(session, "builder_heading_text", value = "")
  })

  observeEvent(input$builder_clear_all, {
    showModal(modalDialog(
      title = "Remove everything from the report?",
      "This removes every chart and heading from the report. Your data aren't touched.",
      footer = tagList(modalButton("Cancel"),
                       actionButton("builder_clear_confirm", "Remove everything", class = "btn-danger"))))
  })
  observeEvent(input$builder_clear_confirm, {
    rv$captured_plots <- list(); schedule_save(); removeModal()
    notify_ok("The report is empty.")
  })

  included <- function() Filter(function(it) isTRUE(it$include), rv$captured_plots)
  slug <- function(x) { x <- gsub("^_|_$", "", tolower(gsub("[^A-Za-z0-9]+", "_", x))); if (nzchar(x)) x else "report" }

  # ---- Quarto report ----
  output$builder_dl_qmd <- downloadHandler(
    filename = function() paste0(slug(meta()$title), ".qmd"),
    content = function(file) {
      items <- Filter(function(it) identical(it$type, "heading") || !is.null(it$spec) ||
                        (identical(it$type, "counts") && !is.null(it$cspec)), included())
      writeLines(enc2utf8(quarto_report(items, meta())), file, useBytes = TRUE)
    })

  # ---- PDF handout ----
  output$builder_dl_pdf <- downloadHandler(
    filename = function() paste0(slug(meta()$title), ".pdf"),
    content = function(file) {
      m <- meta(); items <- included(); acc <- shared$chart_accent()
      # tables first, to know how many pages each takes
      tabs <- lapply(items, function(it) if (identical(it$type, "counts")) run_counts_item(it) else NULL)
      is_tab <- function(it) identical(it$type, "counts") && !isTRUE(it$cspec$chart)
      n_pages <- vapply(seq_along(tabs), function(i) { r <- tabs[[i]]
        if (is.null(r) || !is.null(r$error) || !is_tab(items[[i]])) 1L else as.integer(max(1, ceiling(nrow(r$table) / 18))) }, 1L)
      n_tab <- sum(vapply(items, is_tab, TRUE))
      n_chart <- sum(vapply(items, function(it) !identical(it$type, "heading") && !is_tab(it), TRUE))
      what <- c(if (n_chart || !n_tab) sprintf("%d chart%s", n_chart, if (n_chart == 1) "" else "s"),
                if (n_tab) sprintf("%d table%s", n_tab, if (n_tab == 1) "" else "s"))
      rs_pdf_open(file); on.exit(grDevices::dev.off(), add = TRUE)
      rs_pdf_cover(m, m$title, m$subtitle, acc, extra = c(Contents = paste(what, collapse = ", ")))
      if (!length(items)) {
        grid::grid.newpage(); grid::grid.text("The report is empty: add charts from Build your own.")
        return()
      }
      has_intro <- nzchar(m$intro %||% "")
      toc <- list(); pg <- 3 + has_intro
      for (i in seq_along(items)) { it <- items[[i]]
        toc[[length(toc) + 1]] <- list(text = it$label, heading = identical(it$type, "heading"), page = pg); pg <- pg + n_pages[i] }
      rs_pdf_contents(toc, m, 2)
      if (has_intro) rs_pdf_text(m$intro, "Introduction", m, 3)
      page <- 3 + has_intro
      for (i in seq_along(items)) { it <- items[[i]]
        if (identical(it$type, "counts")) {
          r <- tabs[[i]]
          if (!is.null(r$error)) rs_pdf_chart(message_plot(r$error) + ggplot2::labs(title = it$label), m, page, text = it$text)
          else if (isTRUE(it$cspec$chart)) rs_pdf_chart(r$plot + ggplot2::labs(title = it$label), m, page, text = it$text)
          else rs_pdf_table(r$table, it$label, m, page, rows_per_page = 18,
                            note = paste(c(if (nzchar(it$text %||% "")) it$text, attr(r$table, "note")), collapse = " "))
          page <- page + n_pages[i]; next
        }
        if (identical(it$type, "heading")) rs_pdf_heading(it$label, m, page, acc)
        else if (!is.null(it$spec)) {
          r <- run_item(it)
          p <- r$plot
          if (!identical(it$label, chart_title(it$spec))) p <- p + ggplot2::labs(title = it$label)
          rs_pdf_chart(p, m, page, r$test, it$text)
        } else rs_pdf_chart(it$plot, m, page, text = it$text)
        page <- page + 1
      }
    })
}
