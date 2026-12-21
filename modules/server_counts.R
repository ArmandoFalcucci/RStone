# modules/server_counts.R - Bag counts: counting a bag, the bags table, the
# summary, bringing in existing counts, and the setup. Works on its own file
# (Settings, Bag counts); the records file is never touched from here.

setup_counts_server <- function(input, output, session, rv, shared) {
  cv <- reactiveValues(setup = NULL, data = NULL, editing = NULL, pending = NULL, last = NULL,
                       sig = "", draft = NULL, report = "", loaded_for = NULL)
  # The setup tables are drawn again whenever the draft changes, except after
  # a cell is edited: the table already shows the new value then.
  st_redraw <- reactiveVal(0)
  set_draft <- function(s, redraw = TRUE) { cv$draft <- s; if (redraw) st_redraw(isolate(st_redraw()) + 1) }
  notify_ok  <- function(msg) shared$notify_ok(msg)
  notify_err <- function(msg) shared$notify_err(msg)
  user <- function() isolate(rv$config$analyst %||% "")
  pcs <- function(n) sprintf("%s piece%s", format(n, big.mark = ","), if (n == 1) "" else "s")
  counts_on <- reactive(isTRUE(rv$config$counts))
  counts_path <- function() isolate(rv$config$counts_file %||% COUNTS_DEFAULT_FILE)
  setup_dir <- function() counts_setup_dir(counts_path())
  goto_count <- function() {
    shinydashboard::updateTabItems(session, "tabs", "counts")
    updateTabsetPanel(session, "counts_tabs", "count")
  }

  # ---------- loading ----------
  load_counts <- function() isolate({
    path <- counts_path()
    # a new setup starts with the schema's raw materials, when it has them
    sch <- rv$schema; raw <- NULL
    if (!is.null(sch) && "RAWMATERIAL" %in% sch$fields && length(o <- sch$OPTS$RAWMATERIAL) && all(ok_count_code(o)))
      raw <- data.frame(code = o, label = opt_label(sch, "RAWMATERIAL", o), stringsAsFactors = FALSE)
    ctx <- if (!is.null(sch)) context_from_schema(sch) else NULL
    if (!is.null(ctx)) { chk <- list(context = ctx, raw = data.frame(code = "x", label = "x"), cats = data.frame(code = "x", label = "x", group = ""), attrs = character())
                         if (length(setup_problems(chk))) ctx <- NULL }
    msg <- ensure_counts_setup(path, raw = raw, context = ctx)
    if (nzchar(msg)) { notify_err(msg); return(invisible()) }
    s <- tryCatch(read_setup(setup_dir()), error = function(e) { notify_err(paste("Bag counts setup:", conditionMessage(e))); NULL })
    if (is.null(s)) return(invisible())
    cv$setup <- s; set_draft(s)
    if (length(s$problems)) showModal(modalDialog(title = "Check the Bag counts setup", tags$ul(lapply(s$problems, tags$li)),
                                                  p("Fix it in Bag counts, Setup."), footer = modalButton("OK"), easyClose = TRUE))
    d <- load_bags(path, bag_cols(s))
    if (!is.null(attr(d, "load_error"))) showModal(modalDialog(title = "The counts file can't be read",
      p(class = "rs-err-text", sprintf("%s: %s.", path, attr(d, "load_error"))),
      p("RStone won't write to it until it can be read, so nothing in it is lost. After fixing it, reload this page."),
      footer = modalButton("OK"), easyClose = TRUE))
    cv$data <- d; cv$sig <- data_file_signature(path); cv$editing <- NULL
    cv$loaded_for <- path
  })
  shared$reload_counts <- function() if (isTRUE(isolate(rv$config$counts))) load_counts()
  shared$counts_bags <- reactive(if (counts_on()) cv$data else NULL)
  shared$counts_setup <- reactive(if (counts_on()) cv$setup else NULL)

  # Show or hide the menu item, and load the counts when switched on or when
  # the counts file changes.
  observe({
    on <- counts_on(); path <- rv$config$counts_file %||% COUNTS_DEFAULT_FILE
    session$sendCustomMessage("rstone_counts_menu", list(on = on))
    if (on && !identical(isolate(cv$loaded_for), path)) load_counts()
    if (!on && identical(isolate(input$tabs), "counts")) shinydashboard::updateTabItems(session, "tabs", "entry")
  })

  # Another window (or a colleague on a shared drive) saved: reload.
  observe({
    invalidateLater(3000)
    if (!counts_on()) return()
    s <- isolate(cv$setup); if (is.null(s)) return()
    path <- counts_path(); sig <- data_file_signature(path)
    if (identical(sig, isolate(cv$sig))) return()
    d <- tryCatch(read_bags(path, bag_cols(s)), error = function(e) NULL)
    if (is.null(d)) return()
    cv$sig <- sig; cv$data <- d
  })

  # The values a list field offers: its own list, then the schema question of
  # the same name and the values already in the records.
  field_choices <- function(s, f) {
    sch <- isolate(rv$schema); df <- isolate(rv$data)
    counts_choices(s, f, schema_options = if (!is.null(sch)) sch$OPTS[[f]] %||% character() else character(),
                   record_values = if (!is.null(df) && f %in% names(df)) as.character(df[[f]]) else character())
  }

  # ---------- the counting screen ----------
  # The bag fields and the grid are drawn again only when their layout changes
  # (fields, raw materials, categories), not when a value is added to a list,
  # so a bag being counted is never wiped by a setup update.
  layout <- reactiveVal(NULL)
  observe({ s <- cv$setup; if (is.null(s)) return()
    layout(list(s$context[, c("field", "label", "type", "carry", "key")], s$raw, s$cats, weights_on(s))) })
  output$cnt_ctx_ui <- renderUI({
    layout(); s <- isolate(cv$setup); if (is.null(s)) return(NULL)
    ctx <- s$context
    lapply(seq_len(nrow(ctx)), function(i) {
      f <- ctx$field[i]; id <- paste0("cnt_ctx_", f); lab <- ctx$label[i]
      cls <- paste("rc-ctx", if (yes(ctx$key[i])) "rc-key")
      inp <- if (ctx$type[i] == "list")
        selectizeInput(id, lab, choices = c("", field_choices(s, f)), width = "100%",
                       options = list(create = TRUE, createOnBlur = TRUE, persist = FALSE, placeholder = "type or pick"))
      else textInput(id, lab, width = "100%")
      div(class = cls, `data-field` = f, `data-type` = ctx$type[i], `data-carry` = if (yes(ctx$carry[i])) "1" else "0", inp)
    })
  })
  output$cnt_grid_ui <- renderUI({
    layout(); s <- isolate(cv$setup); if (is.null(s)) return(NULL)
    cats <- s$cats; g <- ifelse(nzchar(cats$group), cats$group, cats$label)
    runs <- rle(g); wraw <- weights_on(s)
    head1 <- tags$tr(tags$th(class = "rc-corner", rowspan = if (any(nzchar(cats$group))) 2 else 1, ""),
                     lapply(seq_along(runs$values), function(k) {
                       grp <- runs$values[k]; n <- runs$lengths[k]
                       if (n == 1 && !nzchar(cats$group[match(grp, g)])) tags$th(class = "rc-gh", rowspan = 2, grp)
                       else tags$th(class = "rc-gh", colspan = n, grp)
                     }),
                     tags$th(class = "rc-tot", rowspan = 2, "Total"),
                     if (wraw) tags$th(class = "rc-wh", rowspan = 2, "Weight (g)"))
    head2 <- if (any(nzchar(cats$group))) tags$tr(lapply(seq_len(nrow(cats)), function(j)
      if (nzchar(cats$group[j]) || runs$lengths[match(g[j], runs$values)] > 1) tags$th(class = "rc-sh", title = cats$code[j], cats$label[j])))
    rows <- lapply(seq_len(nrow(s$raw)), function(i) tags$tr(
      tags$th(class = "rc-rh", title = s$raw$code[i], s$raw$label[i]),
      lapply(seq_len(nrow(cats)), function(j)
        tags$td(tags$input(class = "rc-cell", type = "text", inputmode = "numeric", autocomplete = "off",
                           `data-r` = i - 1, `data-c` = j - 1, `data-code` = paste0(s$raw$code[i], "__", cats$code[j]),
                           `aria-label` = paste(s$raw$label[i], g[j], cats$label[j])))),
      tags$td(class = "rc-rt", `data-r` = i - 1, "0"),
      if (wraw) tags$td(tags$input(class = "rc-cellw", type = "text", inputmode = "decimal", autocomplete = "off",
                                   `data-raw` = s$raw$code[i], `aria-label` = paste("Weight of", s$raw$label[i])))))
    foot <- tags$tr(class = "rc-foot", tags$th("Total"),
                    lapply(seq_len(nrow(cats)), function(j) tags$td(class = "rc-ct", `data-c` = j - 1, "0")),
                    tags$td(class = "rc-gt", "0"), if (wraw) tags$td(class = "rc-wt", ""))
    groups <- lapply(unique(g), function(x) list(name = x, cols = which(g == x) - 1))
    tagList(div(class = "rc-gridwrap",
                tags$table(id = "rc_grid", class = "rc-grid", `data-groups` = as.character(jsonlite::toJSON(groups, auto_unbox = FALSE)),
                           tags$thead(head1, head2), tags$tbody(rows), tags$tfoot(foot))),
            tags$script(HTML("window.rcGridReady && window.rcGridReady();")))
  })
  output$cnt_mode_ui <- renderUI({
    if (is.null(cv$editing)) div(class = "rc-modeline", h4("New bag"),
                                 span(class = "rs-setting-note", "Bag number, Enter, then type the counts."))
    else div(class = "rc-modeline rc-editing", h4("Editing bag ", span(class = "rs-mono", cv$editing)),
             span(class = "rs-setting-note", "Save replaces it. Clear starts a new bag."))
  })
  output$cnt_last_ui <- renderUI({
    l <- cv$last; if (is.null(l)) return(p(class = "rs-empty", "Nothing saved yet in this session."))
    tagList(div(class = "rs-last-id", l$bag),
            div(class = "rs-last-when", paste(c(pcs(l$pieces), if (nzchar(l$weight)) paste(l$weight, "g")), collapse = " \u00b7 ")),
            div(class = "rs-btn-row", actionButton("cnt_last_edit", "Open it again", icon = icon("pen"))))
  })
  output$cnt_today_ui <- renderUI({
    d <- cv$data; s <- cv$setup; if (is.null(d) || is.null(s) || !nrow(d)) return(p(class = "rs-empty", "No bags yet."))
    today <- substr(d$UPDATED %||% "", 1, 10) == format(Sys.Date())
    tags$dl(class = "rs-stats", tags$dt("Bags"), tags$dd(sum(today, na.rm = TRUE)),
            tags$dt("Pieces"), tags$dd(format(sum(bag_pieces(d[today %in% TRUE, , drop = FALSE], s)), big.mark = ",")),
            tags$dt("All bags"), tags$dd(nrow(d)))
  })

  send_load <- function(row, editing) {
    s <- cv$setup
    cells <- lapply(stats::setNames(count_cols(s), sub("^N__", "", count_cols(s))), function(c) as_count(row[[c]] %||% 0))
    wts <- if (weights_on(s)) lapply(stats::setNames(weight_col(s$raw$code), s$raw$code), function(c) { v <- row[[c]]; if (blank(v %||% NA)) "" else v }) else list()
    ctx <- lapply(stats::setNames(s$context$field, s$context$field), function(f) { v <- row[[f]]; if (blank(v %||% NA)) "" else as.character(v) })
    cv$editing <- editing
    session$sendCustomMessage("rc_load", list(ctx = ctx, cells = cells, weights = wts,
      weight = if (blank(row$WEIGHT %||% NA)) "" else row$WEIGHT, notes = if (blank(row$NOTES %||% NA)) "" else row$NOTES))
  }
  open_bag <- function(key) {
    d <- cv$data; s <- cv$setup; h <- find_bag(d, key_field(s), key)
    if (!length(h)) { notify_err(sprintf("Bag %s isn't in the counts file.", key)); return() }
    send_load(as.list(d[h[1], , drop = FALSE]), key)
    goto_count()
  }
  observeEvent(input$cnt_last_edit, open_bag(cv$last$bag))
  observeEvent(input$cnt_cleared, { cv$editing <- NULL })

  # A save request from the browser: everything on screen, read at the moment of saving.
  observeEvent(input$cnt_save_bag, { cv$pending <- input$cnt_save_bag; cv$pending$ok <- character(); try_save() })
  unlock <- function() session$sendCustomMessage("rc_unlock", list())
  confirm <- function(id, title, body, yes_label = "Save anyway") {
    showModal(modalDialog(title = title, body, footer = tagList(
      actionButton("cnt_cnf_no", "Go back"), actionButton("cnt_cnf_yes", yes_label, class = "rs-primary")),
      easyClose = FALSE))
    session$sendCustomMessage("rstone_focus_modal", list())
    cv$pending$asking <- id
  }
  observeEvent(input$cnt_cnf_no, { removeModal(); cv$pending <- NULL; unlock() })
  observeEvent(input$cnt_cnf_yes, { removeModal(); p <- cv$pending; if (is.null(p)) return()
    cv$pending$ok <- c(p$ok, p$asking); try_save() })
  observeEvent(input$cnt_dup_choice, {
    removeModal(); p <- cv$pending; if (is.null(p)) return()
    ch <- input$cnt_dup_choice$v
    if (ch == "open") { cv$pending <- NULL; unlock(); open_bag(p$dupkey); return() }
    if (ch == "cancel") { cv$pending <- NULL; unlock(); return() }
    cv$pending$mode <- ch; try_save()
  })

  try_save <- function() {
    p <- cv$pending; s <- cv$setup; d <- cv$data
    if (is.null(p) || is.null(s)) return()
    fail <- function(msg) { notify_err(msg); cv$pending <- NULL; unlock(); session$sendCustomMessage("rstone_error_sound", list()) }
    key <- key_field(s); ctx <- p$ctx %||% list()
    get_ctx <- function(f) trimws(as.character(ctx[[f]] %||% ""))
    rec <- list()
    for (i in seq_len(nrow(s$context))) {
      f <- s$context$field[i]; v <- get_ctx(f); rec[[f]] <- if (nzchar(v)) v else NA_character_
      if (yes(s$context$required[i]) && !nzchar(v)) return(fail(sprintf("%s is required.", s$context$label[i])))
      if (nzchar(v) && nzchar(s$context$pattern[i]) && !grepl(s$context$pattern[i], v, perl = TRUE))
        return(fail(sprintf("%s '%s' doesn't match the pattern %s.", s$context$label[i], v, s$context$pattern[i])))
      if (nzchar(v) && s$context$type[i] == "number" && is.na(as_weight(v)))
        return(fail(sprintf("%s must be a number.", s$context$label[i])))
    }
    newvals <- list()
    for (f in s$context$field[s$context$type == "list"]) { v <- get_ctx(f); if (nzchar(v) && !v %in% field_choices(s, f)) newvals[[f]] <- v }
    if (length(newvals) && !"newvals" %in% p$ok)
      return(confirm("newvals", "A new value",
        tagList(p("Not in the list yet, and not used in your records:"), tags$ul(lapply(names(newvals), function(f)
          tags$li(tags$b(paste0(s$context$label[s$context$field == f], ":")), " ", tags$span(class = "rs-mono", newvals[[f]])))),
          p("Add it to the list and save? If it's a spelling variant of an existing value, go back and pick that one.")),
        "Add and save"))
    cells <- p$cells %||% list(); total <- 0
    for (cc in count_cols(s)) {
      v <- trimws(as.character(cells[[sub("^N__", "", cc)]] %||% ""))
      if (nzchar(v) && !grepl("^[0-9]+$", v)) return(fail(sprintf("'%s' isn't a whole number.", v)))
      n <- if (nzchar(v)) as.integer(v) else 0L
      rec[[cc]] <- if (n > 0) as.character(n) else NA_character_; total <- total + n
    }
    wsum <- 0; anyw <- FALSE; wzero <- character()
    if (weights_on(s)) for (r in s$raw$code) {
      v <- trimws(as.character(p$weights[[r]] %||% "")); w <- as_weight(v)
      if (nzchar(v) && (is.na(w) || w < 0)) return(fail(sprintf("The weight '%s' isn't a number.", v)))
      rec[[weight_col(r)]] <- if (nzchar(v)) fmt_weight(w) else NA_character_
      if (!is.na(w)) { wsum <- wsum + w; anyw <- TRUE }
      n_r <- sum(vapply(count_col(r, s$cats$code), function(cc) as_count(rec[[cc]] %||% 0), integer(1)))
      if (!is.na(w) && w > 0 && n_r == 0)
        wzero <- c(wzero, sprintf("%s: %s g", s$raw$label[s$raw$code == r], fmt_weight(w)))
    }
    wv <- trimws(as.character(p$weight %||% "")); w <- as_weight(wv)
    if (nzchar(wv) && (is.na(w) || w < 0)) return(fail(sprintf("The bag weight '%s' isn't a number.", wv)))
    if (!nzchar(wv) && anyw) { w <- wsum; wv <- fmt_weight(wsum) }
    rec$WEIGHT <- if (nzchar(wv)) fmt_weight(w) else NA_character_
    rec$NOTES <- if (nzchar(trimws(p$notes %||% ""))) trimws(p$notes) else NA_character_
    rec$ANALYST <- user()
    if (length(wzero) && !"wzero" %in% p$ok)
      return(confirm("wzero", "A weight without pieces",
        tagList(p("A weight is entered for a raw material that has no pieces counted:"), tags$ul(lapply(wzero, tags$li)),
                p("Check that row of the grid (the count may be in the wrong row), or save anyway."))))
    if (total == 0 && !"zero" %in% p$ok)
      return(confirm("zero", "No pieces counted", p("This bag has no pieces counted. Save it anyway (for example, to record that the bag had no lithics)?")))
    if (!nzchar(wv) && yes(s$project$ask_weight) && !"noweight" %in% p$ok)
      return(confirm("noweight", "No weight", p("No bag weight is entered. Save without it?")))
    if (anyw && nzchar(trimws(p$weight %||% "")) && abs(wsum - w) > 0.05 && !"wmismatch" %in% p$ok)
      return(confirm("wmismatch", "Weights don't add up",
                     p(sprintf("The raw material weights add up to %s g, but the bag weight is %s g. Save anyway?", fmt_weight(wsum), fmt_weight(w)))))
    bag <- rec[[key]]; editing <- cv$editing
    mode <- p$mode %||% (if (!is.null(editing)) "edit" else "new")
    if (mode == "new" && length(find_bag(d, key, bag))) {
      h <- find_bag(d, key, bag)[1]
      cv$pending$dupkey <- bag
      pick <- function(v) sprintf("Shiny.setInputValue('cnt_dup_choice', {v:'%s', t:Date.now()}, {priority:'event'})", v)
      showModal(modalDialog(title = sprintf("Bag %s is already saved", bag),
        p(sprintf("Saved %s with %s%s.", d$UPDATED[h] %||% "", pcs(bag_pieces(d[h, , drop = FALSE], s)),
                  if (!blank(d$WEIGHT[h])) paste0(", ", d$WEIGHT[h], " g") else "")),
        p("What would you like to do with the counts on screen?"),
        footer = tagList(
          tags$button(type = "button", class = "btn btn-default", onclick = pick("cancel"), "Go back"),
          tags$button(type = "button", class = "btn btn-default", onclick = pick("open"), "Open the saved bag"),
          tags$button(type = "button", class = "btn btn-default", onclick = pick("replace"), "Replace it"),
          tags$button(type = "button", class = "btn rs-primary", onclick = pick("add"), "Add these counts to it")),
        easyClose = FALSE))
      return()
    }
    # add new list values to the setup first
    if (length(newvals)) {
      s2 <- s; for (f in names(newvals)) { i <- which(s2$context$field == f)
        s2$context$options[i] <- paste(c(list_options(s2, f), newvals[[f]]), collapse = "|") }
      ok <- tryCatch({ write_setup(s2, setup_dir()); TRUE }, error = function(e) { fail(paste("Could not add the value to the setup:", conditionMessage(e))); FALSE })
      if (!ok) return()
      cv$setup <- s2; set_draft(s2)
      for (f in names(newvals)) updateSelectizeInput(session, paste0("cnt_ctx_", f), choices = c("", field_choices(s2, f)), selected = newvals[[f]])
      audit("bag counts setup", "", user(), paste("added to the list of", paste(names(newvals), unlist(newvals), sep = ": ", collapse = ", ")))
    }
    old <- if (mode %in% c("replace", "add")) { h <- find_bag(d, key, bag); if (length(h)) row_json(d[h[1], ]) else "" }
           else if (mode == "edit") { h <- find_bag(d, key, editing); if (length(h)) row_json(d[h[1], ]) else "" } else ""
    res <- modify_bags(counts_path(), bag_cols(cv$setup), function(cur) op_save_bag(cur, rec, cv$setup, mode, original = editing))
    if (!res$ok) {
      if (!is.null(res$data)) cv$data <- res$data
      rv$save_status <- list(ok = FALSE, time = Sys.time())
      return(fail(res$msg))
    }
    cv$data <- res$data; cv$sig <- data_file_signature(counts_path())
    audit(c(new = "bag saved", edit = "bag edited", replace = "bag replaced", add = "counts added to bag")[[mode]], bag, user(),
          paste0(pcs(total), if (nzchar(old)) paste(" | before:", old) else ""))
    h <- find_bag(res$data, key, bag)[1]
    cv$last <- list(bag = bag, pieces = bag_pieces(res$data[h, , drop = FALSE], cv$setup), weight = res$data$WEIGHT[h] %||% "")
    if (is.na(cv$last$weight)) cv$last$weight <- ""
    cv$editing <- NULL; cv$pending <- NULL
    carry <- list(); for (i in seq_len(nrow(s$context))) if (yes(s$context$carry[i])) carry[[s$context$field[i]]] <- get_ctx(s$context$field[i])
    nxt <- if (yes(s$project$next_bag)) next_bag(bag) else ""
    if (nzchar(nxt) && length(find_bag(res$data, key, nxt))) nxt <- ""
    verb <- c(new = "Saved", edit = "Saved changes to", replace = "Replaced", add = "Added counts to")[[mode]]
    session$sendCustomMessage("rc_saved", list(carry = carry, key = key, nxt = nxt))
    session$sendCustomMessage("rstone_saved", list(what = paste(verb, "bag"), id = bag))
    rv$save_status <- list(ok = TRUE, time = Sys.time())
  }

  # ---------- bags ----------
  bags_view <- reactive({
    d <- cv$data; s <- cv$setup; if (is.null(d) || is.null(s)) return(data.frame())
    rt <- raw_totals(d, s); rt <- rt[, colSums(rt) > 0, drop = FALSE]
    names(rt) <- s$raw$label[match(names(rt), s$raw$code)]
    out <- data.frame(d[, s$context$field, drop = FALSE], Pieces = bag_pieces(d, s), rt,
                      `Weight (g)` = as_weight(d$WEIGHT), Notes = d$NOTES, Analyst = d$ANALYST, Updated = d$UPDATED,
                      check.names = FALSE, stringsAsFactors = FALSE)
    names(out)[seq_len(nrow(s$context))] <- s$context$label
    out
  })
  output$cnt_bags_tbl <- DT::renderDT({
    v <- bags_view()
    if (!nrow(v)) return(DT::datatable(data.frame(Message = "No bags yet. Count one in the Count tab, or bring in your existing counts."),
                                       rownames = FALSE, options = list(dom = "t")))
    DT::datatable(v, rownames = FALSE, selection = "single",
                  options = list(pageLength = 25, scrollX = TRUE, order = list(list(ncol(v) - 1, "desc")),
                                 columnDefs = list(list(targets = 0, className = "rs-mono"))))
  })
  output$cnt_bags_sum <- renderText({
    v <- bags_view(); if (!nrow(v)) return("")
    i <- input$cnt_bags_tbl_rows_all %||% seq_len(nrow(v)); i <- i[i <= nrow(v)]
    sprintf("%d of %d bags \u00b7 %s pieces \u00b7 %s g", length(i), nrow(v), format(sum(v$Pieces[i]), big.mark = ","),
            fmt_weight(sum(v$`Weight (g)`[i], na.rm = TRUE)))
  })
  selected_bag <- reactive({
    i <- input$cnt_bags_tbl_rows_selected; d <- cv$data; s <- cv$setup
    if (is.null(i) || is.null(d) || i > nrow(d)) return(NULL)
    d[[key_field(s)]][i]
  })
  observeEvent(input$cnt_bag_edit, { b <- selected_bag(); if (is.null(b)) { notify_err("Click a bag in the table first."); return() }; open_bag(b) })
  observeEvent(input$cnt_bag_delete, {
    b <- selected_bag(); if (is.null(b)) { notify_err("Click a bag in the table first."); return() }
    showModal(modalDialog(title = sprintf("Delete bag %s?", b),
      p("The bag and its counts are removed from the counts file. Its values are kept in the audit log, and the file is backed up first."),
      footer = tagList(modalButton("Cancel"), actionButton("cnt_bag_delete_ok", "Delete", icon = icon("trash"), class = "rs-danger-solid")),
      easyClose = TRUE))
  })
  observeEvent(input$cnt_bag_delete_ok, {
    removeModal(); b <- selected_bag(); s <- cv$setup; d <- cv$data; if (is.null(b)) return()
    h <- find_bag(d, key_field(s), b); old <- if (length(h)) row_json(d[h[1], ]) else ""
    res <- modify_bags(counts_path(), bag_cols(s), function(cur) op_delete_bag(cur, s, b))
    if (!res$ok) { notify_err(res$msg); return() }
    cv$data <- res$data; cv$sig <- data_file_signature(counts_path()); audit("bag deleted", b, user(), old)
    if (identical(cv$editing, b)) { cv$editing <- NULL; session$sendCustomMessage("rc_clear", list()) }
    notify_ok(sprintf("Deleted bag %s.", b))
  })
  observeEvent(input$cnt_bag_replace, {
    s <- cv$setup; if (is.null(s)) return()
    flds <- setdiff(s$context$field, key_field(s))
    showModal(modalDialog(title = "Replace a value in every bag",
      p("For example, to change every layer written III a to IIIa."),
      selectInput("cnt_rep_field", "Field:", choices = stats::setNames(flds, s$context$label[match(flds, s$context$field)])),
      uiOutput("cnt_rep_from_ui"), textInput("cnt_rep_to", "Replace with:"),
      footer = tagList(modalButton("Cancel"), actionButton("cnt_rep_ok", "Replace", class = "rs-primary")),
      easyClose = TRUE))
  })
  output$cnt_rep_from_ui <- renderUI({
    f <- input$cnt_rep_field; d <- cv$data; if (is.null(f) || is.null(d)) return(NULL)
    vals <- sort(unique(d[[f]][!blank(d[[f]])]))
    selectInput("cnt_rep_from", "Value to replace:", choices = stats::setNames(vals, sprintf("%s (%d bags)", vals, vapply(vals, function(v) sum(d[[f]] == v, na.rm = TRUE), 1L))))
  })
  observeEvent(input$cnt_rep_ok, {
    f <- input$cnt_rep_field; from <- input$cnt_rep_from; to <- trimws(input$cnt_rep_to %||% "")
    if (is.null(from) || !nzchar(to)) { notify_err("Choose the value and what to replace it with."); return() }
    removeModal(); s <- cv$setup
    n <- sum(cv$data[[f]] == from, na.rm = TRUE)
    res <- modify_bags(counts_path(), bag_cols(s), function(cur) op_replace_value(cur, f, from, to))
    if (!res$ok) { notify_err(res$msg); return() }
    cv$data <- res$data; cv$sig <- data_file_signature(counts_path())
    audit("bag counts value replaced", "", user(), sprintf("%s: %s -> %s in %d bags", f, from, to, n))
    if (identical(s$context$type[s$context$field == f], "list") && !to %in% list_options(s, f)) {
      s2 <- s; i <- which(s2$context$field == f); s2$context$options[i] <- paste(c(list_options(s2, f), to), collapse = "|")
      if (isTRUE(tryCatch({ write_setup(s2, setup_dir()); TRUE }, error = function(e) FALSE))) { cv$setup <- s2; set_draft(s2) }
    }
    notify_ok(sprintf("Replaced %s with %s in %d bags.", from, to, n))
  })

  # ---------- summary ----------
  # The table is made by counts_table() (counts_helpers.R), the same code the
  # report and the exported script use, so what's shown here is what they get.
  with_records <- reactive(isTRUE(input$cnt_sum_records) && !is.null(rv$data) && nrow(rv$data) > 0)
  output$cnt_sum_records_ui <- renderUI({
    s <- cv$setup; df <- rv$data; if (is.null(s) || is.null(df)) return(NULL)
    sc <- shared_columns(s, names(df))
    if (!length(sc)) return(p(class = "rs-setting-note",
      "To see counted and recorded pieces together, give a bag field or a category attribute the name of a schema question (Setup, Match your schema)."))
    tagList(checkboxInput("cnt_sum_records", sprintf("Add the %d pieces recorded one by one", nrow(df)), isolate(input$cnt_sum_records) %||% FALSE),
            if (isTRUE(input$cnt_sum_records)) p(class = "rs-setting-note", paste0(
              "Together, the totals can only use what counted and recorded pieces share: ",
              paste(col_label(s, sc), collapse = ", "), ", and whether a piece was counted or recorded.")))
  })
  # What to call a column: the bag field's label, or the schema question's
  # for a category attribute that is one.
  by_label <- function(s, x) {
    sch <- rv$schema
    vapply(x, function(f) {
      if (f %in% s$context$field) return(s$context$label[match(f, s$context$field)])
      if (f == "RAWMATERIAL") return("Raw material")
      if (f == "CATEGORY") return("Category")
      if (f == "RECORDING") return("Recording (counted or recorded)")
      if (!is.null(sch) && f %in% sch$fields) return(prompt_label(sch$PROMPTS[[f]] %||% f))
      f
    }, "", USE.NAMES = FALSE)
  }
  col_label <- function(s, x) tolower(by_label(s, x))
  observe({
    s <- cv$setup; if (is.null(s)) return()
    both <- with_records()
    cols <- if (both) c(shared_columns(s, names(rv$data)), "RECORDING") else c(s$context$field, "RAWMATERIAL", "CATEGORY", s$attrs)
    ch <- stats::setNames(cols, by_label(s, cols))
    sel <- intersect(isolate(input$cnt_sum_by) %||% "RAWMATERIAL", ch)
    if (!length(sel)) sel <- if ("RAWMATERIAL" %in% ch) "RAWMATERIAL" else unname(ch[1])
    if (both && !"RECORDING" %in% sel) sel <- c(sel, "RECORDING")
    updateSelectizeInput(session, "cnt_sum_by", choices = ch, selected = sel)
  })
  output$cnt_sum_filters <- renderUI({
    s <- cv$setup; d <- cv$data; if (is.null(s) || is.null(d)) return(NULL)
    fl <- setdiff(s$context$field, key_field(s))
    lapply(fl, function(f) { vals <- sort(unique(c(d[[f]][!blank(d[[f]])],
                                                  if (with_records() && f %in% names(rv$data)) rv$data[[f]][!blank(rv$data[[f]])])))
      selectizeInput(paste0("cnt_sf_", f), paste0("Only ", tolower(s$context$label[s$context$field == f]), ":"), choices = vals,
                     selected = isolate(input[[paste0("cnt_sf_", f)]]), multiple = TRUE, width = "100%",
                     options = list(placeholder = "all")) })
  })
  # What the table is: the choices on screen, with the schema's names and
  # labels for the questions the counts share with the records.
  sum_spec <- reactive({
    s <- cv$setup; req(s)
    sch <- rv$schema
    by <- input$cnt_sum_by %||% character()
    filters <- list()
    for (f in setdiff(s$context$field, key_field(s))) { v <- input[[paste0("cnt_sf_", f)]]; if (length(v)) filters[[f]] <- as.character(v) }
    labels <- character(); value_labels <- list()
    if (!is.null(sch)) for (b in intersect(by, c(s$attrs, "RAWMATERIAL", s$context$field))) {
      if (b %in% s$attrs && b %in% sch$fields) labels[[b]] <- prompt_label(sch$PROMPTS[[b]] %||% b)
      if (b %in% sch$fields && length(sch$OPTS[[b]])) {
        vl <- stats::setNames(opt_label(sch, b, sch$OPTS[[b]]), sch$OPTS[[b]])
        vl <- vl[vl != names(vl)]
        if (length(vl)) value_labels[[b]] <- vl
      }
    }
    counts_table_spec(by, records = with_records(), filters = filters, layout = input$cnt_sum_layout %||% "long",
                      labels = labels, value_labels = value_labels, counts_file = counts_path())
  })
  current_cn <- reactive({
    s <- cv$setup; d <- cv$data; req(s, d)
    RS_COUNTS_ENV$counts_data(d, s$context, s$raw, s$cats, weigh_raw = s$project$weight_by_rawmaterial %||% "no")
  })
  sum_result <- reactive(run_counts_table(sum_spec(), as.data.frame(rv$data %||% data.frame(), stringsAsFactors = FALSE), current_cn()))
  output$cnt_sum_tbl <- DT::renderDT({
    r <- sum_result()
    if (!is.null(r$error)) return(DT::datatable(data.frame(Message = r$error), rownames = FALSE, options = list(dom = "t")))
    t <- r$table; if (is.null(t) || !nrow(t)) return(DT::datatable(data.frame(Message = "No pieces to show yet."), rownames = FALSE, options = list(dom = "t")))
    dt <- DT::datatable(t, rownames = FALSE, selection = "none",
                        options = list(dom = if (nrow(t) > 15) "tip" else "t", pageLength = 15, ordering = FALSE, scrollX = TRUE))
    DT::formatStyle(dt, 1, target = "row", fontWeight = DT::styleEqual("Total", "bold"))
  })
  chart_spec <- reactive(modifyList(sum_spec(), list(chart = length(sum_spec()$by) > 0, layout = "long",
                                                     percent = identical(input$cnt_sum_pct, "percent"))))
  output$cnt_sum_plot <- renderPlot({
    spec <- chart_spec()
    if (!length(spec$by)) return(draw_plot(message_plot("Choose what to total by.")))
    r <- run_counts_table(spec, as.data.frame(rv$data %||% data.frame(), stringsAsFactors = FALSE), current_cn())
    if (!is.null(r$error) || is.null(r$plot)) return(draw_plot(message_plot(r$error %||% "No pieces to show yet.")))
    draw_plot(r$plot)
  })
  output$cnt_sum_dl <- downloadHandler(function() sprintf("counts_summary_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
                                       function(f) { t <- sum_result()$table; if (is.null(t)) t <- data.frame(Message = sum_result()$error %||% "No table")
                                                     utils::write.csv(t, f, row.names = FALSE, fileEncoding = "UTF-8", na = "") })
  # The table or the chart, as it is set up now, to the Report builder.
  capture <- function(chart) {
    r <- sum_result(); spec <- if (chart) chart_spec() else sum_spec(); s <- cv$setup
    if (!is.null(r$error)) { notify_err(r$error); return() }
    if (is.null(r$table) || !nrow(r$table)) { notify_err("There's nothing in the table to add yet."); return() }
    if (chart && !length(spec$by)) { notify_err("Choose what to total by first: the chart needs it."); return() }
    name_of <- function(x) { if (x %in% names(spec$labels)) return(spec$labels[[x]])
      l <- c(stats::setNames(s$context$label, s$context$field), RAWMATERIAL = "raw material", CATEGORY = "category", RECORDING = "recording")
      if (x %in% names(l)) l[[x]] else x }
    title <- counts_table_title(modifyList(spec, list(by = setdiff(spec$by, "RECORDING"))), name_of)
    if (chart && spec$percent) title <- sub("^Pieces", "Proportions of pieces", title)
    rv$captured_plots[[length(rv$captured_plots) + 1]] <- normalize_captured_entry(list(
      id = new_capture_id(), label = title, type = "counts", cspec = spec, created = Sys.time(), include = TRUE))
    tryCatch(save_captured(rv$captured_plots), error = function(e) log_warn(paste("save_captured:", e$message)))
    notify_ok(sprintf("Added to the report: %s. Explore & check, Report builder, has it.", title))
  }
  observeEvent(input$cnt_sum_capture, capture(FALSE))
  observeEvent(input$cnt_sum_capture_chart, capture(TRUE))
  output$cnt_sum_captured <- renderText({
    its <- Filter(function(it) identical(it$type, "counts"), rv$captured_plots)
    nc <- sum(vapply(its, function(it) isTRUE(it$cspec$chart), logical(1))); nt <- length(its) - nc
    if (!length(its)) return("")
    paste0("The report has ", paste(c(if (nt) sprintf("%d table%s", nt, if (nt == 1) "" else "s"),
                                      if (nc) sprintf("%d chart%s", nc, if (nc == 1) "" else "s")), collapse = " and "),
           " from Bag counts.")
  })

  # ---------- Export & Git ----------
  output$cnt_export_box <- renderUI({
    if (!counts_on()) return(NULL)
    box(width = 12, title = "Bag counts", status = "primary", solidHeader = TRUE,
        p("One row per piece, with an ID, the bag fields, the raw material and the attributes of its category: ",
          "the table to put next to your records."),
        radioButtons("cnt_exp_case", "Column names:", inline = TRUE,
                     choices = c("As in RStone (BAGNUMBER, RAWMATERIAL\u2026)" = "upper", "Lower case" = "lower"),
                     selected = isolate(input$cnt_exp_case) %||% "upper"),
        div(class = "rs-stack",
          downloadButton("cnt_dl_pieces", "One row per piece (CSV)", class = "rs-primary"),
          downloadButton("cnt_dl_counts", "Counts per bag, raw material and category"),
          downloadButton("cnt_dl_byraw", "Counts and weights per bag and raw material"),
          downloadButton("cnt_dl_bags", "Bags as stored (one row per bag)")),
        tags$details(class = "rc-merge", tags$summary("Putting counts and records together in R"),
                     tags$pre(class = "rs-code", textOutput("cnt_merge_code", inline = TRUE))))
  })
  case_fn <- function(df) { if (identical(input$cnt_exp_case, "lower")) names(df) <- tolower(names(df)); df }
  stamp <- function(x) sprintf("%s_%s_%s.csv", .slug(rv$config$site_name %||% "rstone"), x, format(Sys.time(), "%Y%m%d_%H%M"))
  output$cnt_dl_pieces <- downloadHandler(function() stamp("counts_pieces"), function(f) readr::write_csv(case_fn(bags_pieces(cv$data, cv$setup)), f, na = ""))
  output$cnt_dl_counts <- downloadHandler(function() stamp("counts_long"), function(f) readr::write_csv(case_fn(bags_counts_long(cv$data, cv$setup)), f, na = ""))
  output$cnt_dl_byraw  <- downloadHandler(function() stamp("counts_by_rawmaterial"), function(f) readr::write_csv(case_fn(bags_by_raw(cv$data, cv$setup)), f, na = ""))
  output$cnt_dl_bags   <- downloadHandler(function() stamp("counts_bags"), function(f) readr::write_csv(cv$data, f, na = ""))
  output$cnt_merge_code <- renderText({
    s <- cv$setup; if (is.null(s)) return("")
    low <- identical(input$cnt_exp_case, "lower"); nm <- function(x) if (low) tolower(x) else x
    rec <- rv$config$database_file %||% "data/data.csv"
    by <- shared_columns(s, names(rv$data %||% data.frame()))
    by <- if (length(by)) nm(by[seq_len(min(2, length(by)))]) else nm("RAWMATERIAL")
    paste0("library(dplyr)\n\n",
           "records <- readr::read_csv(\"", rec, "\", col_types = readr::cols(.default = \"c\"))\n",
           "counts  <- readr::read_csv(\"counts_pieces_YYYYMMDD_HHMM.csv\", col_types = readr::cols(.default = \"c\"))\n\n",
           "# the counted pieces get the same columns as the recorded ones\n",
           "all <- bind_rows(records |> mutate(RECORDING = \"Recorded\"),\n",
           "                 counts  |> mutate(RECORDING = \"Counted\"))\n\n",
           "# pieces by ", paste(by, collapse = " and "), ", both kinds together\n",
           "all |> count(", paste(c(by, "RECORDING"), collapse = ", "), ")\n")
  })

  # ---------- bringing in counts ----------
  imp_tbl <- reactive({
    fi <- input$cnt_imp_file; if (is.null(fi)) return(NULL)
    tryCatch(read_table_file(fi$name, fi$datapath, input$cnt_imp_sheet),
             error = function(e) { notify_err(sprintf("Can't read %s: %s", fi$name, conditionMessage(e))); NULL })
  })
  output$cnt_imp_map_ui <- renderUI({
    fi <- input$cnt_imp_file; t <- imp_tbl(); s <- cv$setup; if (is.null(t) || is.null(s)) return(NULL)
    sh <- excel_sheets_of(fi$name, fi$datapath); cols <- names(t); choices <- c("(none)" = "", cols)
    guess <- function(f) switch(f, BAGNUMBER = guess_col(cols, c("bagnumber", "bag", "bagno", "bagid")),
                                SQUARE = guess_col(cols, c("square", "sq")),
                                LAYER = guess_col(cols, c("layer", "unit", "su", "member")),
                                UNIT = guess_col(cols, c("unit", "member", "layer", "su")),
                                RAWMATERIAL = guess_col(cols, c("rawmaterial", "raw", "rawmat", "material")),
                                CATEGORY = guess_col(cols, c("category", "cat", "class")), guess_col(cols, tolower(f)))
    tagList(if (length(sh)) selectInput("cnt_imp_sheet", "Sheet:", choices = sh, selected = if (isTRUE(input$cnt_imp_sheet %in% sh)) input$cnt_imp_sheet else sh[1]),
            div(class = "rc-mapgrid", lapply(c(s$context$field, "RAWMATERIAL", "CATEGORY"), function(f)
              selectInput(paste0("cnt_im_", f), c(stats::setNames(s$context$label, s$context$field), RAWMATERIAL = "Raw material", CATEGORY = "Category")[[f]],
                          choices = choices, selected = guess(f)))))
  })
  imp_result <- reactive({
    t <- imp_tbl(); s <- cv$setup; if (is.null(t) || is.null(s)) return(NULL)
    tg <- c(s$context$field, "RAWMATERIAL", "CATEGORY")
    map <- lapply(stats::setNames(tg, tg), function(f) input[[paste0("cnt_im_", f)]] %||% "")
    r <- tryCatch(c(import_pieces(t, map, s), list(map = map)), error = function(e) list(error = conditionMessage(e)))
    # values already used in the records, or options of the schema, aren't new
    if (is.null(r$error)) for (f in names(r$report$new_values)) r$report$new_values[[f]] <- setdiff(r$report$new_values[[f]], field_choices(s, f))
    r
  })
  report_text <- function(r, d, s) {
    rp <- r$report; key <- key_field(s)
    already <- sum(r$bags[[key]] %in% d[[key]])
    lines <- c(sprintf("%d pieces in %d bags%s.", rp$imported_pieces, rp$bags,
                       if (rp$skipped_blank) sprintf(" (%d row%s without a bag, raw material or category left out)", rp$skipped_blank, if (rp$skipped_blank == 1) "" else "s") else ""),
               if (already) sprintf("%d of these bags are already saved.", already),
               if (length(rp$unknown_raw)) paste("Raw materials not in the setup:", paste(rp$unknown_raw, collapse = ", ")),
               if (length(rp$unknown_cat)) paste("Categories not in the setup:", paste(rp$unknown_cat, collapse = ", ")),
               unlist(lapply(names(rp$new_values), function(f) if (length(rp$new_values[[f]])) sprintf("%s values not in the list: %s", f, paste(rp$new_values[[f]], collapse = ", ")))),
               if (nrow(rp$conflicts)) c("Bags with more than one value (the first is used; check these):",
                                         sprintf("  %s  %s: %s", rp$conflicts$bag, rp$conflicts$field, rp$conflicts$values)))
    paste(lines, collapse = "\n")
  }
  output$cnt_imp_preview <- renderUI({
    r <- imp_result(); if (is.null(r)) return(NULL)
    if (!is.null(r$error)) return(div(class = "rs-banner danger", r$error))
    tags$pre(class = "rs-code rc-report", report_text(r, cv$data, cv$setup))
  })
  observeEvent(input$cnt_imp_go, {
    r <- imp_result(); s <- cv$setup
    if (is.null(r)) { notify_err("Choose a file first."); return() }
    if (!is.null(r$error)) { notify_err(r$error); return() }
    rp <- r$report
    if ((length(rp$unknown_raw) || length(rp$unknown_cat)) && !isTRUE(input$cnt_imp_addlist)) {
      notify_err("Some raw materials or categories aren't in the setup. Tick 'Add new ...' or add them in Setup first."); return() }
    s2 <- s
    if (isTRUE(input$cnt_imp_addlist)) {
      for (rc in rp$unknown_raw) s2$raw <- rbind(s2$raw, data.frame(code = rc, label = rc, stringsAsFactors = FALSE)[, names(s2$raw)])
      t <- imp_tbl()
      for (cc in rp$unknown_cat) {
        row <- as.list(stats::setNames(rep("", ncol(s2$cats)), names(s2$cats))); row$code <- cc; row$label <- cc
        for (a in s2$attrs) { col <- names(t)[tolower(names(t)) == tolower(a)]
          if (length(col)) { v <- unique(t[[col[1]]][trimws(t[[r$map$CATEGORY]]) == cc]); v <- v[!is.na(v) & v != "NA"]; if (length(v)) row[[a]] <- v[1] } }
        s2$cats <- rbind(s2$cats, as.data.frame(row, stringsAsFactors = FALSE)[, names(s2$cats)])
      }
      for (f in names(rp$new_values)) if (length(rp$new_values[[f]])) {
        i <- which(s2$context$field == f); s2$context$options[i] <- paste(c(list_options(s2, f), rp$new_values[[f]]), collapse = "|") }
    }
    if (!identical(s2, s)) {
      ok <- tryCatch({ write_setup(s2, setup_dir()); TRUE }, error = function(e) { notify_err(paste("Setup not updated:", conditionMessage(e))); FALSE })
      if (!ok) return()
      s2 <- read_setup(setup_dir()); cv$setup <- s2; set_draft(s2)
    }
    res <- modify_bags(counts_path(), bag_cols(s2), function(cur) merge_imported(cur, r$bags, s2, input$cnt_imp_mode, user()))
    if (!res$ok) { notify_err(res$msg); return() }
    n <- attr(res$data, "merge_counts"); attr(res$data, "merge_counts") <- NULL
    cv$data <- res$data; cv$sig <- data_file_signature(counts_path())
    audit("bag counts imported", "", user(), sprintf("%s: %d bags added, %d replaced, %d added to, %d skipped", input$cnt_imp_file$name, n[["added"]], n[["replaced"]], n[["added_to"]], n[["skipped"]]))
    cv$report <- paste0(sprintf("Brought in %s: %d bags added, %d replaced, %d added to, %d skipped.\n\n", input$cnt_imp_file$name,
                                n[["added"]], n[["replaced"]], n[["added_to"]], n[["skipped"]]), report_text(r, d = cv$data[0, ], s2))
    notify_ok(sprintf("Brought in the counts: %d bags added.", n[["added"]]))
  })
  w_tbl <- reactive({ fi <- input$cnt_w_file; if (is.null(fi)) return(NULL)
    tryCatch(read_table_file(fi$name, fi$datapath, input$cnt_w_sheet),
             error = function(e) { notify_err(sprintf("Can't read %s: %s", fi$name, conditionMessage(e))); NULL }) })
  output$cnt_w_map_ui <- renderUI({
    fi <- input$cnt_w_file; t <- w_tbl(); if (is.null(t)) return(NULL); cols <- names(t); sh <- excel_sheets_of(fi$name, fi$datapath)
    tagList(if (length(sh)) selectInput("cnt_w_sheet", "Sheet:", choices = sh, selected = if (isTRUE(input$cnt_w_sheet %in% sh)) input$cnt_w_sheet else sh[1]),
            div(class = "rc-mapgrid",
                selectInput("cnt_w_bag", "Bag", choices = c("(none)" = "", cols), selected = guess_col(cols, c("bagnumber", "bag", "bagno"))),
                selectInput("cnt_w_weight", "Weight (g)", choices = c("(none)" = "", cols), selected = guess_col(cols, c("weight", "weightg", "wt", "mass"))),
                selectInput("cnt_w_notes", "Notes", choices = c("(none)" = "", cols), selected = guess_col(cols, c("notes", "note", "comments", "remarks")))))
  })
  observeEvent(input$cnt_w_go, {
    t <- w_tbl(); s <- cv$setup
    if (is.null(t) || !nzchar(input$cnt_w_bag %||% "")) { notify_err("Choose a file and its bag column."); return() }
    res <- modify_bags(counts_path(), bag_cols(s), function(cur) import_weights(cur, t, s, input$cnt_w_bag, input$cnt_w_weight %||% "", input$cnt_w_notes %||% "", isTRUE(input$cnt_w_overwrite)))
    if (!res$ok) { notify_err(res$msg); return() }
    wr <- attr(res$data, "weights_report"); attr(res$data, "weights_report") <- NULL
    cv$data <- res$data; cv$sig <- data_file_signature(counts_path())
    audit("bag weights imported", "", user(), sprintf("%s: %d weights, %d notes", input$cnt_w_file$name, wr$weights_set, wr$notes_set))
    cv$report <- paste(c(sprintf("%s: %d rows, %d matched a bag. %d weights and %d notes filled in.", input$cnt_w_file$name, wr$rows, wr$matched, wr$weights_set, wr$notes_set),
                         if (length(wr$unmatched)) paste("Bags not in the counts:", paste(wr$unmatched, collapse = ", ")),
                         if (length(wr$bad_weights)) paste("Weights that aren't numbers, for bags:", paste(wr$bad_weights, collapse = ", ")),
                         if (length(wr$duplicate_bags)) paste("Bags listed more than once (the last row wins):", paste(wr$duplicate_bags, collapse = ", "))), collapse = "\n")
    notify_ok(sprintf("%d weights and %d notes filled in.", wr$weights_set, wr$notes_set))
  })
  output$cnt_imp_report <- renderText(if (nzchar(cv$report)) cv$report else "Nothing brought in yet in this session.")

  # ---------- matching the schema ----------
  output$cnt_match_ui <- renderUI({
    s <- cv$setup; sch <- rv$schema
    if (is.null(s)) return(NULL)
    if (is.null(sch)) return(p(class = "rs-empty", "Load a schema first (Settings, Schema file)."))
    m <- schema_match(s, sch); d <- cv$data
    qlab <- function(f) sprintf("%s (%s)", prompt_label(sch$PROMPTS[[f]] %||% f), f)
    q_choices <- stats::setNames(m$free, vapply(m$free, qlab, ""))
    # a select with the likely match chosen and marked, when there is one
    pick <- function(choices, first, for_what = "", suggest_from = unname(choices)) {
      sug <- suggest_match(for_what, suggest_from)
      tags$select(class = "form-control rc-match-pick", `aria-label` = first,
        tags$option(value = "", first), lapply(seq_along(choices), function(i) {
          v <- unname(choices[i])
          tags$option(value = v, selected = if (identical(v, sug)) NA, paste0(names(choices)[i], if (identical(v, sug)) " \u2190 likely" else ""))
        }))
    }
    btn <- function(kind, from, label, attr = "") tags$button(type = "button", class = "btn btn-default rc-match-btn",
      `data-kind` = kind, `data-from` = from, `data-attr` = attr, label)
    row <- function(state, what, note, tools = NULL) div(class = paste("rc-match-row", state),
      span(class = "rc-match-mark", icon(switch(state, ok = "check", no = "xmark", "minus"))),
      span(class = "rc-match-what rs-mono", what), span(class = "rc-match-note", note),
      if (!is.null(tools)) div(class = "rc-match-tools", tools))
    n_bad <- m$n_fields + m$n_raw + m$n_attrs + m$n_values
    raw_tot <- if (!is.null(d) && nrow(d)) raw_totals(d, s) else NULL
    bags_with <- function(code) if (is.null(raw_tot) || !code %in% names(raw_tot)) 0L else sum(raw_tot[[code]] > 0)
    rl <- function(code) opt_label(sch, "RAWMATERIAL", code)
    tagList(
      p("Counts and records add up together where they use the same names and codes: bag fields and category attributes ",
        "named like questions of the schema, and raw materials and attribute values with the schema's codes. ",
        "Changes made here are saved straight away, in the setup and, where needed, in the counts file."),
      div(class = paste("rs-banner", if (n_bad) "warn" else ""), icon(if (n_bad) "circle-exclamation" else "circle-check"),
          if (n_bad) sprintf(paste0("%d name%s or code%s don't match the schema %s. Nothing is lost: those counts are kept ",
                                    "apart from the records when the two are totalled together."),
                             n_bad, if (n_bad == 1) "" else "s", if (n_bad == 1) "" else "s", basename(sch$schema_file %||% ""))
          else sprintf("Everything that can match the schema %s does.", basename(sch$schema_file %||% ""))),
      h5("Bag fields"),
      lapply(seq_len(nrow(m$fields)), function(i) {
        f <- m$fields$name[i]
        if (m$fields$ok[i]) row("ok", f, paste("a question of the schema:", prompt_label(sch$PROMPTS[[f]] %||% f)))
        else if (m$fields$key[i]) row("info", f, "the bag number. The schema has no question of this name, which is fine: counts and records just can't be totalled by bag.",
                                      if (length(q_choices)) tagList(pick(q_choices, "Rename to\u2026", f), btn("field", f, "Rename")))
        else row("no", f, "not a question of the schema",
                 if (length(q_choices)) tagList(pick(q_choices, "Rename to\u2026", f), btn("field", f, "Rename")))
      }),
      h5("Raw materials"),
      if (!m$has_raw) p(class = "rs-setting-note", "The schema has no RAWMATERIAL question with a list of options, so raw materials can't be matched.")
      else tagList(
        if (any(m$raws$ok)) div(class = "rc-match-row ok", span(class = "rc-match-mark", icon("check")),
          span(class = "rc-match-note", sprintf("%d raw material%s of the schema: ", sum(m$raws$ok), if (sum(m$raws$ok) == 1) "" else "s"),
               span(class = "rs-mono", paste(m$raws$code[m$raws$ok], collapse = ", ")))),
        lapply(which(!m$raws$ok), function(i) {
          code <- m$raws$code[i]; nb <- bags_with(code)
          ch <- setdiff(m$raw_options, code)
          ch <- stats::setNames(ch, ifelse(ch %in% s$raw$code, sprintf("%s (%s): add to that row", rl(ch), ch), sprintf("%s (%s)", rl(ch), ch)))
          row("no", code, paste0("not a raw material of the schema",
                                 if (nb) sprintf(". %d bag%s %s counts for it: they go with it.", nb, if (nb == 1) "" else "s", if (nb == 1) "has" else "have") else "."),
              tagList(pick(ch, "Change to\u2026", code), btn("raw", code, "Change")))
        }),
        if (length(m$raw_missing)) div(class = "rc-match-row info",
          span(class = "rc-match-mark", icon("plus")),
          span(class = "rc-match-note", sprintf("The schema has %d raw material%s that %s not rows of the grid: %s.",
                                                length(m$raw_missing), if (length(m$raw_missing) == 1) "" else "s",
                                                if (length(m$raw_missing) == 1) "is" else "are",
                                                paste(rl(m$raw_missing), collapse = ", "))),
          div(class = "rc-match-tools", btn("addraws", "", "Add them to the grid")))),
      h5("Category attributes"),
      if (!length(m$attrs)) p(class = "rs-setting-note", "The categories have no attribute columns.")
      else lapply(m$attrs, function(a) {
        if (!a$ok) return(row("no", a$name, "not a question of the schema",
                              if (length(q_choices)) {
                                # suggest only a question whose options fit the attribute's values
                                fits <- Filter(function(q) { o <- sch$OPTS[[q]] %||% character(); !length(o) || any(a$values$value %in% o) }, unname(q_choices))
                                tagList(pick(q_choices, "Rename to\u2026", a$name, fits), btn("attrname", a$name, "Rename"))
                              }))
        o <- sch$OPTS[[a$name]] %||% character()
        tagList(
          row("ok", a$name, paste0("a question of the schema: ", prompt_label(sch$PROMPTS[[a$name]] %||% a$name),
                                  if (a$has_options && all(a$values$ok)) ". Its values are options of the question." else "")),
          if (a$has_options) lapply(which(!a$values$ok), function(i) {
            v <- a$values$value[i]
            row("no", paste0(a$name, " = ", v), "not an option of this question",
                tagList(pick(stats::setNames(o, sprintf("%s (%s)", opt_label(sch, a$name, o), o)), "Change to\u2026", v),
                        btn("attrval", v, "Change", attr = a$name)))
          }))
      }),
      p(class = "rs-setting-note", style = "margin-top:10px;",
        "A value with no counterpart in the schema, such as a class the schema doesn't have, can stay as it is: its pieces are listed on their own line."))
  })

  observeEvent(input$cnt_match_do, {
    a <- input$cnt_match_do; s <- cv$setup; sch <- rv$schema
    if (is.null(s) || is.null(sch)) return()
    d0 <- cv$draft
    if (!(identical(d0$context, s$context) && identical(d0$raw, s$raw) && identical(d0$cats, s$cats) && identical(d0$attrs, s$attrs))) {
      notify_err("The setup tables have unsaved changes: Save setup or Undo changes first."); return() }
    kind <- a$kind %||% ""; from <- a$from %||% ""; to <- trimws(a$to %||% ""); attr <- a$attr %||% ""
    if (kind != "addraws" && !nzchar(to)) { notify_err("Choose what to change it to first."); return() }
    m <- schema_match(s, sch)
    data_change <- NULL; undo <- NULL; note <- ""
    s2 <- tryCatch(switch(kind,
      field = {
        if (!to %in% m$free) stop(sprintf("%s isn't a free question of the schema.", to), call. = FALSE)
        data_change <- function(cur) rename_bag_field_data(cur, from, to); undo <- function(cur) rename_bag_field_data(cur, to, from)
        note <- sprintf("bag field %s renamed %s", from, to)
        rename_bag_field_setup(s, from, to)
      },
      raw = {
        if (!to %in% m$raw_options) stop(sprintf("%s isn't a raw material of the schema.", to), call. = FALSE)
        merge <- to %in% s$raw$code
        data_change <- function(cur) rename_raw_data(cur, s, from, to)
        if (!merge) undo <- function(cur) rename_raw_data(cur, rename_raw_setup(s, from, to), to, from)
        note <- sprintf("raw material %s %s %s", from, if (merge) "added to" else "changed to", to)
        rename_raw_setup(s, from, to, label = opt_label(sch, "RAWMATERIAL", to))
      },
      attrname = {
        if (!to %in% m$free) stop(sprintf("%s isn't a free question of the schema.", to), call. = FALSE)
        note <- sprintf("attribute column %s renamed %s", from, to)
        rename_attr_setup(s, from, to)
      },
      attrval = {
        if (!to %in% (sch$OPTS[[attr]] %||% character())) stop(sprintf("%s isn't an option of %s.", to, attr), call. = FALSE)
        note <- sprintf("%s: %s changed to %s", attr, from, to)
        change_attr_value_setup(s, attr, from, to)
      },
      addraws = {
        note <- sprintf("raw materials of the schema added: %s", paste(m$raw_missing, collapse = ", "))
        add_raws_setup(s, m$raw_missing, opt_label(sch, "RAWMATERIAL", m$raw_missing))
      },
      stop("Unknown change.", call. = FALSE)), error = function(e) { notify_err(conditionMessage(e)); NULL })
    if (is.null(s2)) return()
    pr <- setup_problems(s2)
    if (length(pr)) { notify_err(pr[1]); return() }
    path <- counts_path(); changed_data <- FALSE
    if (!is.null(data_change) && file.exists(path)) {
      res <- modify_bags(path, bag_cols(s), data_change)
      if (!res$ok) { notify_err(res$msg); return() }
      changed_data <- TRUE
    }
    ok <- tryCatch({ write_setup(s2, setup_dir()); TRUE }, error = function(e) {
      if (changed_data && !is.null(undo)) modify_bags(path, bag_cols(s2), undo)
      notify_err(paste("Not changed: the setup couldn't be saved:", conditionMessage(e))); FALSE })
    if (!ok) return()
    cv$setup <- read_setup(setup_dir()); set_draft(cv$setup)
    cv$data <- load_bags(path, bag_cols(cv$setup)); cv$sig <- data_file_signature(path); cv$editing <- NULL
    audit("bag counts setup", "", user(), note)
    notify_ok(paste0(toupper(substr(note, 1, 1)), substr(note, 2, nchar(note)), "."))
  })

  # ---------- setup ----------
  observe({
    s <- cv$setup; if (is.null(s)) return()
    updateCheckboxInput(session, "cnt_pj_wraw", value = weights_on(s))
    updateCheckboxInput(session, "cnt_pj_next", value = yes(s$project$next_bag))
    updateCheckboxInput(session, "cnt_pj_askw", value = yes(s$project$ask_weight))
    updateTextInput(session, "cnt_pj_pid", value = s$project$piece_id)
  })
  dt_edit <- function(df) DT::datatable(df, rownames = FALSE, selection = "single", editable = list(target = "cell"), class = "compact rc-edit",
                                        options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
  # The tables are drawn again only when their columns change (or the setup is
  # reloaded); edits, added and moved rows update them in place, so the table
  # doesn't jump back to the left after every change.
  ctx_df <- reactive(cv$draft$context[, CONTEXT_COLS])
  raw_df <- reactive(cv$draft$raw[, c("code", "label")])
  cat_df <- reactive(cv$draft$cats[, c("code", "label", "group", cv$draft$attrs), drop = FALSE])
  # Small tables, kept in the browser: an edited cell shows its new value at once.
  output$cnt_st_ctx <- DT::renderDT({ st_redraw(); req(isolate(cv$draft)); dt_edit(isolate(ctx_df())) }, server = FALSE)
  output$cnt_st_raw <- DT::renderDT({ st_redraw(); req(isolate(cv$draft)); dt_edit(isolate(raw_df())) }, server = FALSE)
  output$cnt_st_cat <- DT::renderDT({ st_redraw(); req(isolate(cv$draft)); dt_edit(isolate(cat_df())) }, server = FALSE)
  output$cnt_st_status <- renderUI({
    d <- cv$draft; s <- cv$setup; if (is.null(d) || is.null(s)) return(NULL)
    same <- identical(d$context, s$context) && identical(d$raw, s$raw) && identical(d$cats, s$cats) && identical(d$attrs, s$attrs)
    if (same) span(class = "rs-setting-note", "The tables are saved.")
    else span(class = "rc-unsaved", icon("circle-exclamation"), " Changes to the tables aren't used until you click Save setup.")
  })

  # Leaving Setup with unsaved table changes: say so, since the grid still uses the saved setup.
  last_tab <- reactiveVal("count")
  observeEvent(input$counts_tabs, {
    was <- last_tab(); last_tab(input$counts_tabs)
    d <- cv$draft; s <- cv$setup
    if (!identical(was, "setup") || is.null(d) || is.null(s)) return()
    if (identical(d$context, s$context) && identical(d$raw, s$raw) && identical(d$cats, s$cats) && identical(d$attrs, s$attrs)) return()
    showNotification("The setup tables have changes that aren't saved yet. Go back to Setup and click Save setup to use them, or Undo changes.",
                     type = "warning", duration = 8)
  }, ignoreInit = TRUE)

  # The options are saved as soon as they change, as in Settings.
  save_option <- function(key, value) {
    s <- cv$setup; if (is.null(s) || identical(as.character(s$project[[key]] %||% ""), value)) return(invisible())
    s$project[[key]] <- value
    ok <- tryCatch({ write_setup(s, setup_dir()); TRUE }, error = function(e) { notify_err(paste("Not saved:", conditionMessage(e))); FALSE })
    if (!ok) return(invisible())
    cv$setup <- s
    d <- cv$draft; d$project <- s$project; set_draft(d, redraw = FALSE)
    if (key == "weight_by_rawmaterial") cv$data <- load_bags(counts_path(), bag_cols(s))
    audit("bag counts setup", "", user(), sprintf("%s set to %s", key, value))
  }
  yn <- function(x) if (isTRUE(x)) "yes" else "no"
  observeEvent(input$cnt_pj_wraw, save_option("weight_by_rawmaterial", yn(input$cnt_pj_wraw)), ignoreInit = TRUE)
  observeEvent(input$cnt_pj_next, save_option("next_bag", yn(input$cnt_pj_next)), ignoreInit = TRUE)
  observeEvent(input$cnt_pj_askw, save_option("ask_weight", yn(input$cnt_pj_askw)), ignoreInit = TRUE)
  pid <- debounce(reactive(input$cnt_pj_pid), 1200)
  observeEvent(pid(), {
    v <- trimws(pid() %||% ""); if (!nzchar(v)) v <- "{BAG}_count_{N}"
    save_option("piece_id", v)
  }, ignoreInit = TRUE)
  edit_part <- function(part, info) { s <- cv$draft; df <- s[[part]]
    cols <- if (part == "context") CONTEXT_COLS else if (part == "raw") c("code", "label") else c("code", "label", "group", s$attrs)
    df[info$row, cols[info$col + 1]] <- trimws(as.character(info$value)); s[[part]] <- df; set_draft(s, redraw = FALSE) }
  observeEvent(input$cnt_st_ctx_cell_edit, edit_part("context", input$cnt_st_ctx_cell_edit))
  observeEvent(input$cnt_st_raw_cell_edit, edit_part("raw", input$cnt_st_raw_cell_edit))
  observeEvent(input$cnt_st_cat_cell_edit, edit_part("cats", input$cnt_st_cat_cell_edit))
  row_op <- function(part, sel, op) {
    s <- cv$draft; df <- s[[part]]
    if (op == "add") { new <- as.data.frame(as.list(stats::setNames(rep("", ncol(df)), names(df))), stringsAsFactors = FALSE)
      if (part == "context") { new$type <- "text"; new$required <- "no"; new$carry <- "yes"; new$key <- "no"; new$field <- "NEWFIELD" } else new$code <- "NEW"
      df <- rbind(df, new) }
    else { if (is.null(sel)) { notify_err("Click a row first."); return() }
      if (op == "del") df <- df[-sel, , drop = FALSE]
      if (op == "up" && sel > 1) df <- df[c(seq_len(sel - 2), sel, sel - 1, if (sel < nrow(df)) (sel + 1):nrow(df)), , drop = FALSE]
      if (op == "down" && sel < nrow(df)) df <- df[c(seq_len(sel - 1), sel + 1, sel, if (sel + 1 < nrow(df)) (sel + 2):nrow(df)), , drop = FALSE] }
    rownames(df) <- NULL; s[[part]] <- df; set_draft(s)
    if (op %in% c("up", "down")) {   # keep the moved row selected
      to <- if (op == "up") max(sel - 1, 1) else min(sel + 1, nrow(df))
      session$onFlushed(function() DT::selectRows(DT::dataTableProxy(paste0("cnt_st_", c(context = "ctx", raw = "raw", cats = "cat")[[part]])), to), once = TRUE)
    }
  }
  for (p in list(c("ctx", "context"), c("raw", "raw"), c("cat", "cats"))) local({
    id <- p[1]; part <- p[2]
    for (op in c("add", "del", "up", "down")) local({ o <- op
      observeEvent(input[[paste0("cnt_st_", id, "_", o)]], row_op(part, input[[paste0("cnt_st_", id, "_rows_selected")]], o)) })
  })
  observeEvent(input$cnt_st_attr_add_go, {
    nm <- toupper(gsub("[[:space:]]+", "_", trimws(input$cnt_st_attr_add_go$name %||% ""))); s <- cv$draft
    if (!nzchar(nm)) { notify_err("Type a name for the new column first, for example CORTEXAREA."); return() }
    if (!grepl("^[A-Z][A-Z0-9_]*$", nm)) { notify_err("A column name can only have letters, digits and _, and starts with a letter."); return() }
    if (nm %in% c(names(s$cats), s$attrs, toupper(s$context$field), COUNTS_RESERVED)) { notify_err(sprintf("There is already a column called %s.", nm)); return() }
    s$cats[[nm]] <- rep("", nrow(s$cats)); s$attrs <- c(s$attrs, nm); set_draft(s)
    session$sendCustomMessage("rc_setval", list(id = "cnt_st_attr_name", value = ""))
    session$sendCustomMessage("rc_scroll_table", list(id = "cnt_st_cat"))
    notify_ok(sprintf("Added the column %s at the right of the table. Fill in its value for each category, then Save setup.", nm))
  })
  output$cnt_st_attr_del_ui <- renderUI({ a <- cv$draft$attrs; if (!length(a)) return(NULL)
    div(class = "rc-attr-del", tags$label(`for` = "cnt_st_attr_pick", "Remove an attribute column"),
        div(class = "rc-inline", selectInput("cnt_st_attr_pick", NULL, choices = a, selectize = FALSE, width = "220px"),
            actionButton("cnt_st_attr_del", "Remove column", icon = icon("trash"), class = "rs-danger"))) })
  observeEvent(input$cnt_st_attr_del, { s <- cv$draft; a <- input$cnt_st_attr_pick; if (is.null(a) || !a %in% s$attrs) return()
    s$cats[[a]] <- NULL; s$attrs <- setdiff(s$attrs, a); set_draft(s)
    notify_ok(sprintf("Removed the column %s. Save setup to make it final.", a)) })
  observeEvent(input$cnt_st_reload, { set_draft(cv$setup); notify_ok("Changes undone.") })
  observeEvent(input$cnt_st_save, {
    s <- cv$draft; if (is.null(s)) return()
    s$context$field <- toupper(s$context$field); s$context$type <- tolower(s$context$type)
    s$project <- cv$setup$project
    s$raw$label[!nzchar(s$raw$label)] <- s$raw$code[!nzchar(s$raw$label)]; s$cats$label[!nzchar(s$cats$label)] <- s$cats$code[!nzchar(s$cats$label)]
    pr <- c(setup_problems(s), setup_change_problems(s, cv$data))
    if (length(pr)) { showModal(modalDialog(title = "The setup can't be saved yet", tags$ul(lapply(pr, tags$li)),
                                            footer = modalButton("OK"), easyClose = TRUE)); return() }
    ok <- tryCatch({ write_setup(s, setup_dir()); TRUE }, error = function(e) { notify_err(conditionMessage(e)); FALSE }); if (!ok) return()
    cv$setup <- read_setup(setup_dir()); set_draft(cv$setup)
    cv$data <- load_bags(counts_path(), bag_cols(cv$setup)); cv$editing <- NULL
    audit("bag counts setup", "", user(), "setup saved")
    notify_ok("Setup saved. The counting grid has been updated.")
  })
}
