# modules/server_view.R
# View records: table, filters, edit, duplicate, delete, mass-edit.
#
# When an edit changes the record's ID, the edit dialog
#   (a) refuses an ID that already exists,
#   (b) renames IMAGE files that were auto-named after the old ID,
#   (c) updates the stored paths to match,
#   (d) cancels the save if a rename fails, so files and CSV never disagree.

# ---- Local helper: rename auto-named image files when ID changes ----
#
# Conservative by design:
#   - Only renames files whose basename matches what the wizard would have
#     auto-named: <safeID>.<ext>, or <safeID>_<fieldName>.<ext> when the
#     schema has multiple IMAGE fields.
#   - Manually-typed paths (e.g. Z:/scans/holotype.png) are left alone.
#   - Refuses to overwrite an existing destination - surfaces an error so
#     the user can resolve it.
#   - Returns a list with $updated_paths (named by field) and $errors
#     (character vector). Caller should abort if errors is non-empty.
rename_images_for_record <- function(schema, old_id, new_id, current_vals) {
  out <- list(updated_paths = list(), errors = character())
  image_fields <- schema$fields[vapply(schema$fields, function(ff)
    toupper(schema$TYPES[[ff]] %||% "TEXT") == "IMAGE", logical(1))]
  if (!length(image_fields)) return(out)

  multi    <- length(image_fields) > 1
  safe_old <- gsub("[^A-Za-z0-9_.-]+", "_", as.character(old_id))
  safe_new <- gsub("[^A-Za-z0-9_.-]+", "_", as.character(new_id))
  if (!nzchar(safe_new)) {
    out$errors <- c(out$errors,
                    "New ID is empty - cannot rename associated images.")
    return(out)
  }

  for (imf in image_fields) {
    old_path <- current_vals[[imf]]
    if (is_empty_val(old_path)) next
    if (!file.exists(old_path)) {
      # File missing on disk; warn but don't block - the path may already
      # be broken for unrelated reasons. Just leave the path untouched.
      log_warn(sprintf("rename_images_for_record: %s does not exist on disk",
                       old_path))
      next
    }

    fname <- basename(old_path)
    fbase <- tools::file_path_sans_ext(fname)
    fext  <- tools::file_ext(fname)

    expected_base <- if (multi) paste0(safe_old, "_", imf) else safe_old
    if (fbase != expected_base) {
      # Looks manually-named - leave alone.
      next
    }

    new_base <- if (multi) paste0(safe_new, "_", imf) else safe_new
    new_path <- file.path(dirname(old_path), paste0(new_base, ".", fext))

    if (identical(normalizePath(new_path, mustWork = FALSE),
                  normalizePath(old_path, mustWork = FALSE))) next

    if (file.exists(new_path)) {
      out$errors <- c(out$errors, sprintf(
        "Cannot rename '%s' to '%s' - destination already exists. Resolve manually.",
        old_path, new_path))
      next
    }

    ok <- tryCatch(file.rename(old_path, new_path),
                   error = function(e) { log_error(e$message); FALSE })
    if (isTRUE(ok)) {
      out$updated_paths[[imf]] <- new_path
      log_info(sprintf("Renamed image: %s -> %s (ID %s -> %s)",
                       old_path, new_path, old_id, new_id))
    } else {
      out$errors <- c(out$errors,
                      sprintf("Failed to rename '%s' on disk.", old_path))
    }
  }
  out
}

setup_view_server <- function(input, output, session, rv, shared) {
  notify_ok  <- shared$notify_ok  %||% function(m) NULL
  notify_err <- shared$notify_err %||% function(m) NULL

  # ---- Dynamic filter (same module as Reports, different prefix) ----
  output$filters_ui <- renderUI({
    if (is.null(rv$schema)) return(NULL)
    div(
      filter_ui_block("flt", label = "Filter visible records:"),
      uiOutput("flt_status_banner"))
  })

  view_filter <- setup_dynamic_filter(
    "flt", input, output, session,
    data_r   = reactive(rv$data),
    schema_r = reactive(rv$schema)
  )
  filtered            <- view_filter$filtered
  view_filter_descr   <- view_filter$descr
  rv$filtered         <- filtered

  output$flt_status_banner <- renderUI({
    filter_status_div(view_filter_descr(), nrow(filtered()), nrow(rv$data))
  })

  # ---- Records table (layout saved per project in config.json$table) ----
  table_prefs <- reactive({
    t <- rv$config$table %||% list()
    sch <- rv$schema
    all_cols <- c(sch$fields, "DATEOFDATAENTRY", "SCHEMAVERSION")
    cols <- unlist(t$columns %||% c(sch$fields, "DATEOFDATAENTRY"))
    cols <- intersect(cols, all_cols)
    if (!length(cols)) cols <- all_cols
    list(columns     = cols,
         headers     = t$headers %||% "prompts",
         hide_empty  = isTRUE(t$hide_empty),
         page_length = as.integer(t$page_length %||% 25),
         freeze      = !identical(t$freeze, FALSE),
         compact     = isTRUE(t$compact),
         labels      = !identical(t$labels, FALSE))
  })
  col_label <- function(f, sch) {
    if (f == "DATEOFDATAENTRY") return("Date entered")
    if (f == "SCHEMAVERSION") return("Schema version")
    prompt_label(sch$PROMPTS[[f]] %||% f)
  }

  output$tbl_data <- DT::renderDT({
    df <- filtered(); sch <- rv$schema
    if (is.null(sch) || is.null(df)) return(NULL)
    tp <- table_prefs()
    cols <- intersect(tp$columns, names(df))
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    if (tp$hide_empty && nrow(df)) {
      has_val <- vapply(cols, function(cl) {
        x <- as.character(df[[cl]]); any(!is.na(x) & nzchar(trimws(x)))
      }, logical(1))
      cols <- cols[has_val | cols == id_field]
    }
    out <- as.data.frame(df[, cols, drop = FALSE], stringsAsFactors = FALSE)
    if (tp$labels) out <- apply_labels(out, sch)
    heads <- if (identical(tp$headers, "prompts"))
               vapply(cols, col_label, character(1), sch = sch)
             else ifelse(cols == "DATEOFDATAENTRY", "Date entered",
                         ifelse(cols == "SCHEMAVERSION", "Schema version", cols))
    id_pos <- match(id_field, cols)
    defs <- if (!is.na(id_pos)) list(list(targets = id_pos - 1L, className = "rs-mono")) else list()
    note_pos <- which(vapply(cols, function(cl) toupper(sch$TYPES[[cl]] %||% "") == "NOTE", logical(1)))
    if (length(note_pos)) defs <- c(defs, list(list(targets = as.list(note_pos - 1L), className = "rs-wrap")))
    opts <- list(pageLength = tp$page_length,
                 lengthMenu = c(10, 25, 50, 100, 250),
                 scrollX = TRUE, dom = "lfrtip", autoWidth = FALSE,
                 columnDefs = defs,
                 language = list(search = "Search:",
                                 emptyTable = "No records match. Clear the filter or add records in Data entry."))
    if (tp$freeze) opts$fixedColumns <- list(leftColumns = 1)
    # Hovering a heading shows the other form: the field name under a question, and the reverse.
    other <- if (identical(tp$headers, "prompts")) cols else vapply(cols, col_label, character(1), sch = sch)
    container <- htmltools::tags$table(
      class = paste("display", if (tp$compact) "rs-compact" else ""),
      htmltools::tags$thead(htmltools::tags$tr(lapply(seq_along(cols), function(i)
        htmltools::tags$th(title = other[i], heads[i])))))
    DT::datatable(out, container = container, rownames = FALSE,
                  selection = "multiple",
                  extensions = if (tp$freeze) "FixedColumns" else character(0),
                  options = opts)
  })

  # Edit, Duplicate and Delete work on one selected row; several selected rows
  # can be changed together with "Change several records".
  observe({
    one <- length(input$tbl_data_rows_selected) == 1
    for (b in c("btn_view_edit", "btn_view_dup", "btn_view_del"))
      shinyjs::toggleState(b, condition = one)
  })
  output$view_selected_hint <- renderUI({
    n <- length(input$tbl_data_rows_selected)
    if (n == 1) return(NULL)
    span(class = "rs-selected-hint",
         if (!n) "Click a row to edit, duplicate or delete it. Click several to change them together."
         else sprintf("%d records selected: Change several records sets one question for all of them.", n))
  })

  # ---- Columns dialog ----
  observeEvent(input$btn_table_cols, {
    sch <- rv$schema; if (is.null(sch)) return()
    tp <- table_prefs()
    all_cols <- c(sch$fields, "DATEOFDATAENTRY", "SCHEMAVERSION")
    choices <- setNames(all_cols, vapply(all_cols, function(f)
      if (f %in% c("DATEOFDATAENTRY", "SCHEMAVERSION")) col_label(f, sch) else
        sprintf("%s (%s)", col_label(f, sch), f), character(1)))
    showModal(modalDialog(
      title = "Table columns",
      div(class = "rs-colpick",
        selectizeInput("tblc_columns", "Columns to show, in order:",
                       choices = choices, selected = tp$columns, multiple = TRUE,
                       width = "100%",
                       options = list(plugins = list("remove_button"),
                                      placeholder = "Pick columns"))),
      p(class = "rs-setting-note",
        "To move a column, remove it (×) and add it again: new columns go to the end."),
      div(class = "rs-btn-row",
        actionButton("tblc_all", "Show all columns", icon = icon("table-columns")),
        actionButton("tblc_filled", "Only columns with data", icon = icon("filter"))),
      radioButtons("tblc_headers", "Column headings:",
                   choices = c("Field names (e.g. RAWMATERIAL)" = "names",
                               "Questions (e.g. Raw material)" = "prompts"),
                   selected = tp$headers),
      checkboxInput("tblc_hide_empty", "Hide columns that are empty in the current view", tp$hide_empty),
      checkboxInput("tblc_freeze", "Keep the first column visible when scrolling sideways", tp$freeze),
      checkboxInput("tblc_compact", "Compact rows", tp$compact),
      if (length(sch$LABELS))
        checkboxInput("tblc_labels", "Show option labels instead of the stored codes", tp$labels),
      selectInput("tblc_page", "Rows per page:", choices = c(10, 25, 50, 100, 250),
                  selected = tp$page_length, width = "160px"),
      footer = tagList(modalButton("Cancel"),
                       actionButton("tblc_save", "Save layout", icon = icon("floppy-disk"),
                                    class = "rs-primary")),
      easyClose = TRUE))
  })
  observeEvent(input$tblc_all, {
    sch <- rv$schema
    updateSelectizeInput(session, "tblc_columns", selected = c(sch$fields, "DATEOFDATAENTRY"))
  })
  observeEvent(input$tblc_filled, {
    sch <- rv$schema; df <- rv$data
    all_cols <- intersect(c(sch$fields, "DATEOFDATAENTRY"), names(df))
    keep <- all_cols[vapply(all_cols, function(cl) {
      x <- as.character(df[[cl]]); any(!is.na(x) & nzchar(trimws(x)))
    }, logical(1))]
    updateSelectizeInput(session, "tblc_columns", selected = keep)
  })
  observeEvent(input$tblc_save, {
    cols <- input$tblc_columns
    if (!length(cols)) { notify_err("Pick at least one column."); return() }
    cfg <- rv$config %||% list()
    cfg$table <- list(columns = as.list(cols),
                      headers = input$tblc_headers %||% "prompts",
                      hide_empty = isTRUE(input$tblc_hide_empty),
                      freeze = isTRUE(input$tblc_freeze),
                      compact = isTRUE(input$tblc_compact),
                      labels = if (is.null(input$tblc_labels)) TRUE else isTRUE(input$tblc_labels),
                      page_length = as.integer(input$tblc_page %||% 25))
    save_config(cfg, CONFIG_FILE)
    rv$config <- cfg
    removeModal()
    notify_ok("Table layout saved for this project.")
  })

  # The record currently selected in the table, or NULL (with a message).
  # Guards against a selection that no longer matches what's displayed.
  selected_record <- function() {
    sel <- input$tbl_data_rows_selected
    df  <- filtered()
    if (is.null(sel) || !length(sel)) { notify_err("Select a row first."); return(NULL) }
    if (is.null(df) || sel[1] > nrow(df)) {
      notify_err("The table changed - please select the row again."); return(NULL)
    }
    df[sel[1], , drop = FALSE]
  }

  # ---------- delete (with confirmation) ----------
  del_state <- reactiveValues(rec = NULL)

  observeEvent(input$btn_view_del, {
    rec <- selected_record(); if (is.null(rec)) return()
    sch <- rv$schema
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    id_val <- as.character(rec[[id_field]][1])
    del_state$rec <- rec
    shown <- intersect(head(sch$fields, 6), names(rec))
    showModal(modalDialog(
      title = tags$span(icon("trash"), " Delete record ",
                        strong(if (is_empty_val(id_val)) "(no ID)" else id_val), "?"),
      tags$table(class = "table table-condensed", style = "font-size:13px;",
        tags$tbody(lapply(shown, function(f) tags$tr(
          tags$th(style = "width:40%;", prompt_label(sch$PROMPTS[[f]] %||% f)),
          tags$td(opt_label(sch, f, as.character(rec[[f]][1] %||% ""))))))),
      p(tags$small(icon("info-circle"),
        " This removes the record from the data file. A backup of the file is kept in ",
        code("backups/"), " and the deleted values are written to the audit log.")),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("btn_view_del_confirm", "Delete record", icon = icon("trash"),
                     class = "rs-danger-solid")),
      easyClose = TRUE))
  })

  observeEvent(input$btn_view_del_confirm, {
    rec <- del_state$rec; sch <- rv$schema
    removeModal()
    if (is.null(rec) || is.null(sch)) return()
    del_state$rec <- NULL
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    id_val <- as.character(rec[[id_field]][1])
    res <- shared$apply_change(function(df) op_delete_record(df, rec, id_field))
    if (!isTRUE(res$ok)) { notify_err(paste("Not deleted.", res$msg)); return() }
    audit("delete", id_val, rv$config$analyst %||% "", note = record_json(rec))
    notify_ok(paste("Deleted:", if (is_empty_val(id_val)) "(record with no ID)" else id_val))
  })

  observeEvent(input$btn_view_edit, {
    rec <- selected_record(); if (is.null(rec)) return()
    open_edit_modal(rec)
  })
  observeEvent(input$btn_view_dup, {
    rec <- selected_record(); if (is.null(rec)) return()
    shared$load_into_wizard(rec, dup = TRUE)
  })

  # ---------- single-record edit modal ----------
  edit_state <- reactiveValues(rec = NULL, id = NULL, mode = "one")

  open_edit_modal <- function(rec) {
    sch <- rv$schema; if (is.null(sch)) return()
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    id_val <- as.character(rec[[id_field]][1])
    if (is.na(id_val)) id_val <- ""
    edit_state$rec <- rec
    edit_state$id  <- id_val
    edit_state$mode <- "one"
    # Force the form to rebuild even when re-opening the same record.
    edit_state$nonce <- (isolate(edit_state$nonce) %||% 0) + 1
    edit_state$warn_key <- NULL; edit_state$warnings <- NULL
    showModal(modalDialog(
      title = tags$span(icon("edit"), " Edit record: ", strong(id_val)),
      uiOutput("edit_warn_ui"),
      uiOutput("edit_modal_form"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("btn_edit_save", "Save changes", icon = icon("floppy-disk"),
                     class = "rs-primary")),
      easyClose = FALSE, size = "l"))
  }
  shared$open_edit_modal <- open_edit_modal

  output$edit_warn_ui <- renderUI({
    w <- edit_state$warnings
    if (!length(w)) return(NULL)
    div(class = "wiz-warning", role = "alert", icon("circle-exclamation"),
        lapply(w, function(x) div(x)),
        div(class = "how", "Choose Save changes again to keep these values, or correct them."))
  })

  output$edit_modal_form <- renderUI({
    edit_state$nonce
    sch <- rv$schema; rec <- edit_state$rec
    if (is.null(sch) || is.null(rec)) return(NULL)
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    has_images <- any(vapply(sch$fields,
                              function(ff) toupper(sch$TYPES[[ff]] %||% "TEXT") == "IMAGE",
                              logical(1)))
    rows <- lapply(sch$fields, function(f) {
      type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
      cur   <- as.character(rec[[f]][1] %||% "")
      lbl   <- prompt_label(sch$PROMPTS[[f]] %||% f)

      # Flag the ID field so users know editing it triggers image renames
      if (identical(f, id_field) && has_images)
        lbl <- tagList(lbl, tags$small(style = "color:#6a1b9a;margin-left:6px;",
                                         icon("link"), " linked to images"))

      if (is.na(cur)) cur <- ""
      inp <- if (type_ == "MENU") {
        opts <- sch$OPTS[[f]] %||% character()
        # Keep a stored value that isn't (or is no longer) a menu option, so
        # opening the editor never silently blanks it. Validation will ask the
        # user to pick a valid option before saving.
        ch <- opt_choices(sch, f)
        if (nzchar(cur) && !(cur %in% opts)) ch <- c(ch, stats::setNames(cur, paste(cur, "(not in the menu)")))
        selectInput(paste0("ed_", f), label = lbl,
                    choices = c("(empty)" = "", ch),
                    selected = cur)
      } else if (type_ %in% c("NUMERIC","INSTRUMENT")) {
        tagAppendAttributes(textInput(paste0("ed_", f), label = lbl, value = cur, width = "100%"),
                            inputmode = "decimal", .cssSelector = "input")
      } else if (type_ == "NOTE") {
        textAreaInput(paste0("ed_", f), label = lbl, value = cur,
                      width = "100%", height = "80px")
      } else if (type_ == "IMAGE") {
        # Show the current path + a thumbnail preview, but no upload here
        # (the wizard remains the canonical upload UI).
        tagList(
          textInput(paste0("ed_", f), label = lbl, value = cur, width = "100%"),
          if (nzchar(cur) && file.exists(cur))
            tags$img(src = base64enc::dataURI(file = cur),
                     style = "max-height:80px;margin-top:4px;border:1px solid #ddd;border-radius:3px;")
          else if (nzchar(cur))
            tags$small(style = "color:#c62828;",
                       icon("exclamation-triangle"),
                       " File not found on disk."))
      } else {
        textInput(paste0("ed_", f), label = lbl, value = cur, width = "100%")
      }
      div(style = "margin-bottom:6px;", inp)
    })
    do.call(tagList, rows)
  })

  observeEvent(input$btn_edit_save, {
    sch <- rv$schema; rec <- edit_state$rec
    if (is.null(sch) || is.null(rec)) { removeModal(); return() }
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    id_val   <- edit_state$id

    # ---- Validate and collect new values ----
    new_vals <- list()
    for (f in sch$fields) {
      v <- input[[paste0("ed_", f)]]
      if (is.null(v) || (length(v) == 1 && is.na(v))) v <- ""
      if (toupper(sch$TYPES[[f]] %||% "TEXT") %in% c("NUMERIC", "INSTRUMENT")) v <- normalise_number(v)
      new_vals[[f]] <- as.character(v)
      err <- validate_value(f, v, sch)
      if (!is.null(err)) {
        notify_err(sprintf("%s: %s",
                            prompt_label(sch$PROMPTS[[f]] %||% f), err))
        return()
      }
    }

    # ---- ID change handling ----
    new_id <- new_vals[[id_field]]
    if (!nzchar(trimws(new_id %||% ""))) {
      notify_err(sprintf("%s can't be empty.",
                         prompt_label(sch$PROMPTS[[id_field]] %||% id_field)))
      return()
    }
    id_changed <- !identical(new_id, id_val) && nzchar(new_id) && nzchar(id_val)

    if (id_changed) {
      # Reject duplicate IDs
      other_rows <- rv$data[[id_field]] != id_val
      other_rows[is.na(other_rows)] <- TRUE
      if (any(rv$data[[id_field]][other_rows] == new_id, na.rm = TRUE)) {
        notify_err(sprintf(
          "ID '%s' is already in use by another record. Pick a different value.",
          new_id))
        return()
      }

      # Try to rename any linked image files. If ANY rename fails (e.g.
      # destination already exists), abort the save so disk and CSV stay
      # consistent.
      rename_res <- rename_images_for_record(sch, id_val, new_id, new_vals)
      if (length(rename_res$errors)) {
        for (e in rename_res$errors) notify_err(e)
        return()
      }
      # Apply the new paths to new_vals so the CSV write picks them up.
      for (f in names(rename_res$updated_paths)) {
        new_vals[[f]] <- rename_res$updated_paths[[f]]
      }
    }

    # ---- Locate and update the row (re-read from disk, under the lock) ----
    # Soft checks: show them in the dialog once; Save again keeps the values.
    fails <- failed_checks_all(sch, new_vals)
    key <- paste(unlist(new_vals[sch$fields]), collapse = "\r")
    if (length(fails) && !identical(edit_state$warn_key, key)) {
      edit_state$warn_key <- key
      edit_state$warnings <- vapply(fails, check_warning_text, "")
      return()
    }
    edit_state$warn_key <- NULL; edit_state$warnings <- NULL
    upd <- c(new_vals[sch$fields],
             list(SCHEMAVERSION = sch$version_tag %||% schema_version_tag(sch)))
    res <- shared$apply_change(function(df)
      op_update_record(df, rec, upd, id_field))
    if (!isTRUE(res$ok)) {
      # Put any renamed images back so files and data stay consistent.
      if (id_changed && length(rename_res$updated_paths)) {
        for (f in names(rename_res$updated_paths)) {
          back <- rec[[f]][1]
          try(file.rename(rename_res$updated_paths[[f]], back), silent = TRUE)
        }
      }
      notify_err(paste("Changes not saved.", res$msg))
      return()
    }
    if (id_changed && length(rename_res$updated_paths)) {
      n <- length(rename_res$updated_paths)
      audit("rename-images", new_id, rv$config$analyst %||% "",
            note = sprintf("%s -> %s (%d files)", id_val, new_id, n))
    }
    audit("update", id_val, rv$config$analyst %||% "",
          note = paste0(if (id_changed) sprintf("ID: %s -> %s; ", id_val, new_id) else "",
                        "before: ", record_json(rec)))
    removeModal()
    notify_ok(if (id_changed)
                sprintf("Updated %s (renamed to %s).", id_val, new_id)
              else
                paste("Updated:", id_val))
  })

  # ---------- mass edit ----------
  mass_state <- reactiveValues(ids = NULL, df = NULL)
  # ---------- fill in a question for earlier records ----------
  observeEvent(input$btn_fill, {
    sch <- rv$schema; df <- filtered()
    if (is.null(sch) || is.null(df) || !nrow(df)) { notify_err("No records to go through."); return() }
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    flds <- sch$fields[vapply(sch$fields, function(f)
      f != idf && toupper(sch$TYPES[[f]] %||% "TEXT") != "DATETIME", logical(1))]
    showModal(modalDialog(
      title = tags$span(icon("list-check"), " Fill in a question for earlier records"),
      p("Go through the records one at a time and answer one question for each, ",
        "with the same buttons and keys as in Data entry. Each answer is saved straight away."),
      selectInput("fill_field", "Question:", width = "100%",
                  choices = setNames(flds, vapply(flds, function(f)
                    sprintf("%s (%s)", prompt_label(sch$PROMPTS[[f]] %||% f), f), ""))),
      checkboxInput("fill_only_empty", "Only records where it's still empty", TRUE),
      checkboxInput("fill_only_applies", "Only records where the question applies (its conditions are met)", TRUE),
      uiOutput("fill_count_ui"),
      footer = tagList(modalButton("Cancel"),
                       actionButton("btn_fill_start", "Start", class = "rs-primary", icon = icon("play"))),
      easyClose = TRUE))
  })

  # The records to go through: those View records shows (its filter), in order.
  fill_queue <- reactive({
    sch <- rv$schema; df <- filtered(); f <- input$fill_field
    req(sch, df, f, f %in% sch$fields)
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    ids <- if (idf %in% names(df)) as.character(df[[idf]]) else rep(NA_character_, nrow(df))
    has_id <- !is.na(ids) & nzchar(trimws(ids))
    keep <- has_id
    if (isTRUE(input$fill_only_empty) && f %in% names(df))
      keep <- keep & vapply(df[[f]], is_empty_val, logical(1))
    if (isTRUE(input$fill_only_applies) && length(sch$CONDS[[f]]))
      keep <- keep & vapply(seq_len(nrow(df)), function(i)
        eval_conds(sch$CONDS[[f]], as.list(df[i, , drop = FALSE])), logical(1))
    list(ids = ids[keep], shown = nrow(df), no_id = sum(!has_id),
         filtered = length(view_filter_descr()) > 0)
  })

  output$fill_count_ui <- renderUI({
    q <- fill_queue(); n <- length(q$ids)
    div(class = paste("rs-banner", if (!n) "danger"),
        if (n) sprintf("%d record%s to go through, out of the %d %s.", n, if (n == 1) "" else "s",
                       q$shown, if (q$filtered) "that match the filter in View records" else "records")
        else "No records match, so there's nothing to fill in.",
        if (q$no_id) tags$div(class = "rs-field-note",
                              sprintf("%d record%s without an ID can't be included.", q$no_id,
                                      if (q$no_id == 1) "" else "s")))
  })

  observeEvent(input$btn_fill_start, {
    q <- fill_queue()
    if (!length(q$ids)) { notify_err("No records to go through."); return() }
    removeModal()
    shared$start_fill(input$fill_field, q$ids)
  })

  # The records "Change several records" works on: the rows selected in the
  # table, or else every record that matches the filter.
  mass_targets <- function() {
    df <- filtered(); sel <- input$tbl_data_rows_selected
    if (is.null(df) || !nrow(df)) return(NULL)
    sel <- sel[!is.na(sel) & sel <= nrow(df)]
    if (length(sel)) list(df = df[sel, , drop = FALSE], how = "selected")
    else list(df = df, how = if (length(view_filter_descr())) "filtered" else "all")
  }
  observeEvent(input$btn_mass_edit, {
    sch <- rv$schema; tg <- mass_targets()
    if (is.null(sch) || is.null(tg)) { notify_err("No records to change."); return() }
    df <- tg$df; n <- nrow(df)
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    # Freeze the records now, so they can't shift while the dialog is open.
    mass_state$ids <- as.character(df[[id_field]])
    mass_state$df  <- df
    flds <- sch$fields[vapply(sch$fields, function(f)
      f != id_field && toupper(sch$TYPES[[f]] %||% "TEXT") != "DATETIME", logical(1))]
    showModal(modalDialog(
      title = tags$span(icon("wand-magic-sparkles"), sprintf(" Change one question for %d record%s", n, if (n == 1) "" else "s")),
      switch(tg$how,
        selected = p(sprintf("The %d record%s you selected in the table.", n, if (n == 1) "" else "s")),
        filtered = p(sprintf("The %d records that match the filter in View records.", n)),
        all = div(class = "rs-banner danger", icon("triangle-exclamation"),
                  strong(" No rows selected and no filter: "),
                  sprintf("this changes ALL %d records. Select rows in the table, or filter it, to change fewer.", n))),
      selectInput("mass_field", "Question:", width = "100%",
                  choices = setNames(flds, vapply(flds, function(f)
                    sprintf("%s (%s)", prompt_label(sch$PROMPTS[[f]] %||% f), f), character(1)))),
      uiOutput("mass_value_ui"),
      checkboxInput("mass_only_applies", "Only records where the question applies (its conditions are met)", TRUE),
      uiOutput("mass_count_ui"),
      tags$small("A backup of the data file is kept, and each change is recorded in the audit log."),
      footer = tagList(modalButton("Cancel"),
                       actionButton("btn_mass_apply", "Change records", class = "rs-primary", icon = icon("check"))),
      easyClose = FALSE))
  })
  # Which of the chosen records the change will reach.
  mass_apply_ids <- reactive({
    sch <- rv$schema; df <- mass_state$df; f <- input$mass_field
    req(sch, df, f, f %in% sch$fields)
    ids <- mass_state$ids
    keep <- !is.na(ids) & nzchar(trimws(ids))
    if (isTRUE(input$mass_only_applies) && length(sch$CONDS[[f]]))
      keep <- keep & vapply(seq_len(nrow(df)), function(i)
        eval_conds(sch$CONDS[[f]], as.list(df[i, , drop = FALSE])), logical(1))
    list(ids = ids[keep], total = length(ids), no_id = sum(is.na(ids) | !nzchar(trimws(ids))))
  })
  output$mass_count_ui <- renderUI({
    m <- mass_apply_ids(); n <- length(m$ids)
    div(class = paste("rs-banner", if (!n) "danger"),
        if (n == m$total) sprintf("All %d record%s will be changed.", n, if (n == 1) "" else "s")
        else if (n) sprintf("%d of the %d records will be changed; the question isn't asked for the others.", n, m$total)
        else "None of these records gets this question, so nothing would change.",
        if (m$no_id) tags$div(class = "rs-field-note",
                              sprintf("%d record%s without an ID can't be changed here.", m$no_id,
                                      if (m$no_id == 1) "" else "s")))
  })
  output$mass_value_ui <- renderUI({
    sch <- rv$schema; f <- input$mass_field
    if (is.null(f) || !nzchar(f)) return(NULL)
    type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
    if (type_ == "MENU")
      selectInput("mass_val", "New value:",
                  choices = c("(empty)" = "", opt_choices(sch, f)))
    else if (type_ %in% c("NUMERIC","INSTRUMENT"))
      tagAppendAttributes(textInput("mass_val", "New value (leave empty to clear):", value = ""),
                          inputmode = "decimal", .cssSelector = "input")
    else
      textInput("mass_val", "New value:", value = "")
  })

  observeEvent(input$btn_mass_apply, {
    sch <- rv$schema
    f <- input$mass_field; v <- input$mass_val
    if (is.null(f) || !nzchar(f)) return()
    if (is.null(v) || (length(v) == 1 && is.na(v))) v <- ""

    # Guard against mass-editing the UNIQUE ID field - that would create
    # duplicate IDs across all filtered records.
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    if (identical(f, id_field)) {
      notify_err(sprintf(
        "The record ID (%s) can't be changed for several records at once: they would all share one ID.",
        id_field))
      return()
    }

    if (toupper(sch$TYPES[[f]] %||% "TEXT") %in% c("NUMERIC", "INSTRUMENT")) v <- normalise_number(v)
    err <- validate_value(f, v, sch)
    if (!is.null(err)) { notify_err(err); return() }
    ids <- mass_apply_ids()$ids
    if (!length(ids)) { notify_err("No records to change."); return() }
    n_blank_ids <- mass_apply_ids()$no_id
    res <- shared$apply_change(function(df)
      op_mass_update(df, ids, f, as.character(v), id_field))
    if (!isTRUE(res$ok)) { notify_err(paste("Not changed.", res$msg)); return() }
    for (id in ids[!(is.na(ids) | !nzchar(trimws(ids)))])
      audit("mass-edit", id, rv$config$analyst %||% "",
            note = sprintf("%s <- %s", f, v))
    removeModal()
    n <- attr(res$data, "n_changed") %||% length(ids)
    notify_ok(sprintf("Changed %s in %d record%s.", prompt_label(sch$PROMPTS[[f]] %||% f), n, if (n == 1) "" else "s"))
    if (n_blank_ids)
      notify_err(sprintf("%d record(s) have no ID and were not changed: edit them one at a time.", n_blank_ids))
    mass_state$ids <- NULL; mass_state$df <- NULL
  })
}
