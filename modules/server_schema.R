# modules/server_schema.R

setup_schema_server <- function(input, output, session, rv, shared) {
  # Options typed in the editor: "Chert" per line, or "CHT | Chert | definition".
  # Labels/definitions go to schemas/menus/<FIELD>.csv; plain lists stay inline.
  # Undo for a menu file written by menu_from_editor when the save is then
  # refused, so a refused change never leaves a half-applied menu behind.
  menu_undo <- NULL
  menu_from_editor <- function(field, text, existing = NULL) {
    od <- parse_option_lines(text)
    if (!nrow(od)) stop("MENU fields need at least one option.")
    if (anyDuplicated(od$code)) stop(sprintf("Option '%s' is listed twice.", od$code[anyDuplicated(od$code)]))
    rich <- any(od$label != od$code) || any(nzchar(od$definition))
    if (!rich) return(list(options = od$code, menu_file = NULL))
    target <- if (!is.null(existing)) resolve_menu_path(existing, SCHEMAS_DIR) else NULL
    before <- if (!is.null(target) && file.exists(target)) readBin(target, "raw", file.info(target)$size) else NULL
    rel <- write_menu_file(field, od, SCHEMAS_DIR, rel = existing)
    written <- resolve_menu_path(rel, SCHEMAS_DIR)
    menu_undo <<- function() {
      if (!is.null(before)) writeBin(before, target)
      else if (!is.null(written) && file.exists(written)) file.remove(written)
    }
    list(options = NULL, menu_file = rel)
  }
  # A refused change: short message in the notification, details under the editor.
  schema_refused <- function(what, e) {
    msg <- conditionMessage(e)
    if (grepl("\n", msg, fixed = TRUE)) {
      rv$schema_status <- paste0(what, ". Nothing was saved.\n\n", msg)
      notify_err(paste0(what, ": the schema would have a problem. The details are under the editor."))
    } else notify_err(paste0(what, ": ", msg))
  }
  undo_menu <- function() {
    if (is.function(menu_undo)) try(menu_undo(), silent = TRUE)
    menu_undo <<- NULL
  }

  notify_ok  <- function(msg) {
    rv$notif_ok <- msg; shinyjs::show("notif_ok")
    shinyjs::delay(2500, shinyjs::hide("notif_ok"))
  }
  notify_err <- function(msg) {
    rv$notif_err <- msg; shinyjs::show("notif_err")
    shinyjs::delay(4500, shinyjs::hide("notif_err"))
    log_warn(msg)
  }

  output$schema_info <- renderText({
    sch <- rv$schema; if (is.null(sch)) return("No schema loaded.")
    paste0(
      "Active schema:\n  ", rv$config$schema_file %||% "-", "\n\n",
      "Fields total : ", length(sch$fields), "\n",
      "Menu fields  : ", sum(toupper(unlist(sch$TYPES)) == "MENU"), "\n",
      "Numeric      : ", sum(toupper(unlist(sch$TYPES)) %in% c("NUMERIC","INSTRUMENT")), "\n",
      "Sections     : ", length(sch$SECTION_ORDER), "\n",
      "Required     : ", paste(sch$REQUIRED, collapse = ", "), "\n",
      "Carry        : ", paste(sch$CARRY, collapse = ", ")
    )
  })

  observeEvent(input$schema_validate, {
    out <- tryCatch({
      sch <- check_schema(input$schema_text, SCHEMAS_DIR)
      paste0(sprintf("OK - %d fields, no errors.", length(sch$fields)),
             schema_warning_text(sch), "\n\nFields:\n",
             paste(" - ", sch$fields, collapse = "\n"))
    }, error = function(e) paste("Error:", e$message))
    rv$schema_status <- out
  })

  # Write the schema file and reload it; warnings go to the status box.
  save_schema_text <- function(new_text, sch) {
    sf <- rv$config$schema_file %||% DEFAULT_SCHEMA
    write_text_keep_eol(new_text, sf)
    set_schema_text(session, new_text)
    shared$reload_schema(announce = FALSE)
    rv$schema_status <- paste0(sprintf("Saved: %d fields (%s).", length(sch$fields), sf),
                               schema_warning_text(sch))
    if (length(sch$problems$warnings))
      notify_err(paste("Saved. Please check:", paste(sch$problems$warnings, collapse = " ")))
    sf
  }

  observeEvent(input$schema_apply, {
    tryCatch({
      sch <- check_schema(input$schema_text, SCHEMAS_DIR)
      sf  <- save_schema_text(input$schema_text, sch)
      rv$schema_status <- paste0(sprintf("Saved & applied: %d fields (%s).",
                                         length(sch$fields), sf), schema_warning_text(sch))
      notify_ok("Schema applied.")
      log_info(sprintf("Schema applied: %d fields", length(sch$fields)))
    }, error = function(e) {
      rv$schema_status <- paste("Not saved.", e$message)
      notify_err("Not saved: the schema has a problem. The details are under the editor.")
    })
  })

  observeEvent(input$schema_reload, {
    sf <- rv$config$schema_file %||% DEFAULT_SCHEMA
    if (file.exists(sf)) {
      set_schema_text(session, paste(readLines(sf, warn = FALSE), collapse = "\n"))
      rv$schema_status <- paste("Reloaded from:", sf)
    } else rv$schema_status <- paste("File not found:", sf)
  })

  output$schema_status <- renderText(rv$schema_status)

  # ---------- Condition rows (Add field and Edit field) ----------
  # Each row: a field, NOT, the values and how it combines with the next row.
  # For a question with a list of options the values are picked from that list
  # (labels shown, codes stored), so a condition can't name an option that
  # doesn't exist. Other questions take values typed with commas.
  blank_cond_row <- function() list(field = "", not = FALSE, vals = character(), op = "AND")
  split_vals <- function(f, v) {
    if (is.null(v)) return(character())
    if (length(rv$schema$OPTS[[f %||% ""]])) return(as.character(v[nzchar(v)]))
    v <- trimws(strsplit(paste(v, collapse = ","), ",", fixed = TRUE)[[1]])
    v[nzchar(v)]
  }
  vals_widget <- function(id, f, cur) {
    sch <- rv$schema
    if (is.null(sch) || !nzchar(f %||% ""))
      return(textInput(id, NULL, value = "", placeholder = "choose a question first", width = "100%"))
    opts <- sch$OPTS[[f]]
    if (length(opts)) {
      lab <- opt_label(sch, f, opts)
      ch <- setNames(opts, ifelse(lab == opts, opts, sprintf("%s (%s)", lab, opts)))
      odd <- setdiff(cur, opts)   # values that aren't options: shown so they can be removed
      if (length(odd)) ch <- c(ch, setNames(odd, paste(odd, "- not an option")))
      selectizeInput(id, NULL, choices = ch, selected = cur, multiple = TRUE, width = "100%",
                     options = list(placeholder = "choose the answers", plugins = list("remove_button")))
    } else textInput(id, NULL, value = paste(cur, collapse = ","), width = "100%",
                     placeholder = "answers, separated by commas")
  }
  cond_rows <- function(prefix, more_btn, less_btn) {
    seed <- reactiveVal(list(blank_cond_row()))
    id <- function(what, i) sprintf("%s_%s_%d", prefix, what, i)
    capture <- function() {
      n <- length(isolate(seed()))
      lapply(seq_len(n), function(i) {
        f <- isolate(input[[id("field", i)]]) %||% ""
        list(field = f, not = identical(isolate(input[[id("not", i)]]), "not"),
             vals = split_vals(f, isolate(input[[id("vals", i)]])),
             op = isolate(input[[id("op", i)]]) %||% "AND")
      })
    }
    observeEvent(input[[more_btn]], seed(c(capture(), list(blank_cond_row()))))
    observeEvent(input[[less_btn]], { cur <- capture(); if (length(cur) > 1) seed(cur[-length(cur)]) })
    made <- integer()
    ensure_vals_output <- function(i) {
      if (i %in% made) return()
      made <<- c(made, i)
      local({
        ii <- i
        output[[id("valsui", ii)]] <- renderUI({
          f <- input[[id("field", ii)]] %||% ""
          s <- seed(); r <- if (ii <= length(s)) s[[ii]] else blank_cond_row()
          vals_widget(id("vals", ii), f, if (identical(f, r$field)) r$vals else character())
        })
      })
    }
    # Each row reads as a sentence: [question] [is / is not] [answers], with
    # "and" or "or" between rows.
    ui <- function() {
      sch <- rv$schema; if (is.null(sch)) return(NULL)
      rows <- seed(); n <- length(rows)
      fc <- fields_by_section(sch, none = "(choose a question)")
      lapply(seq_len(n), function(i) {
        r <- rows[[i]]; ensure_vals_output(i)
        tagList(
          div(class = "cond-row",
            if (i == 1) tags$label(class = "control-label", "Ask it only when"),
            selectInput(id("field", i), NULL, choices = fc, selected = r$field, width = "100%"),
            div(class = "cond-line",
              div(class = "cond-is",
                selectInput(id("not", i), NULL, choices = c("is" = "is", "is not" = "not"),
                            selected = if (isTRUE(r$not)) "not" else "is", selectize = FALSE, width = "100%")),
              div(class = "cond-vals", uiOutput(id("valsui", i))))),
          if (i < n) div(class = "cond-join",
            selectInput(id("op", i), NULL, choices = c("and" = "AND", "or" = "OR"),
                        selected = r$op, selectize = FALSE, width = "80px")))
      })
    }
    # The rule in words, under the rows, updated as they change.
    words <- function() {
      sch <- rv$schema; if (is.null(sch)) return(NULL)
      n <- length(seed())
      rows <- lapply(seq_len(n), function(i) {
        f <- input[[id("field", i)]] %||% ""
        list(field = f, values = split_vals(f, input[[id("vals", i)]]),
             not = identical(input[[id("not", i)]], "not"), op = input[[id("op", i)]] %||% "AND")
      })
      unfinished <- which(vapply(rows, function(r) nzchar(r$field) && !length(r$values), logical(1)))
      w <- condition_words(sch, Filter(function(r) nzchar(r$field) && length(r$values), rows))
      div(class = "rs-cond-words",
        tags$b("In words: "), w$lead,
        if (length(w$items)) tags$ul(lapply(w$items, tags$li)),
        if (length(unfinished)) div(class = "rs-cond-unfinished",
          sprintf("Condition %s has no answers chosen yet, so it is left out.",
                  paste(unfinished, collapse = " and "))))
    }
    collect <- function() {
      rows <- Filter(function(r) nzchar(r$field) && length(r$vals), capture())
      lapply(rows, function(r) list(field = r$field, values = r$vals, not = r$not, op = r$op))
    }
    list(seed = seed, ui = ui, words = words, collect = collect)
  }

  add_rows <- cond_rows("cond", "btn_addf_cond_more", "btn_addf_cond_less")
  output$cond_rows_ui <- renderUI({
    tagList(add_rows$ui(),
      fluidRow(
        column(6, actionButton("btn_addf_cond_more", "Add condition", icon = icon("plus"),
                               class = "rs-block", style = "font-size:.9em;")),
        column(6, actionButton("btn_addf_cond_less", "Remove last", icon = icon("minus"),
                               class = "rs-block", style = "font-size:.9em;"))))
  })
  output$cond_words_ui <- renderUI(add_rows$words())

  output$addf_place_ui <- renderUI({
    sch <- rv$schema; if (is.null(sch)) return(NULL)
    selectInput("addf_place", "Place it:", choices = field_positions(sch), selected = "$")
  })

  # Uploaded figures are remembered with the field they were chosen for, so an
  # old upload is never applied to another field.
  addf_upload  <- reactiveVal(NULL)
  editf_upload <- reactiveVal(NULL)
  observeEvent(input$addf_figure, addf_upload(input$addf_figure))
  observeEvent(input$editf_figure, editf_upload(list(field = input$editf_field, file = input$editf_figure)))
  observeEvent(input$editf_field, editf_upload(NULL), ignoreInit = TRUE)

  observeEvent(input$btn_add_field, {
    tryCatch({
      nm   <- trimws(input$addf_name   %||% "")
      type_ <- input$addf_type %||% "TEXT"
      prm  <- trimws(input$addf_prompt %||% nm)
      if (toupper(nm) %in% c(rv$schema$fields, "DATEOFDATAENTRY", "SCHEMAVERSION"))
        stop(sprintf("there is already a field called %s. Pick another name, or use Edit field.", toupper(nm)))
      is_num <- toupper(type_) == "NUMERIC"; is_txt <- toupper(type_) == "TEXT"
      menu <- if (toupper(type_) == "MENU") menu_from_editor(nm, input$addf_options) else NULL
      conds <- add_rows$collect()

      block <- build_field_block(
        nm, type_, prm,
        options = menu$options, menu_file = menu$menu_file,
        help = input$addf_help,
        figure = if (!is.null(addf_upload()))
                   save_figure_file(nm, addf_upload()$datapath, addf_upload()$name, SCHEMAS_DIR) else NULL,
        figure_caption = input$addf_figure_caption,
        checks = strsplit(input$addf_checks %||% "", "\n", fixed = TRUE)[[1]],
        required = isTRUE(input$addf_required),
        carry    = isTRUE(input$addf_carry),
        min_val  = if (is_num && nzchar(input$addf_min %||% "")) input$addf_min else NULL,
        max_val  = if (is_num && nzchar(input$addf_max %||% "")) input$addf_max else NULL,
        pattern  = if ((is_txt || is_num) && nzchar(input$addf_pattern %||% "")) input$addf_pattern else NULL,
        pattern_message = input$addf_pattern_message,
        conditions = conds)
      new_text <- paste0(sub("\\s+$", "", input$schema_text), "\n\n", block, "\n")
      place <- input$addf_place %||% "$"
      if (!identical(place, "$")) new_text <- move_cfg_field(new_text, nm, place)
      sch <- check_schema(new_text, SCHEMAS_DIR)
      save_schema_text(new_text, sch)
      notify_ok(sprintf("Added '%s'. To answer it for records you already have: View records, then Fill in a question.", nm))
      updateTextInput(session, "addf_name", value = "")
      updateTextInput(session, "addf_prompt", value = "")
      updateTextAreaInput(session, "addf_options", value = "")
      updateTextInput(session, "addf_help", value = "")
      updateTextInput(session, "addf_figure_caption", value = "")
      for (id in c("addf_min", "addf_max", "addf_pattern", "addf_pattern_message")) updateTextInput(session, id, value = "")
      updateTextAreaInput(session, "addf_checks", value = "")
      updateCheckboxInput(session, "addf_required", value = FALSE)
      updateCheckboxInput(session, "addf_carry", value = FALSE)
      addf_upload(NULL); shinyjs::reset("addf_figure")
      add_rows$seed(list(blank_cond_row()))
      menu_undo <<- NULL
    }, error = function(e) { undo_menu(); schema_refused("Could not add the field", e) })
  })

  # ---------- Reorder / Delete ----------
  output$reorder_ui <- renderUI({
    sch <- rv$schema
    if (is.null(sch)) return(NULL)
    selectInput("reorder_field", "Question:", choices = fields_by_section(sch),
                selected = isolate(input$reorder_field), size = 14, selectize = FALSE, width = "100%")
  })
  output$moveto_ui <- renderUI({
    sch <- rv$schema; f <- input$reorder_field
    if (is.null(sch) || is.null(f) || !nzchar(f)) return(NULL)
    selectInput("reorder_to", "Move it to:", choices = field_positions(sch, exclude = f), width = "100%")
  })
  apply_move <- function(f, new_text) {
    save_schema_text(new_text, check_schema(new_text, SCHEMAS_DIR))
    updateSelectInput(session, "reorder_field", selected = f)
  }
  move_field <- function(direction) {
    tryCatch({
      f <- input$reorder_field
      if (is.null(f) || !nzchar(f)) { notify_err("Pick a question first."); return() }
      apply_move(f, step_cfg_field(input$schema_text, f, direction))
    }, error = function(e) schema_refused("Could not move the question", e))
  }
  observeEvent(input$btn_field_up,   move_field("up"))
  observeEvent(input$btn_field_down, move_field("down"))
  observeEvent(input$btn_field_moveto, {
    tryCatch({
      f <- input$reorder_field; to <- input$reorder_to
      if (is.null(f) || !nzchar(f) || is.null(to)) { notify_err("Pick a question and where it goes."); return() }
      apply_move(f, move_cfg_field(input$schema_text, f, to))
      notify_ok(sprintf("Moved %s.", f))
    }, error = function(e) schema_refused("Could not move the question", e))
  })

  observeEvent(input$btn_field_del, {
    tryCatch({
      f <- input$reorder_field
      if (is.null(f) || !nzchar(f)) { notify_err("Pick a field."); return() }
      showModal(modalDialog(
        title = paste("Delete field:", f),
        p("This removes the field from the schema. Existing data in the CSV is not touched, but the field will no longer appear in the wizard."),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("confirm_delete_field", "Delete", class = "btn-danger")
        ), easyClose = FALSE
      ))
    }, error = function(e) notify_err(e$message))
  })

  observeEvent(input$confirm_delete_field, {
    tryCatch({
      f <- input$reorder_field
      removeModal()
      new_text <- delete_cfg_field(input$schema_text, f)
      save_schema_text(new_text, check_schema(new_text, SCHEMAS_DIR))
      notify_ok(sprintf("Deleted field %s.", f))
    }, error = function(e) schema_refused("Could not delete the field", e))
  })

  # ---------- Edit Field ----------
  output$editf_picker_ui <- renderUI({
    sch <- rv$schema
    if (is.null(sch)) return(p(em("Load a schema first.")))
    selectInput("editf_field", "Question to edit:", choices = fields_by_section(sch),
                selected = isolate(input$editf_field), width = "100%")
  })

  # Re-render the form whenever the user picks a different field
  # or clicks "Reset to current".
  editf_reset_trigger <- reactiveVal(0)
  observeEvent(input$btn_edit_field_reset, { editf_reset_trigger(editf_reset_trigger() + 1) })

  output$editf_form_ui <- renderUI({
    sch <- rv$schema
    f <- input$editf_field
    editf_reset_trigger()   # take dependency so Reset re-fires this
    if (is.null(sch) || is.null(f) || !nzchar(f)) return(NULL)

    type_  <- toupper(sch$TYPES[[f]] %||% "TEXT")
    prompt <- prompt_label(sch$PROMPTS[[f]] %||% f)
    opts   <- sch$OPTS[[f]] %||% character()
    mn     <- sch$MIN[[f]]
    mx     <- sch$MAX[[f]]
    pat    <- sch$PATTERN[[f]]
    req    <- f %in% sch$REQUIRED
    car    <- f %in% sch$CARRY
    conds  <- sch$CONDS[[f]] %||% list()

    tagList(
      tags$small(class = "rs-setting-note",
                 sprintf("Field %s. The schema is checked before anything is saved.", f)),
      br(), br(),
      selectInput("editf_type", "Type of answer:", selected = type_,
                  choices = c(FIELD_TYPES, if (!type_ %in% FIELD_TYPES) setNames(type_, type_))),
      textInput("editf_prompt", "Question, as analysts see it:", value = prompt, width = "100%"),
      textInput("editf_help", "Help shown under the question (optional):",
                value = sch$HELP[[f]] %||% "", width = "100%"),
      if (!is.null(sch$FIGURES[[f]]))
        div(class = "rs-field-note", style = "margin-bottom:6px;",
            "Current figure: ", tags$code(sch$FIGURES[[f]]$path),
            if (is.null(figure_file(sch, f))) span(class = "rs-err-text", " (file not found)"),
            checkboxInput("editf_figure_remove", "Remove the figure", FALSE)),
      fileInput("editf_figure", if (is.null(sch$FIGURES[[f]])) FIGURE_LABEL else "Replace the figure:",
                accept = c(".png", ".jpg", ".jpeg", ".gif", ".svg", ".webp"), width = "100%"),
      textInput("editf_figure_caption", "Figure caption or source (optional):",
                value = sch$FIGURES[[f]]$caption %||% "", width = "100%"),
      conditionalPanel("input.editf_type == 'MENU'",
        textAreaInput("editf_options", MENU_OPTIONS_LABEL,
                      value = format_option_lines(sch, f),
                      width = "100%", height = "140px")),
      conditionalPanel("input.editf_type == 'NUMERIC'",
        fluidRow(
          column(6, textInput("editf_min", "Min value:",
                              value = if (!is.null(mn) && !is.na(mn)) as.character(mn) else "")),
          column(6, textInput("editf_max", "Max value:",
                              value = if (!is.null(mx) && !is.na(mx)) as.character(mx) else "")))),
      conditionalPanel("input.editf_type == 'TEXT' || input.editf_type == 'NUMERIC'",
        textInput("editf_pattern", "Regex pattern (optional):",
                  value = pat %||% ""),
        textInput("editf_pattern_message", PATTERN_MESSAGE_LABEL,
                  value = sch$PATTERN_MESSAGE[[f]] %||% "", width = "100%")),
      textAreaInput("editf_checks", CHECKS_LABEL,
                    value = paste(vapply(sch$CHECKS[[f]] %||% list(), `[[`, "", "text"), collapse = "\n"),
                    width = "100%", height = "70px"),
      checkboxInput("editf_required", "Required", value = req),
      checkboxInput("editf_carry",    "Carry over to next record", value = car)
    )
  })

  # The question's lines in the schema file, beside the form. They show what is
  # saved now, and change as soon as a save rewrites them.
  file_lines_ui <- function(f, note) {
    if (is.null(f) || !nzchar(f)) return(NULL)
    blk <- get_cfg_field_block(input$schema_text %||% "", f)
    if (!nzchar(blk %||% "")) return(NULL)
    div(class = "rs-file-lines",
      p(strong("In the schema file")),
      p(class = "help-block", note),
      # long condition lines may break after a comma, and nowhere else
      tags$pre(HTML(gsub(",", ",<wbr>", htmltools::htmlEscape(blk), fixed = TRUE))))
  }
  output$editf_file_ui <- renderUI(file_lines_ui(input$editf_field,
    "What is saved now. Save changes rewrites these lines."))
  output$reorder_file_ui <- renderUI(file_lines_ui(input$reorder_field,
    "The question you have picked, as it is saved now."))

  # Edit-field condition rows: reloaded from the saved schema whenever another
  # question is picked or Reset is clicked.
  edit_rows <- cond_rows("editf_cond", "btn_editf_cond_more", "btn_editf_cond_less")
  observe({
    sch <- rv$schema
    f <- input$editf_field
    editf_reset_trigger()
    if (is.null(sch) || is.null(f) || !nzchar(f)) return()
    conds <- sch$CONDS[[f]] %||% list()
    rows <- lapply(conds, function(cnd) list(field = cnd$f %||% "", not = isTRUE(cnd$not),
                                             vals = as.character(cnd$v), op = if (isTRUE(cnd$or)) "OR" else "AND"))
    isolate(edit_rows$seed(if (length(rows)) rows else list(blank_cond_row())))
  })
  output$editf_cond_rows_ui <- renderUI({
    if (is.null(input$editf_field) || !nzchar(input$editf_field)) return(NULL)
    edit_rows$ui()
  })
  output$editf_cond_words_ui <- renderUI({
    if (is.null(input$editf_field) || !nzchar(input$editf_field)) return(NULL)
    edit_rows$words()
  })

  observeEvent(input$btn_edit_field_save, {
    tryCatch({
      sch <- rv$schema
      f <- input$editf_field
      if (is.null(sch) || is.null(f) || !nzchar(f)) {
        notify_err("Pick a field first."); return()
      }
      type_  <- input$editf_type  %||% "TEXT"
      is_num <- toupper(type_) == "NUMERIC"; is_txt <- toupper(type_) == "TEXT"
      prompt <- trimws(input$editf_prompt %||% f)
      old_block <- get_cfg_field_block(input$schema_text, f)
      before <- tryCatch(build_schema(input$schema_text, SCHEMAS_DIR), error = function(e) NULL)
      menu <- NULL; menu_written <- FALSE
      if (toupper(type_) == "MENU") {
        unchanged <- identical(trimws(input$editf_options %||% ""),
                               trimws(format_option_lines(sch, f)))
        menu_written <- !(unchanged && !is.null(sch$MENU_FILES[[f]]))
        menu <- if (unchanged && !is.null(sch$MENU_FILES[[f]]))
                  list(options = NULL, menu_file = sch$MENU_FILES[[f]])
                else menu_from_editor(f, input$editf_options, existing = sch$MENU_FILES[[f]])
      }
      conds <- edit_rows$collect()
      # a condition whose answers are the same keeps them in the order written
      orig <- if (is.null(before)) list() else before$CONDS[[f]] %||% list()
      conds <- lapply(seq_along(conds), function(i) {
        cn <- conds[[i]]; o <- if (i <= length(orig)) orig[[i]] else NULL
        if (!is.null(o) && identical(o$f, cn$field) && setequal(as.character(o$v), cn$values))
          cn$values <- as.character(o$v)
        cn
      })

      up <- editf_upload()
      fig_path <- if (!is.null(up) && identical(up$field, f))
                    save_figure_file(f, up$file$datapath, up$file$name, SCHEMAS_DIR)
                  else if (isTRUE(input$editf_figure_remove)) NULL
                  else sch$FIGURES[[f]]$path
      new_block <- build_field_block(
        f, type_, prompt,
        figure = fig_path, figure_caption = input$editf_figure_caption,
        options = menu$options, menu_file = menu$menu_file,
        help = input$editf_help,
        checks = strsplit(input$editf_checks %||% "", "\n", fixed = TRUE)[[1]],
        extra_lines = unmanaged_block_lines(old_block),
        required = isTRUE(input$editf_required),
        carry    = isTRUE(input$editf_carry),
        min_val  = if (is_num && nzchar(input$editf_min %||% ""))     input$editf_min     else NULL,
        max_val  = if (is_num && nzchar(input$editf_max %||% ""))     input$editf_max     else NULL,
        pattern  = if ((is_txt || is_num) && nzchar(input$editf_pattern %||% "")) input$editf_pattern else NULL,
        pattern_message = input$editf_pattern_message,
        conditions = conds)

      new_text <- replace_cfg_field(input$schema_text, f, new_block)
      after <- check_schema(new_text, SCHEMAS_DIR)   # validated before writing
      # Nothing that the app reads has changed: leave the file exactly as it is.
      if (!menu_written && is.null(up) && !is.null(before) &&
          identical(field_definition(before, f), field_definition(after, f))) {
        notify_ok(sprintf("Nothing to save: '%s' is unchanged.", f))
        return()
      }
      save_schema_text(new_text, after)
      editf_upload(NULL)
      menu_undo <<- NULL
      notify_ok(sprintf("Updated field '%s'.", f))
      log_info(sprintf("Schema edit: field %s updated", f))
    }, error = function(e) { undo_menu(); schema_refused("Could not save the field", e) })
  })
}
