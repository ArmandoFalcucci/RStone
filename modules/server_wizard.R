# modules/server_wizard.R
# Data entry: one question at a time, option keys, section strip,
# click-to-change answers, carried values, inline errors, the side panels,
# save confirmation, and image upload for IMAGE fields (renamed to
# <RecordID>.<ext>).

setup_wizard_server <- function(input, output, session, rv, shared) {

  notify_ok  <- function(msg) {
    rv$notif_ok <- msg; shinyjs::show("notif_ok")
    shinyjs::delay(2500, shinyjs::hide("notif_ok"))
  }
  notify_err <- function(msg) {
    rv$notif_err <- msg; shinyjs::show("notif_err")
    shinyjs::delay(4500, shinyjs::hide("notif_err"))
    log_warn(msg)
  }

  # ---------- ID uniqueness ----------
  id_field_name <- function() {
    sch <- rv$schema; if (is.null(sch)) return(NULL)
    sch$UNIQUE[1] %||% sch$fields[1]
  }
  # TRUE if `val` already exists in the data for the ID field, other than the
  # record currently being edited (rv$editing_id).
  id_is_duplicate <- function(val) {
    if (is_empty_val(val)) return(FALSE)
    idf <- id_field_name()
    if (is.null(idf) || is.null(rv$data) || !idf %in% names(rv$data)) return(FALSE)
    editing <- rv$editing_id %||% ""
    if (!is_empty_val(editing) &&
        identical(as.character(val), as.character(editing))) return(FALSE)
    col <- as.character(rv$data[[idf]])
    any(!is.na(col) & col == as.character(val))
  }

  # ---------- field navigation ----------
  next_visible <- function(s) {
    sch <- rv$schema; if (is.null(sch)) return(NA_integer_)
    if (s > length(sch$fields)) return(NA_integer_)
    for (i in s:length(sch$fields)) {
      f <- sch$fields[i]
      type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
      if (type_ == "DATETIME") next
      if (!length(sch$CONDS[[f]]) || eval_conds(sch$CONDS[[f]], rv$entries))
        return(i)
    }
    NA_integer_
  }
  prev_visible <- function(s) {
    sch <- rv$schema; if (is.null(sch) || s < 1) return(NA_integer_)
    for (i in s:1) {
      f <- sch$fields[i]
      type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
      if (type_ == "DATETIME") next
      if (!length(sch$CONDS[[f]]) || eval_conds(sch$CONDS[[f]], rv$entries))
        return(i)
    }
    NA_integer_
  }

  current_field <- reactive({
    if (!isTRUE(rv$setup_done) || is.null(rv$schema)) return(NULL)
    fl <- rv$fill
    if (!is.null(fl)) {                       # filling in earlier records
      sch <- rv$schema; f <- fl$field; i <- match(f, sch$fields)
      if (is.na(i)) return(NULL)
      return(list(idx = i, field = f, type = toupper(sch$TYPES[[f]] %||% "TEXT"),
                  opts = sch$OPTS[[f]], prompt = prompt_label(sch$PROMPTS[[f]] %||% f),
                  required = FALSE, section = sch$SECTIONS[[f]] %||% ""))
    }
    i <- next_visible(rv$step)
    if (is.na(i)) return(NULL)
    sch <- rv$schema; f <- sch$fields[i]
    list(idx = i, field = f,
         type = toupper(sch$TYPES[[f]] %||% "TEXT"),
         opts = sch$OPTS[[f]],
         prompt = prompt_label(sch$PROMPTS[[f]] %||% f),
         required = field_is_required(f, rv$entries, sch),
         section = sch$SECTIONS[[f]] %||% "")
  })
  rv$current_field_fn <- current_field
  shared$current_field <- current_field

  # ---------- navigation helpers ----------
  OPT_KEYS <- c(as.character(1:9), "0", letters)

  field_visible <- function(f, entries = rv$entries) {
    sch <- rv$schema
    if (toupper(sch$TYPES[[f]] %||% "TEXT") == "DATETIME") return(FALSE)
    !length(sch$CONDS[[f]]) || eval_conds(sch$CONDS[[f]], entries)
  }
  # First visible field at or after s that hasn't been answered yet.
  next_unconfirmed_visible <- function(s) {
    sch <- rv$schema; if (is.null(sch) || s > length(sch$fields)) return(NA_integer_)
    for (i in s:length(sch$fields)) {
      f <- sch$fields[i]
      if (field_visible(f) && !(f %in% rv$confirmed)) return(i)
    }
    NA_integer_
  }

  # ---------- UI ----------
  section_strip <- function(cf) {
    sch <- rv$schema; secs <- sch$SECTION_ORDER
    if (!length(secs)) {
      pct <- round(100 * (cf$idx - 1) / max(length(sch$fields), 1))
      return(div(class = "wiz-sections",
                 div(class = "wiz-sec current", style = sprintf("--rs-sec-pct:%d%%;", pct),
                     span(class = "bar"))))
    }
    cur <- match(cf$section, secs)
    div(class = "wiz-sections", role = "navigation", `aria-label` = "Sections",
      lapply(seq_along(secs), function(i) {
        s <- secs[i]
        flds <- sch$fields[vapply(sch$fields, function(f) identical(sch$SECTIONS[[f]] %||% "", s), logical(1))]
        vis  <- flds[vapply(flds, field_visible, logical(1))]
        if (!is.na(cur) && i == cur) {
          pos <- match(cf$field, vis); if (is.na(pos)) pos <- 1
          pct <- round(100 * (pos - 1) / max(length(vis), 1))
          return(div(class = "wiz-sec current", style = sprintf("--rs-sec-pct:%d%%;", pct),
                     span(class = "name", s, span(class = "of", sprintf("%d of %d", i, length(secs)))),
                     span(class = "bar")))
        }
        state <- if (!length(vis)) "skipped" else if (!is.na(cur) && i < cur) "done" else "todo"
        lbl <- switch(state,
                      done    = sprintf("%s: go back to this section", s),
                      skipped = sprintf("%s: doesn't apply to this record", s),
                      todo    = sprintf("%s: still to come", s))
        tags$button(type = "button", class = paste("wiz-sec", state), `data-sec` = s,
                    title = lbl, `aria-label` = lbl,
                    disabled = if (state != "done") NA else NULL,
                    span(class = "bar"))
      }))
  }

  output$wizard_ui <- renderUI({
    if (!isTRUE(rv$setup_done)) {
      return(div(class = "wiz-card",
                 h3(icon("hourglass-half"), " Setting up"),
                 p("Complete the welcome dialog to begin."),
                 actionButton("btn_open_welcome", "Open the welcome dialog", icon = icon("play"),
                              class = "rs-primary")))
    }
    cf <- current_field()
    if (is.null(cf)) {
      return(div(class = "wiz-card wiz-done",
                 h3(icon("circle-check"), " Record complete"),
                 p("Saving and starting the next record.")))
    }
    sch <- rv$schema
    f      <- cf$field
    cur_v  <- rv$entries[[f]] %||% ""
    type_  <- cf$type
    err    <- rv$wiz_error

    isolate({ rv$live_field <- f; rv$live_value <- as.character(cur_v) })

    style <- rv$config$menu_style %||% "buttons"
    is_menu <- type_ %in% c("MENU", "BOOLEAN")
    opts <- cf$opts %||% character()
    use_buttons <- is_menu && ((style == "buttons") ||
                               (style == "auto" && length(opts) > 0 && length(opts) <= 6))

    inp <- if (is_menu) {
      if (use_buttons) {
        div(class = "wiz-buttons", role = "group", `aria-label` = cf$prompt, tabindex = "-1",
            tags$input(type = "hidden", id = "wiz_input", name = "wiz_input", value = cur_v),
            lapply(seq_along(opts), function(j) {
              o <- opts[j]
              k <- if (j <= length(OPT_KEYS)) OPT_KEYS[j] else NULL
              d <- opt_def(sch, f, o)
              cls <- paste("wiz-opt-btn", if (identical(as.character(o), cur_v)) "selected" else "")
              tags$button(type = "button", class = cls, `data-value` = o,
                          `data-key` = k,
                          `data-def` = if (nzchar(d)) d else NULL,
                          title = if (nzchar(d)) d else NULL,
                          if (!is.null(k)) span(class = "kc", `aria-hidden` = "true", k),
                          span(class = "opt", opt_label(sch, f, o)))
            }))
      } else {
        selectizeInput("wiz_input", label = NULL,
                       choices = c("---" = "", opt_choices(sch, f)),
                       selected = cur_v, width = "100%",
                       options = list(placeholder = "Type to filter, then press Enter"))
      }
    } else if (type_ %in% c("NUMERIC", "INSTRUMENT")) {
      # A text box (not <input type=number>): accepts "12,5" as well as "12.5",
      # can't be changed by an accidental mouse-wheel scroll, and works with
      # the on-screen number pad.
      tagList(
        div(class = "form-group shiny-input-container", style = "width:100%;",
            tags$input(id = "wiz_input", type = "text", class = "form-control",
                       value = cur_v, inputmode = "decimal", autocomplete = "off",
                       spellcheck = "false", `aria-label` = cf$prompt,
                       placeholder = "Number")),
        div(class = "wiz-keypad", `aria-hidden` = "true",
            lapply(c("7","8","9","4","5","6","1","2","3",".","0","back"), function(k)
              tags$button(type = "button", `data-k` = k, tabindex = "-1",
                          if (k == "back") HTML("&#9003;") else k))))
    } else if (type_ == "NOTE") {
      textAreaInput("wiz_input", label = NULL, value = cur_v,
                    width = "100%", height = "120px",
                    placeholder = "Type notes")
    } else if (type_ == "IMAGE") {
      id_field <- sch$UNIQUE[1] %||% sch$fields[1]
      id_val   <- isolate(rv$entries[[id_field]]) %||% ""
      tagList(
        if (!nzchar(id_val))
          div(class = "rs-banner warn",
              icon("circle-info"), " Set the ", strong(id_field),
              " first for a tidy file name. Without it the image is named with a timestamp.")
        else NULL,
        fileInput("wiz_image_upload", label = NULL,
                  accept = c("image/png","image/jpeg","image/jpg",
                             "image/gif","image/webp"),
                  buttonLabel = "Choose image…",
                  placeholder = "No file selected"),
        textInput("wiz_input",
                  label = "Path (filled in on upload, or type one):",
                  value = cur_v, width = "100%"),
        if (nzchar(cur_v) && file.exists(cur_v))
          tags$img(src = base64enc::dataURI(file = cur_v),
                   style = "max-width:100%;max-height:220px;margin-top:10px;border:1px solid var(--rs-line);border-radius:6px;")
        else if (nzchar(cur_v))
          div(class = "rs-banner warn", "File not found - the path will still be saved.")
        else NULL
      )
    } else {
      textInput("wiz_input", label = NULL, value = cur_v, width = "100%",
                placeholder = "Type, then press Enter")
    }

    range_hint <- if (type_ %in% c("NUMERIC","INSTRUMENT") &&
                       (!is.null(sch$MIN[[f]]) || !is.null(sch$MAX[[f]]))) {
      mn <- sch$MIN[[f]]; mx <- sch$MAX[[f]]
      txt <- if (!is.null(mn) && !is.null(mx)) sprintf("%s to %s", mn, mx)
             else if (!is.null(mn)) sprintf("at least %s", mn) else sprintf("at most %s", mx)
      span(class = "wiz-range", txt)
    } else NULL

    hint <- if (is_menu && !use_buttons) "Type to filter the list, then press Enter."
            else if (type_ == "NOTE") "Press Enter to continue, Shift+Enter for a new line."
            else if (type_ == "IMAGE") "Upload a photo or type a path, then choose Next."
            else if (type_ %in% c("NUMERIC","INSTRUMENT")) "Use a point or a comma for decimals."
            else NULL

    fl <- rv$fill
    if (!is.null(fl))
      hint <- "Next saves the answer and opens the next record. Skip leaves this record as it is."
    div(class = paste("wiz-card", if (!is.null(fl)) "wiz-filling"), `data-token` = card_token(cf),
        # "choose": on a list with nothing chosen yet, Enter doesn't pick the first option
        `data-enter` = appearance_value(rv$config, "enter_mode"),
      if (is.null(fl)) section_strip(cf) else
        div(class = "wiz-fill", role = "status",
            div(class = "what", icon("list-check"), " Filling in earlier records"),
            div(class = "where", sprintf("Record %d of %d", fl$pos, length(fl$ids)),
                span(class = "rs-mono", fl$ids[fl$pos])),
            actionButton("btn_fill_stop", "Stop", class = "wiz-btn btn-skip")),
      if (!is_empty_val(rv$editing_id))
        div(class = "wiz-editing", icon("pen"), " Editing ", span(class = "rs-mono", rv$editing_id)),
      if (isTRUE(rv$jump_once))
        div(class = "rs-banner active", icon("rotate-left"),
            "Changing an earlier answer. Next takes you back to where you were."),
      h2(class = "wiz-q", id = "wiz_prompt", cf$prompt, range_hint,
         if (cf$required) span(class = "wiz-req", "Required") else NULL),
      if (!is.null(sch$HELP[[f]])) p(class = "wiz-help", sch$HELP[[f]]),
      if (!is.null(sch$FIGURES[[f]])) {
        fg <- sch$FIGURES[[f]]
        src <- tryCatch(figure_src(sch, f, SCHEMAS_DIR), error = function(e) NULL)
        tags$button(type = "button", class = "wiz-fig-btn",
                    `data-src` = src %||% "", `data-caption` = fg$caption,
                    `data-missing` = if (is.null(src)) paste("Figure file not found:", fg$path) else NULL,
                    `data-title` = cf$prompt,
                    icon("image"), " View figure")
      },
      div(class = "wiz-input", inp),
      if (is_menu && use_buttons && length(sch$DEFS[[f]])) {
        d0 <- opt_def(sch, f, cur_v)
        div(class = "wiz-def", id = "wiz_def", `aria-live` = "polite",
            `data-empty` = "Move to an option to see its definition.",
            if (nzchar(d0)) d0 else span(class = "muted", "Move to an option to see its definition."))
      },
      if (!is.null(err) && nzchar(err))
        div(class = "wiz-error", role = "alert", icon("triangle-exclamation"), err),
      if (!is.null(rv$wiz_warning) && nzchar(rv$wiz_warning))
        div(class = "wiz-warning", role = "alert", icon("circle-exclamation"),
            span(rv$wiz_warning),
            div(class = "how", if (is_menu && use_buttons)
                  "Choose the same answer again to keep it, or pick another."
                else "Press Enter again to keep this value, or correct it.")),
      if (!is.null(hint)) div(class = "wiz-hint", hint),
      div(class = "wiz-nav",
        actionButton("btn_back", span(icon("arrow-left"), "Back",
                                      span(class = "kc", "Shift+Enter")),
                     class = "wiz-btn btn-back"),
        div(
          if (!cf$required)
            actionButton("btn_skip", span("Skip", span(class = "kc", "Esc")),
                         class = "wiz-btn btn-skip"),
          actionButton("btn_next", span("Next", span(class = "kc", "Enter")),
                       class = "wiz-btn btn-next")
        )
      )
    )
  })

  # ---------- side panel: this record ----------
  output$summary_ui <- renderUI({
    if (is.null(rv$schema)) return(NULL)
    e <- rv$entries; sch <- rv$schema
    e_view <- e
    live_v <- rv$live_value; live_f <- rv$live_field
    if (!is.null(live_f) && nzchar(live_v) &&
        (is_empty_val(e_view[[live_f]]) || e_view[[live_f]] != live_v)) {
      e_view[[live_f]] <- live_v
    }
    show_set <- unique(c(rv$confirmed,
                         if (!is.null(live_f) && nzchar(live_v)) live_f))
    show_set <- intersect(show_set, names(e_view))
    show_set <- show_set[vapply(show_set, function(k) !is_empty_val(e_view[[k]]),
                                logical(1))]
    show_set <- intersect(sch$fields, show_set)
    # The answer to keep in view: the one being typed, otherwise the last
    # answer before the current question (the one just given).
    anchor <- if (!is.null(live_f) && live_f %in% show_set) live_f else {
      cf <- current_field()
      before <- if (is.null(cf)) show_set else show_set[match(show_set, sch$fields) < cf$idx]
      if (length(before)) before[length(before)] else NULL
    }

    div(class = "rs-panel rs-record",
      h4("This record",
         if (!is.null(rv$fill)) span(class = "sub", "filling in")
         else {
           # the ID stays visible in the title once the list has scrolled
           idf <- sch$UNIQUE[1] %||% sch$fields[1]
           id_now <- if (idf %in% show_set) as.character(e_view[[idf]]) else ""
           lab <- c(if (!is_empty_val(rv$editing_id)) "editing", if (nzchar(id_now)) id_now)
           if (length(lab)) span(class = "sub", paste(lab, collapse = " "))
         }),
      if (!length(show_set))
        div(class = "rs-empty", "Answers appear here as you go.")
      else
        div(class = "rs-rows",
          lapply(show_set, function(k) {
            is_live <- !is.null(live_f) && identical(k, live_f)
            lbl <- prompt_label(sch$PROMPTS[[k]] %||% k)
            val <- opt_label(sch, k, as.character(e_view[[k]]))
            cls <- paste(c("rs-row", if (is_live) "live", if (identical(k, anchor)) "anchor"), collapse = " ")
            if (is_live || !is.null(rv$fill))
              div(class = cls, `data-f` = k, span(class = "k", lbl), span(class = "v", val))
            else
              tags$button(type = "button", class = cls, `data-f` = k,
                          title = sprintf("Change %s", lbl),
                          span(class = "k", lbl), span(class = "v", val))
          })),
      if (length(setdiff(show_set, live_f)) && is.null(rv$fill))
        div(class = "rs-empty", style = "margin-top:8px;font-size:.85em;",
            "Click an answer to change it."))
  })

  # ---------- side panel: last saved ----------
  last_record <- reactive({
    df <- rv$data; sch <- rv$schema
    if (is.null(sch) || is.null(df) || !nrow(df)) return(NULL)
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    ls <- rv$last_saved
    if (!is.null(ls)) {
      hit <- which(!is.na(df[[idf]]) & as.character(df[[idf]]) == as.character(ls$id))
      if (length(hit)) return(list(rec = df[hit[length(hit)], , drop = FALSE], mine = TRUE, time = ls$time))
    }
    list(rec = df[nrow(df), , drop = FALSE], mine = FALSE, time = NULL)
  })

  output$last_saved_ui <- renderUI({
    lr <- last_record(); sch <- rv$schema
    if (is.null(lr)) return(div(class = "rs-panel rs-last", h4("Last saved"),
                                div(class = "rs-empty", "Nothing saved yet.")))
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    rec <- lr$rec
    id  <- as.character(rec[[idf]][1] %||% "")
    when <- if (!is.null(lr$time)) paste("Saved at", format(lr$time, "%H:%M"))
            else paste("Last record in the file", if (!is_empty_val(rec$DATEOFDATAENTRY[1]))
                         paste0("(", substr(rec$DATEOFDATAENTRY[1], 1, 16), ")") else "")
    shown <- Filter(function(f) !is_empty_val(rec[[f]][1]), setdiff(sch$fields, idf))
    shown <- head(shown, 4)
    div(class = "rs-panel rs-last",
      h4(if (isTRUE(lr$mine)) "Last saved" else "Last record"),
      div(class = "rs-last-id", if (nzchar(id)) id else "(no ID)"),
      div(class = "rs-last-when", when),
      if (length(shown))
        div(class = "rs-rows",
            lapply(shown, function(f) div(class = "rs-row",
              span(class = "k", prompt_label(sch$PROMPTS[[f]] %||% f)),
              span(class = "v", opt_label(sch, f, as.character(rec[[f]][1])))))),
      div(class = "rs-btn-row", style = "margin-top:10px;",
          actionButton("btn_last_edit", "Edit", icon = icon("pen")),
          actionButton("btn_last_dup", "New from this", icon = icon("copy"),
                       title = "Start a new record with these values (Ctrl+D)")))
  })
  observeEvent(input$btn_last_edit, {
    lr <- last_record(); if (is.null(lr)) return()
    shared$open_edit_modal(lr$rec)
  })
  observeEvent(input$btn_last_dup, {
    lr <- last_record(); if (is.null(lr)) return()
    load_into_wizard(lr$rec, dup = TRUE)
  })

  # ---------- side panel: today ----------
  output$session_ui <- renderUI({
    df <- rv$data
    today <- format(Sys.Date(), "%Y-%m-%d")
    n_today <- if (!is.null(df) && nrow(df) && "DATEOFDATAENTRY" %in% names(df))
      sum(substr(as.character(df$DATEOFDATAENTRY), 1, 10) == today, na.rm = TRUE) else 0
    saves <- rv$session_saves %||% as.POSIXct(character(0))
    pace <- if (length(saves) >= 2) {
      d <- as.numeric(diff(sort(saves)), units = "secs")
      d <- d[d > 0 & d < 15 * 60]          # ignore breaks
      if (length(d)) {
        s <- stats::median(d)
        if (s < 60) sprintf("%d s", round(s)) else sprintf("%d min %02d s", s %/% 60, round(s %% 60))
      } else "–"
    } else "–"
    div(class = "rs-panel rs-session",
      h4("Today", span(class = "sub", format(Sys.Date(), "%d %b %Y"))),
      tags$dl(class = "rs-stats",
        tags$dt("Entered today"), tags$dd(n_today),
        tags$dt("This session"),  tags$dd(length(saves)),
        tags$dt("Typical time per record"), tags$dd(pace),
        tags$dt("Records in file"), tags$dd(if (is.null(df)) 0 else nrow(df))))
  })

  # ---------- live value tracking ----------
  observeEvent(input$wiz_live, {
    val <- input$wiz_live$v %||% ""
    rv$live_value <- if (is.null(val)) "" else as.character(val)[1]
  }, ignoreNULL = TRUE)

  # ---------- IMAGE UPLOAD ----------
  # Fires when the user picks a file in fileInput("wiz_image_upload"). Copies
  # it into data/images/ with a name derived from the unique-ID field (or a
  # timestamp if ID isn't set yet) and updates the path text input so the
  # wizard's normal save path picks it up.
  observeEvent(input$wiz_image_upload, {
    req(input$wiz_image_upload)
    sch <- rv$schema; if (is.null(sch)) return()
    cf <- current_field()
    if (is.null(cf) || cf$type != "IMAGE") return()

    upl <- input$wiz_image_upload
    id_field <- sch$UNIQUE[1] %||% sch$fields[1]
    id_val   <- rv$entries[[id_field]] %||% ""

    ext <- tolower(tools::file_ext(upl$name))
    if (!nchar(ext) || !(ext %in% c("png","jpg","jpeg","gif","webp"))) {
      notify_err("Unsupported image format (use PNG, JPG, GIF, or WEBP).")
      return()
    }

    images_dir <- "data/images"
    if (!dir.exists(images_dir))
      tryCatch(dir.create(images_dir, recursive = TRUE),
               error = function(e) { notify_err(paste("Could not create",
                                                       images_dir, ":", e$message)); return() })

    base_name <- if (nzchar(id_val))
      gsub("[^A-Za-z0-9_.-]+", "_", as.character(id_val))
    else
      sprintf("image_%s", format(Sys.time(), "%Y%m%d_%H%M%S"))

    # Per-field suffix: if a record has multiple IMAGE fields, append the
    # field name so they don't clobber each other.
    image_fields <- sch$fields[vapply(sch$fields,
                                       function(ff) toupper(sch$TYPES[[ff]] %||% "TEXT") == "IMAGE",
                                       logical(1))]
    if (length(image_fields) > 1)
      base_name <- paste0(base_name, "_", cf$field)

    dest <- file.path(images_dir, paste0(base_name, ".", ext))

    ok <- tryCatch({
      file.copy(upl$datapath, dest, overwrite = TRUE)
      TRUE
    }, error = function(e) {
      notify_err(paste("Upload failed:", e$message))
      log_error(paste("Image upload failed:", e$message))
      FALSE
    })

    if (ok) {
      updateTextInput(session, "wiz_input", value = dest)
      rv$entries[[cf$field]] <- dest
      rv$live_value <- dest
      notify_ok(sprintf("Image saved as %s. Click Next to advance.", dest))
      log_info(sprintf("Image uploaded for record %s (%s): %s",
                       id_val, cf$field, dest))
    }
  }, ignoreNULL = TRUE)

  # ---------- which question an answer was given for ----------
  # The card carries a token (the field, plus the record position when filling
  # in). Every answer, skip and back sends it. One arriving for a question
  # that is no longer on screen (a second Enter or click pressed before the
  # next question appeared) is ignored, so it can't answer the next question.
  card_token <- function(cf) {
    if (is.null(cf)) return("")
    if (!is.null(rv$fill)) paste0(cf$field, "@", rv$fill$pos) else cf$field
  }
  is_stale <- function(ev) {
    k <- ev$k
    !is.null(k) && !identical(as.character(k), card_token(current_field()))
  }
  # A warned value is kept only by a press made while the warning was shown.
  # (An older page without the flag keeps the previous behaviour.)
  warning_seen <- function(ev) is.null(ev$w) || isTRUE(ev$w)

  # ---------- errors shown under the question ----------
  field_error <- function(msg) {
    rv$wiz_error <- msg
    session$sendCustomMessage("rstone_error_sound", list())
    log_warn(msg)
  }
  go_to <- function(idx) {
    rv$step <- idx; rv$live_value <- ""; rv$wiz_error <- NULL
    rv$wiz_warning <- NULL; rv$warn_ack <- NULL
  }
  # Soft check (CHECK= in the schema): show the warning and wait. The same
  # value confirmed a second time is kept.
  field_warning <- function(msg) {
    rv$wiz_warning <- msg
    session$sendCustomMessage("rstone_error_sound", list())
  }

  # ---------- save ----------
  do_save <- function() {
    tryCatch({
      sch <- rv$schema; if (is.null(sch)) return(invisible())
      e <- rv$entries
      for (i in seq_along(sch$fields)) {
        rf <- sch$fields[i]
        if (field_is_required(rf, e, sch) && is_empty_val(e[[rf]])) {
          if (!length(sch$CONDS[[rf]]) || eval_conds(sch$CONDS[[rf]], e)) {
            go_to(i)   # take the user straight to the missing answer
            field_error(sprintf("%s is required.", prompt_label(sch$PROMPTS[[rf]] %||% rf)))
            return(invisible(FALSE))
          }
        }
      }
      for (f in names(e)) {
        err <- validate_value(f, e[[f]], sch)
        if (!is.null(err)) {
          i <- match(f, sch$fields); if (!is.na(i)) go_to(i)
          field_error(sprintf("%s: %s", prompt_label(sch$PROMPTS[[f]] %||% f), err))
          return(invisible(FALSE))
        }
      }

      cols <- c("DATEOFDATAENTRY", sch$fields)
      rec  <- setNames(as.list(rep(NA_character_, length(cols))), cols)
      rec$DATEOFDATAENTRY <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      for (f in sch$fields) {
        v <- e[[f]]
        if (is_empty_val(v)) next
        if (toupper(sch$TYPES[[f]] %||% "TEXT") == "DATETIME") {
          rec[[f]] <- rec$DATEOFDATAENTRY; next
        }
        if (length(sch$CONDS[[f]]) && !eval_conds(sch$CONDS[[f]], e)) next
        rec[[f]] <- as.character(v[1])
      }
      new_row <- as.data.frame(rec, stringsAsFactors = FALSE, check.names = FALSE)
      new_row$SCHEMAVERSION <- sch$version_tag %||% schema_version_tag(sch)

      id_field <- sch$UNIQUE[1] %||% sch$fields[1]
      id_val <- if (id_field %in% names(new_row)) new_row[[id_field]][1] else ""
      editing <- rv$editing_id %||% ""
      is_edit <- !is_empty_val(editing)
      action  <- if (is_edit) "update" else "save"

      # Re-read the file under the lock and add/update just this record, so a
      # save from this tab can never undo changes made in another tab/window.
      res <- shared$apply_change(function(df) {
        if (is_edit) {
          orig <- setNames(list(editing), id_field)
          if (is.na(find_record_row(df, orig, id_field)))
            return(op_add_record(df, new_row, id_field))   # original gone: add as new
          if (!identical(as.character(id_val), as.character(editing)) &&
              !is_empty_val(id_val) &&
              any(!is.na(df[[id_field]]) & as.character(df[[id_field]]) == as.character(id_val)))
            stop(sprintf("ID '%s' already exists. Change it to a unique value.",
                         id_val), call. = FALSE)
          op_update_record(df, orig, as.list(new_row), id_field)
        } else {
          op_add_record(df, new_row, id_field)
        }
      })
      if (!isTRUE(res$ok)) {
        # Keep everything the user entered; they can fix the problem and
        # press Next again to retry.
        field_error(paste("Not saved.", res$msg))
        notify_err(paste("NOT saved:", res$msg))
        return(invisible(FALSE))
      }
      audit(action, id_val, rv$config$analyst %||% "")
      now <- Sys.time()
      rv$last_saved    <- list(id = id_val, time = now)
      rv$session_saves <- c(rv$session_saves %||% as.POSIXct(character(0)), now)
      session$sendCustomMessage("rstone_saved",
        list(id = if (is_empty_val(id_val)) "" else as.character(id_val),
             what = if (is_edit) "Updated" else "Saved"))

      prepare_next(e)
      invisible(TRUE)
    }, error = function(err) {
      log_error(paste("save crashed:", err$message))
      field_error(paste("Save error:", err$message))
      notify_err(paste("Save error:", err$message))
      invisible(FALSE)
    })
  }
  rv$do_save <- do_save
  shared$do_save <- do_save

  # The next record, as after a save: carried answers from `e` (the last
  # record) and the ID kept or incremented (Settings > Data entry).
  prepare_next <- function(e) {
      sch <- rv$schema
      carry <- list()
      for (c in sch$CARRY) carry[[c]] <- e[[c]]
      uf <- sch$UNIQUE[1]
      if (!is.null(uf)) {
        # "increment" = consecutive auto-numbering; "manual" = keep the ID so the
        # user edits it (the duplicate check stops an unchanged ID being re-saved).
        id_mode <- rv$config$id_mode %||% "manual"
        carry[[uf]] <- if (identical(id_mode, "increment")) next_id(e[[uf]]) else e[[uf]]
      }
      rv$editing_id <- NULL
      rv$entries    <- carry
      rv$live_field <- NULL
      rv$live_value <- ""
      rv$wiz_error  <- NULL
      rv$wiz_warning <- NULL; rv$warn_ack <- NULL
      rv$jump_once  <- FALSE
      # "Accept carried values": treat carried answers as already given, so
      # the next record starts at the first question that still needs one
      # (normally the ID). Click a value in "This record" to change it.
      if (identical(rv$config$carry_mode %||% "ask", "accept")) {
        keep <- names(carry)[vapply(names(carry), function(k) !is_empty_val(carry[[k]]), logical(1))]
        rv$confirmed      <- setdiff(keep, uf)
        rv$skip_confirmed <- TRUE
        first <- next_unconfirmed_visible(1L)
        rv$step <- if (is.na(first)) 1L else first
      } else {
        rv$confirmed      <- character()
        rv$skip_confirmed <- FALSE
        rv$step           <- 1L
      }
      invisible(TRUE)
  }

  # ---------- navigation observers ----------
  purge_unmet <- function() {
    sch <- rv$schema; if (is.null(sch)) return(invisible())
    for (iter in 1:10) {
      removed <- character()
      for (f in sch$fields) {
        if (length(sch$CONDS[[f]]) && !eval_conds(sch$CONDS[[f]], rv$entries)) {
          if (!is_empty_val(rv$entries[[f]])) {
            rv$entries[[f]] <- ""
            removed <- c(removed, f)
          }
        }
      }
      if (!length(removed)) break
      rv$confirmed <- setdiff(rv$confirmed, removed)
    }
    invisible()
  }

  # Move on after answering field `idx`. Normally that's the next question;
  # after going back to change an answer (or with carried values accepted)
  # it skips questions that already have an answer.
  advance_from <- function(idx) {
    skip <- isTRUE(rv$jump_once) || isTRUE(rv$skip_confirmed)
    rv$jump_once <- FALSE
    nxt <- if (skip) next_unconfirmed_visible(idx + 1L) else next_visible(idx + 1L)
    if (skip && is.na(nxt)) nxt <- next_unconfirmed_visible(1L)
    if (is.na(nxt)) { rv$wiz_error <- NULL; do_save() } else go_to(nxt)
  }

  observeEvent(input$wiz_pick, {
    tryCatch({
      cf <- current_field(); if (is.null(cf)) return()
      if (is_stale(input$wiz_pick)) return()
      seen <- warning_seen(input$wiz_pick)
      v <- input$wiz_pick$v %||% ""
      v <- if (is.null(v)) "" else as.character(v)[1]
      if (!is.null(rv$fill)) { fill_pick(v, seen); return() }
      if (cf$type %in% c("NUMERIC", "INSTRUMENT")) v <- normalise_number(v)

      rv$entries[[cf$field]] <- v

      if (isTRUE(cf$required) && is_empty_val(v)) {
        field_error(sprintf("%s is required.", cf$prompt)); return()
      }
      err <- validate_value(cf$field, v, rv$schema)
      if (!is.null(err)) { field_error(err); return() }

      # Block a duplicate record ID here, so the user fixes it right away rather
      # than discovering it only at save.
      if (identical(cf$field, id_field_name()) && id_is_duplicate(v)) {
        field_error(sprintf("ID '%s' already exists. Change it to a unique value.", v))
        return()
      }

      # Soft checks: warn once; the same value confirmed again is kept.
      fails <- failed_checks_for(rv$schema, cf$field, rv$entries)
      if (length(fails)) {
        ack <- rv$warn_ack
        if (!(identical(ack$field, cf$field) && identical(ack$value, v) && seen)) {
          rv$warn_ack <- list(field = cf$field, value = v)
          rv$wiz_error <- NULL
          field_warning(paste(vapply(fails, check_warning_text, ""), collapse = " "))
          return()
        }
        log_info(sprintf("Soft check kept for %s = %s", cf$field, v))
      }
      rv$warn_ack <- NULL; rv$wiz_warning <- NULL

      rv$confirmed <- union(rv$confirmed, cf$field)
      purge_unmet()
      advance_from(cf$idx)
    }, error = function(e) notify_err(paste("Error:", e$message)))
  }, ignoreNULL = TRUE)

  observeEvent(input$wiz_skip, {
    tryCatch({
      cf <- current_field(); if (is.null(cf)) return()
      if (is_stale(input$wiz_skip)) return()
      if (!is.null(rv$fill)) { fill_skip(); return() }
      if (isTRUE(cf$required)) {
        field_error(sprintf("%s is required, so it can't be skipped.", cf$prompt)); return()
      }
      rv$entries[[cf$field]] <- ""
      rv$confirmed <- union(rv$confirmed, cf$field)
      purge_unmet()
      advance_from(cf$idx)
    }, error = function(e) notify_err(paste("Error:", e$message)))
  }, ignoreNULL = TRUE)

  observeEvent(input$wiz_back, {
    tryCatch({
      if (is_stale(input$wiz_back)) return()
      if (!is.null(rv$fill)) { fill_load(max(1L, rv$fill$pos - 1L), step = -1L); return() }
      cf <- current_field()
      target <- if (is.null(cf)) length(rv$schema$fields) else cf$idx - 1L
      prv <- prev_visible(target)
      rv$jump_once <- FALSE
      if (!is.na(prv)) go_to(prv)
    }, error = function(e) notify_err(paste("Error:", e$message)))
  }, ignoreNULL = TRUE)

  # Go back to an earlier answer (clicked in "This record" or the section strip).
  jump_to_field <- function(f) {
    sch <- rv$schema; if (is.null(sch)) return()
    idx <- match(f, sch$fields)
    if (is.na(idx) || !field_visible(f)) return()
    cf <- current_field()
    if (!is.null(cf) && identical(cf$idx, idx)) return()
    rv$jump_once <- TRUE
    go_to(idx)
  }
  observeEvent(input$wiz_jump, {
    if (!is.null(rv$fill)) return()
    jump_to_field(input$wiz_jump$f)
    updateTabItems(session, "tabs", "entry")
  }, ignoreNULL = TRUE)
  observeEvent(input$wiz_jump_section, {
    if (!is.null(rv$fill)) return()
    sch <- rv$schema; s <- input$wiz_jump_section$s
    if (is.null(sch) || is.null(s)) return()
    flds <- sch$fields[vapply(sch$fields, function(f) identical(sch$SECTIONS[[f]] %||% "", s), logical(1))]
    vis <- flds[vapply(flds, field_visible, logical(1))]
    if (length(vis)) jump_to_field(vis[1])
  }, ignoreNULL = TRUE)

  # Switching "carried-over values" in Settings applies to the record you're
  # on, as long as nothing but carried values has been answered in it yet.
  # (rv$config changes for many reasons, so act only on a real change.)
  last_carry_mode <- NULL
  observeEvent(rv$config, {
    cm <- rv$config$carry_mode %||% "ask"
    prev <- last_carry_mode; last_carry_mode <<- cm
    if (is.null(prev) || identical(prev, cm)) return()
    sch <- rv$schema; if (is.null(sch)) return()
    if (!identical(cm, "accept")) { rv$skip_confirmed <- FALSE; return() }
    uf <- sch$UNIQUE[1] %||% sch$fields[1]
    fresh <- is_empty_val(rv$editing_id) && !length(setdiff(rv$confirmed, sch$CARRY))
    if (!fresh) return()
    e <- rv$entries
    keep <- intersect(sch$CARRY, names(e)[vapply(names(e), function(k) !is_empty_val(e[[k]]), logical(1))])
    rv$confirmed <- union(rv$confirmed, setdiff(keep, uf))
    rv$skip_confirmed <- TRUE
    cf <- current_field()
    if (!is.null(cf) && cf$field %in% rv$confirmed) {
      first <- next_unconfirmed_visible(1L)
      if (!is.na(first)) go_to(first)
    }
  }, ignoreInit = FALSE)

  reset_wizard <- function() {
    rv$fill <- NULL
    rv$entries <- list(); rv$step <- 1L; rv$confirmed <- character()
    rv$editing_id <- NULL; rv$wiz_error <- NULL
    rv$jump_once <- FALSE; rv$skip_confirmed <- FALSE
    rv$live_field <- NULL; rv$live_value <- ""
  }
  # New record: discard the record in progress and start the next one as after
  # a save, with the carried answers and the ID from the last record.
  observeEvent(input$btn_new_record, {
    reset_wizard()
    sch <- rv$schema; df <- rv$data
    if (!is.null(sch) && !is.null(df) && nrow(df)) {
      last <- df[nrow(df), , drop = FALSE]
      e <- list()
      for (col in intersect(sch$fields, names(last)))
        if (!is_empty_val(last[[col]])) e[[col]] <- as.character(last[[col]])
      prepare_next(e)
    }
    updateTabItems(session, "tabs", "entry")
  })

  observeEvent(input$btn_edit_last, {
    if (nrow(rv$data) == 0) { notify_err("No records yet."); return() }
    shared$open_edit_modal(rv$data[nrow(rv$data), , drop = FALSE])
  })

  observeEvent(input$wiz_dup_last, {
    if (nrow(rv$data) == 0) { notify_err("No records yet."); return() }
    load_into_wizard(rv$data[nrow(rv$data), , drop = FALSE], dup = TRUE)
  })

  load_into_wizard <- function(rec, dup = FALSE) {
    sch <- rv$schema; if (is.null(sch)) return()
    rv$fill <- NULL
    e <- list()
    for (col in sch$fields) {
      v <- rec[[col]]
      if (!is_empty_val(v)) e[[col]] <- as.character(v)
    }
    if (isTRUE(dup)) {
      uf <- sch$UNIQUE[1]
      if (!is.null(uf)) e[[uf]] <- next_id(e[[uf]])
      # an image belongs to one piece: a duplicate starts without it
      for (col in sch$fields)
        if (toupper(sch$TYPES[[col]] %||% "TEXT") == "IMAGE") e[[col]] <- NULL
      rv$editing_id <- NULL                 # a duplicate is a brand-new record
      notify_ok(paste("New record from", rec[[sch$UNIQUE[1]]] %||% "record",
                      "- check each answer and save."))
      rv$confirmed <- character()
    } else {
      uf <- sch$UNIQUE[1]
      rv$editing_id <- if (!is.null(uf)) as.character(e[[uf]] %||% "") else ""
      rv$confirmed <- names(e)
      notify_ok(paste("Loaded:", e[[sch$UNIQUE[1]]] %||% "record"))
    }
    rv$entries <- e; rv$step <- 1L
    rv$wiz_error <- NULL; rv$jump_once <- FALSE; rv$skip_confirmed <- FALSE
    rv$live_field <- NULL; rv$live_value <- ""
    updateTabItems(session, "tabs", "entry")
  }
  rv$load_into_wizard <- load_into_wizard
  shared$load_into_wizard <- load_into_wizard

  # ---------- filling in a question for earlier records ----------
  # rv$fill: the question, the queue of record IDs, where we are, and which
  # records were changed or left as they were. Each answer updates only that
  # question of that record, under the same lock as every other save.
  start_fill <- function(field, ids) {
    sch <- rv$schema; if (is.null(sch) || !length(ids)) return(invisible())
    rv$fill <- list(field = field, prompt = prompt_label(sch$PROMPTS[[field]] %||% field),
                    ids = as.character(ids), pos = 1L, rec = NULL,
                    changed = character(), left = character(), gone = character())
    fill_load(1L)
    updateTabItems(session, "tabs", "entry")
  }
  shared$start_fill <- start_fill

  # Show record `pos` of the queue (moving on past records deleted meanwhile).
  fill_load <- function(pos, step = 1L) {
    fl <- rv$fill; sch <- rv$schema; df <- rv$data
    idf <- sch$UNIQUE[1] %||% sch$fields[1]
    while (pos >= 1L && pos <= length(fl$ids)) {
      hit <- which(!is.na(df[[idf]]) & as.character(df[[idf]]) == fl$ids[pos])
      if (length(hit)) break
      fl$gone <- union(fl$gone, fl$ids[pos]); pos <- pos + step
    }
    if (pos < 1L || pos > length(fl$ids)) {
      rv$fill <- fl
      if (pos > length(fl$ids)) fill_finish() else fill_load(1L)
      return(invisible())
    }
    rec <- df[hit[1], , drop = FALSE]
    e <- list()
    for (col in sch$fields) { v <- rec[[col]]; if (!is_empty_val(v)) e[[col]] <- as.character(v) }
    fl$pos <- pos; fl$rec <- rec
    rv$fill <- fl
    rv$entries <- e; rv$confirmed <- names(e); rv$editing_id <- NULL
    rv$jump_once <- FALSE; rv$skip_confirmed <- FALSE
    go_to(match(fl$field, sch$fields))
    rv$live_field <- NULL; rv$live_value <- ""
  }

  fill_skip <- function() {
    fl <- rv$fill; id <- fl$ids[fl$pos]
    if (!id %in% fl$changed) fl$left <- union(fl$left, id)
    rv$fill <- fl
    fill_load(fl$pos + 1L)
  }

  fill_pick <- function(v, seen = TRUE) {
    fl <- rv$fill; sch <- rv$schema; f <- fl$field
    if (toupper(sch$TYPES[[f]] %||% "TEXT") %in% c("NUMERIC", "INSTRUMENT")) v <- normalise_number(v)
    if (is_empty_val(v)) { fill_skip(); return(invisible()) }
    rv$entries[[f]] <- v
    err <- validate_value(f, v, sch)
    if (!is.null(err)) { field_error(err); return(invisible()) }
    fails <- failed_checks_for(sch, f, rv$entries)
    if (length(fails)) {
      ack <- rv$warn_ack
      if (!(identical(ack$field, f) && identical(ack$value, v) && seen)) {
        rv$warn_ack <- list(field = f, value = v); rv$wiz_error <- NULL
        field_warning(paste(vapply(fails, check_warning_text, ""), collapse = " "))
        return(invisible())
      }
    }
    rv$warn_ack <- NULL; rv$wiz_warning <- NULL
    idf <- sch$UNIQUE[1] %||% sch$fields[1]; id <- fl$ids[fl$pos]
    old <- if (f %in% names(fl$rec)) as.character(fl$rec[[f]][1]) else ""
    if (is.na(old)) old <- ""
    if (!identical(old, v)) {
      res <- shared$apply_change(function(df)
        op_update_record(df, setNames(list(id), idf), setNames(list(v), f), idf))
      if (!isTRUE(res$ok)) { notify_err(paste("Not saved:", res$msg)); return(invisible()) }
      audit("fill-in", id, rv$config$analyst %||% "",
            note = sprintf("%s: %s -> %s", f, if (nzchar(old)) old else "(empty)", v))
      session$sendCustomMessage("rstone_saved", list(id = id, what = "Updated"))
    }
    fl <- rv$fill
    fl$changed <- union(fl$changed, id); fl$left <- setdiff(fl$left, id)   # answered
    rv$fill <- fl
    fill_load(fl$pos + 1L)
  }

  fill_finish <- function() {
    fl <- rv$fill
    reset_wizard()
    if (is.null(fl)) return(invisible())
    n <- length(fl$ids); done <- length(fl$changed); left <- length(setdiff(fl$left, fl$changed))
    showModal(modalDialog(
      title = tags$span(icon("circle-check"), " Filled in: ", fl$prompt),
      p(sprintf("%d of %d record%s answered.", done, n, if (n == 1) "" else "s"),
        if (left) sprintf(" %d left as %s were.", left, if (left == 1) "it" else "they"),
        if (length(fl$gone)) sprintf(" %d had been deleted meanwhile.", length(fl$gone))),
      p(class = "rs-field-note", "Each answer is in the audit log as 'fill-in'."),
      footer = modalButton("OK"), easyClose = TRUE))
    session$sendCustomMessage("rstone_focus_modal", list())
  }
  observeEvent(input$btn_fill_stop, { fill_finish() })
}
