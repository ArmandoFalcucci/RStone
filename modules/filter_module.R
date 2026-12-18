# modules/filter_module.R
# Reusable dynamic, multi-select filter UI/server.
#
# Public API
# ----------
#   filter_ui_block(prefix)
#       Returns a tagList: an output container for the dynamic rows + the
#       "+ Add Condition" / "Clear all" buttons. Drop this into any panel.
#
#   setup_dynamic_filter(prefix, input, output, session, data_r, schema_r,
#                        initial_n = 1L)
#       Installs the server-side logic and returns a list of reactives:
#         $filtered  - data_r() with all active conditions applied
#         $descr     - list of {field, label, values} for each active condition
#         $conds     - the raw active condition list (for snapshotting)
#         $reset()   - function to reset to a single empty condition
#
# Both Reports and View Records call this with their own prefix so the IDs
# don't collide (rpt_* vs flt_*). No Shiny modules — keeps the call sites
# simple and matches the existing codebase style.

#
# Adding or removing a condition keeps the others (rows re-render with their
# current field and values). Value lists refresh when records change, and a
# "(blank)" choice finds records where a field is empty.

# Picker value standing for "empty cell". Shown to the user as "(blank)".
FILTER_BLANK <- "__RSTONE_BLANK__"

# Choices for the value picker of `field`: distinct values (numeric-aware
# sort) plus "(blank)" if any record has that field empty.
.filter_value_choices <- function(df, field, sch = NULL) {
  if (is.null(df) || is.null(field) || !nzchar(field) || !(field %in% names(df)))
    return(character(0))
  x <- as.character(df[[field]])
  blank <- is.na(x) | !nzchar(trimws(x))
  vals <- unique(x[!blank])
  num <- suppressWarnings(as.numeric(vals))
  vals <- if (length(vals) && !anyNA(num)) vals[order(num)] else sort(vals)
  shown <- if (!is.null(sch)) opt_label(sch, field, vals) else vals
  if (any(blank)) c(stats::setNames(FILTER_BLANK, "(blank)"), stats::setNames(vals, shown))
  else stats::setNames(vals, shown)
}

# Build a single condition row (optionally pre-filled).
.cond_row <- function(prefix, cid, field_choices, can_remove = TRUE,
                      field = "", val_choices = character(0),
                      vals = character(0)) {
  div(class = "cond-row",
      id = paste0(prefix, "_row_", cid),
      fluidRow(
        column(5,
          selectInput(paste0(prefix, "_field_", cid),
                      label = NULL,
                      choices = field_choices,
                      selected = field %||% "",
                      width = "100%")),
        column(6,
          shinyWidgets::pickerInput(
            paste0(prefix, "_vals_", cid),
            label = NULL,
            choices = val_choices,
            selected = vals,
            multiple = TRUE,
            options = shinyWidgets::pickerOptions(
              actionsBox = TRUE,
              liveSearch = TRUE,
              selectedTextFormat = "count > 2",
              countSelectedText = "{0} of {1} selected",
              noneSelectedText = "(any value)",
              dropupAuto = FALSE,
              size = 12),
            width = "100%")),
        column(1,
          if (can_remove)
            tags$button(
              type = "button",
              class = "rs-cond-remove",
              title = "Remove this condition",
              `aria-label` = "Remove this condition",
              onclick = sprintf(
                "Shiny.setInputValue('%s_remove_cond', '%s', {priority:'event'});",
                prefix, cid),
              icon("times"))
          else NULL)
      )
  )
}

# UI block: render container + Add/Clear buttons.
filter_ui_block <- function(prefix, label = "Filter records:") {
  tagList(
    if (nzchar(label %||% ""))
      div(class = "rs-filter-head", icon("filter"), " ", label),
    uiOutput(paste0(prefix, "_conds_ui")),
    div(class = "rs-btn-row", style = "justify-content:flex-start;",
      actionButton(paste0(prefix, "_add_cond"),
                   "Add condition",
                   icon = icon("plus"), style = "flex:0 0 auto;"),
      actionButton(paste0(prefix, "_clear"),
                   "Clear all",
                   icon = icon("xmark"), style = "flex:0 0 auto;"))
  )
}

# Server-side setup. Returns the filtered-data reactive plus helpers.
setup_dynamic_filter <- function(prefix, input, output, session,
                                  data_r, schema_r,
                                  initial_n = 1L) {

  # Row ids are never reused: "Clear all" switches to brand-new ids, so stale
  # input values left behind by removed rows can never leak back in.
  state <- reactiveValues(
    ids     = paste0("c", seq_len(max(initial_n, 1L))),
    counter = max(initial_n, 1L)
  )
  fid <- function(cid) paste0(prefix, "_field_", cid)
  vid <- function(cid) paste0(prefix, "_vals_", cid)

  # --- Render rows ---
  # Re-rendered when rows are added/removed/cleared or the schema changes.
  # Each surviving row is rebuilt with its CURRENT field and values, so adding
  # or removing one condition leaves the others exactly as they were.
  output[[paste0(prefix, "_conds_ui")]] <- renderUI({
    sch <- schema_r()
    ids <- state$ids
    if (is.null(sch)) return(div(tags$em("No schema loaded.")))
    field_choices <- c("(pick a field)" = "",
                       setNames(sch$fields,
                                vapply(sch$fields,
                                       function(f) prompt_label(sch$PROMPTS[[f]] %||% f),
                                       character(1))))
    rows <- isolate(lapply(ids, function(cid) {
      f <- input[[fid(cid)]] %||% ""
      if (!f %in% sch$fields) f <- ""
      ch <- .filter_value_choices(data_r(), f, sch)
      v  <- intersect(as.character(input[[vid(cid)]] %||% character(0)), ch)
      .cond_row(prefix, cid, field_choices,
                can_remove = length(ids) > 1,
                field = f, val_choices = ch, vals = v)
    }))
    do.call(tagList, rows)
  })

  # --- One observer per row: keep its value list in step ---
  #   * field changed  -> new value list, selection cleared
  #   * data changed   -> value list refreshed, selection kept
  # Observers are destroyed when their row goes away.
  row_obs <- new.env(parent = emptyenv())
  make_row_observer <- function(cid) {
    last_field <- NULL; last_choices <- NULL
    observe({
      f   <- input[[fid(cid)]]
      dfx <- data_r()
      isolate({
        if (is.null(f)) return()          # row not rendered yet
        ch <- .filter_value_choices(dfx, f, isolate(schema_r()))
        field_changed <- !identical(f, last_field)
        if (!field_changed && identical(ch, last_choices)) return()
        sel <- if (field_changed) character(0) else
                 intersect(as.character(input[[vid(cid)]] %||% character(0)), ch)
        # On the very first run the row was just rendered with the right
        # choices/selection already, so there is nothing to push.
        first_run <- is.null(last_field)
        last_field   <<- f
        last_choices <<- ch
        if (first_run) return()
        shinyWidgets::updatePickerInput(session, vid(cid),
                                        choices = ch, selected = sel)
      })
    })
  }
  observe({
    ids <- state$ids
    isolate({
      for (cid in setdiff(ls(row_obs), ids)) {
        row_obs[[cid]]$destroy(); rm(list = cid, envir = row_obs)
      }
      for (cid in setdiff(ids, ls(row_obs))) row_obs[[cid]] <- make_row_observer(cid)
    })
  })

  # --- Add condition ---
  observeEvent(input[[paste0(prefix, "_add_cond")]], {
    state$counter <- state$counter + 1L
    state$ids <- c(state$ids, paste0("c", state$counter))
  })

  # --- Remove condition (triggered by per-row JS onclick) ---
  observeEvent(input[[paste0(prefix, "_remove_cond")]], {
    cid <- input[[paste0(prefix, "_remove_cond")]]
    if (!is.null(cid) && cid %in% state$ids && length(state$ids) > 1) {
      state$ids <- setdiff(state$ids, cid)
    }
  }, ignoreInit = TRUE)

  # --- Clear all (reset to one empty condition, with a fresh id) ---
  reset_fn <- function() {
    state$counter <- state$counter + 1L
    state$ids <- paste0("c", state$counter)
  }
  observeEvent(input[[paste0(prefix, "_clear")]], { reset_fn() })

  # --- Active conditions (skip rows with no field or no values) ---
  read_conds <- reactive({
    out <- list()
    for (cid in state$ids) {
      f <- input[[fid(cid)]]
      v <- input[[vid(cid)]]
      if (!is.null(f) && nzchar(f) &&
          !is.null(v) && length(v) > 0 && any(nzchar(v))) {
        out[[length(out) + 1]] <- list(field  = f,
                                       values = v[nzchar(v)])
      }
    }
    out
  })
  # Charts and tables follow active_conds(), which changes only when the
  # conditions do. An empty row being drawn, or a field picked before its
  # values, leaves it alone, so nothing is drawn twice.
  active_conds <- reactiveVal(list())
  observe(active_conds(read_conds()), priority = 10)

  # --- Filtered data ---
  filtered <- reactive({
    df <- data_r()
    if (is.null(df) || !nrow(df)) return(df)
    for (cnd in active_conds()) {
      if (cnd$field %in% names(df)) {
        x <- as.character(df[[cnd$field]])
        blank <- is.na(x) | !nzchar(trimws(x))
        keep <- (!blank & x %in% as.character(cnd$values)) |
                (blank & FILTER_BLANK %in% cnd$values)
        df <- df[keep, , drop = FALSE]
      }
    }
    df
  })

  # --- Human-readable description ---
  descr <- reactive({
    sch <- schema_r()
    lapply(active_conds(), function(cnd) {
      lbl <- if (!is.null(sch))
               prompt_label(sch$PROMPTS[[cnd$field]] %||% cnd$field) else cnd$field
      vals <- ifelse(cnd$values == FILTER_BLANK, "(blank)",
                     if (!is.null(sch)) opt_label(sch, cnd$field, cnd$values) else cnd$values)
      list(field = cnd$field, label = lbl, values = vals)
    })
  })

  list(filtered = filtered,
       descr    = descr,
       conds    = active_conds,
       reset    = reset_fn)
}

# Standard "filter status" banner shown above plots/tables so the user always
# knows what subset they're looking at.
filter_status_div <- function(descr_list, n_kept, n_total) {
  if (!length(descr_list)) {
    return(div(class = "rs-banner",
               icon("filter"), "No filters applied. Showing all ",
               strong(n_total), " records."))
  }
  parts_str <- vapply(descr_list, function(p) {
    if (length(p$values) == 1)
      sprintf("%s = %s", p$label, p$values)
    else
      sprintf("%s is one of %s", p$label, paste(p$values, collapse = ", "))
  }, character(1))
  div(class = "rs-banner active",
      icon("filter"), strong("Filtered: "),
      paste0(paste(parts_str, collapse = " and "), ". Showing "),
      strong(n_kept), sprintf(" of %d records.", n_total))
}
