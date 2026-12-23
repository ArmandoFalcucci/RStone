# modules/ui_panels.R
# Page layouts. Colours/spacing come from www/rstone.css; buttons use three
# classes only: default (neutral), rs-primary (the main action on a panel)
# and rs-danger (deletes / clears).

MENU_OPTIONS_LABEL <- HTML(paste0(
  "Menu options, one per line. To store a short code with a readable label ",
  "and a definition, write <code>code | label | definition</code>."))

# Field types, explained.
COND_HELP <- paste("Leave the first question empty to ask it for every piece.",
                   "A condition on a question left blank is never met.")

FIELD_TYPES <- c("Menu: choose from a list" = "MENU", "Text: a short answer" = "TEXT",
                 "Number: a measurement or count" = "NUMERIC", "Note: longer free text" = "NOTE",
                 "True / False" = "BOOLEAN", "Image: a photo or drawing" = "IMAGE")

FIGURE_LABEL <- HTML(paste0(
  "Figure shown with this question (optional): ",
  "<span class='rs-field-note'>a PNG, JPG, GIF, SVG or WebP image. Analysts open it with ",
  "<b>View figure</b>. It's saved in <code>schemas/figures/</code>.</span>"))

CHECKS_LABEL <- HTML(paste0(
  "Soft checks (optional, one per line): <code>FIELD &lt;= OTHERFIELD | message</code>. ",
  "The analyst is warned and can keep the value."))

PATTERN_MESSAGE_LABEL <- HTML(paste0(
  "Message when the answer doesn't match the pattern (optional): ",
  "<span class='rs-field-note'>say in words what's expected. Without one, the analyst sees the pattern itself.</span>"))

wizard_ui <- function() {
  div(class = "rs-entry",
      div(uiOutput("wizard_ui")),
      div(class = "rs-side",
          uiOutput("summary_ui"),
          uiOutput("last_saved_ui"),
          uiOutput("session_ui")))
}

view_ui <- function() {
  fluidRow(column(12,
    box(width = 12, title = "Records", status = "primary", solidHeader = TRUE,
        uiOutput("filters_ui"),
        div(class = "rs-toolbar",
          div(class = "rs-toolbar-group",
            actionButton("btn_view_edit", "Edit", icon = icon("pen")),
            actionButton("btn_view_dup", "Duplicate", icon = icon("copy")),
            actionButton("btn_view_del", "Delete", icon = icon("trash"), class = "rs-danger"),
            uiOutput("view_selected_hint", inline = TRUE)),
          div(class = "rs-toolbar-group",
            actionButton("btn_fill", "Fill in a question", icon = icon("list-check")),
            actionButton("btn_mass_edit", "Change several records", icon = icon("wand-magic-sparkles")),
            actionButton("btn_table_cols", "Columns", icon = icon("table-columns")))),
        DT::DTOutput("tbl_data"))
  ))
}

reports_ui <- function() {
  tabsetPanel(id = "report_tabs",
    tabPanel("Overview",
      br(),
      fluidRow(column(12,
        box(width = 12, status = "primary",
            uiOutput("report_filters_ui"),
            br(),
            div(class = "rs-btn-row",
              downloadButton("dl_report", "PDF report", icon = icon("file-pdf"), class = "rs-primary"),
              downloadButton("dl_stats_csv", "Statistics (CSV)", icon = icon("file-csv")),
              downloadButton("dl_overview_r", "R script", icon = icon("code"))),
            p(class = "rs-setting-note", style = "margin-top:8px;",
              "The R script makes every chart and table on this page from your data file, with the same filter."))
      )),
      fluidRow(column(12,
        tagAppendAttributes(class = "rs-collapsible",
          box(width = 12, status = "info", collapsible = TRUE, collapsed = TRUE,
              title = tagList(icon("sliders"), " Charts on this page",
                              span(class = "rs-box-sub", textOutput("ov_choice_summary", inline = TRUE))),
              uiOutput("ov_controls_ui"),
              tags$small("Pick which questions appear as charts below. Leave a box empty to use the default set. Saved per project."))))),
      uiOutput("report_plots_ui"),
      fluidRow(column(12,
        box(width = 12, title = "Summary statistics", status = "success",
            tableOutput("tbl_stats"))))
    ),
    tabPanel("Build your own", value = "Build Your Own",
      br(),
      uiOutput("bb_filter_status"),
      fluidRow(
        column(4,
          box(width = 12, title = "Chart", status = "primary", solidHeader = TRUE,
              selectInput("bb_plot", "Chart type:", choices = CHART_TYPES),
              uiOutput("bb_var_ui"),
              checkboxInput("bb_flip", "Swap the axes", FALSE),
              checkboxInput("bb_stats", "Show an exploratory test", TRUE),
              actionButton("bb_capture", "Add to report", icon = icon("plus"), class = "rs-primary rs-block"),
              div(class = "rs-setting-note", style = "margin-top:6px;", textOutput("bb_captured_count"))),
          box(width = 12, title = "Download", status = "info", solidHeader = TRUE,
              div(class = "rs-btn-row",
                downloadButton("bb_dl_png", "PNG, 300 dpi", icon = icon("file-image")),
                downloadButton("bb_dl_pdf", "PDF (vector)", icon = icon("file-pdf"))),
              div(class = "rs-btn-row", style = "margin-top:6px;",
                downloadButton("bb_dl_csv", "Table (CSV)", icon = icon("file-csv")),
                downloadButton("bb_dl_r", "R script", icon = icon("code"))),
              p(class = "rs-setting-note", style = "margin-top:8px;",
                "The R script makes exactly this chart, table and test from your data file.")),
          box(width = 12, title = "Quick presets", status = "info", solidHeader = TRUE,
              div(class = "rs-stack",
                actionButton("preset_strat",   "Class composition by layer", icon = icon("layer-group"), class = "rs-block"),
                actionButton("preset_length",  "Length by layer", icon = icon("ruler"), class = "rs-block"),
                actionButton("preset_rawmat",  "Raw material by layer", icon = icon("gem"), class = "rs-block"),
                actionButton("preset_scatter", "Width against length", icon = icon("braille"), class = "rs-block")))
        ),
        column(8,
          box(width = 12, status = "info",
              plotOutput("bb_plot_out", height = "460px"),
              uiOutput("bb_test_ui")),
          box(width = 12, title = "Table", status = "info",
              DT::DTOutput("bb_table"))
        )
      )
    ),
    tabPanel("Data quality", value = "Data Quality",
      br(),
      fluidRow(column(12,
        box(width = 12, status = "warning", solidHeader = TRUE,
            title = "Data quality check",
            p("Checks the whole dataset, whatever the Overview filter. Click a record's ID to open it and fix it; every change goes to the audit log."),
            uiOutput("dq_summary")))),
      fluidRow(column(12,
        box(width = 12, title = "Records to review", status = "danger", solidHeader = TRUE,
            p("Answers that break a rule of the schema (a value not in the list, a number out of range or in the wrong form), required answers that are missing, duplicate IDs, and values kept despite a soft-check warning. Click a row to open the record."),
            downloadButton("dq_dl_csv", "Download as CSV", icon = icon("file-csv"),
                           style = "margin-bottom:10px;"),
            DT::DTOutput("dq_issues")))),
      fluidRow(column(12,
        box(width = 12, title = "Questions left blank", status = "info",
            p("Questions that were asked but not answered, for example skipped with Esc. A question only counts for the records it applies to, so a core question isn't counted against flakes."),
            div(class = "rs-dq-tools",
                checkboxInput("dq_show_all", "Show every question", value = FALSE),
                downloadButton("dq_dl_blanks", "Download as CSV", icon = icon("file-csv"))),
            uiOutput("dq_blanks")))),
      fluidRow(column(12,
        box(width = 12, title = "Measurements", status = "info",
            p("The range of each measurement, and the records whose value is far from the rest (more than 1.5 times the interquartile range outside the middle half). A value listed here isn't necessarily wrong: large cores among flakes will often show up. It's a list to look at, not a list of errors."),
            uiOutput("dq_measures")))),
      uiOutput("dq_counts_ui")
    ),
    tabPanel("Report builder", value = "Report Builder", icon = icon("file-lines"),
      br(),
      fluidRow(
        column(8,
          box(width = 12, title = "Report contents", status = "primary", solidHeader = TRUE,
              p("Charts you add from Build your own, and tables from Bag counts \u2192 Summary, in report order. Untick one to leave it out, use the arrows to reorder, the pen to change its title, and the link under it to write a paragraph about it."),
              uiOutput("builder_items_ui"))),
        column(4,
          box(width = 12, title = "Make the report", status = "success", solidHeader = TRUE,
              textInput("builder_report_title", "Title:",
                        value = "", placeholder = "e.g. The lithic assemblage of layer III"),
              textInput("builder_report_subtitle", "Subtitle (optional):",
                        value = "", placeholder = "e.g. Preliminary results, 2026 season"),
              textAreaInput("builder_report_intro", "Introduction (optional):", value = "", rows = 4, resize = "vertical",
                            placeholder = "The assemblage, the questions, what the report shows."),
              downloadButton("builder_dl_qmd", "Quarto report (.qmd)", icon = icon("file-lines"), class = "rs-primary rs-block"),
              p(class = "rs-setting-note", style = "margin:6px 0 14px;",
                "A document to finish in RStudio: your text, with the R code that makes every figure, table and test. Render it as a web page (HTML) or a Word file."),
              downloadButton("builder_dl_pdf", "PDF handout", icon = icon("file-pdf"), class = "rs-block"),
              p(class = "rs-setting-note", style = "margin-top:6px;",
                "The charts and tables as they are now, one per page, with their tests and your text.")),
          box(width = 12, title = "Add a heading", status = "info", solidHeader = TRUE,
              p(class = "rs-setting-note", "A section heading between charts, e.g. to compare layers."),
              textInput("builder_heading_text", label = NULL, placeholder = "e.g. Layer III"),
              actionButton("builder_add_heading", "Add heading", icon = icon("plus"), class = "rs-block")),
          box(width = 12, title = "Start again", status = "warning", solidHeader = TRUE,
              actionButton("builder_clear_all", "Empty the report",
                           icon = icon("trash"), class = "rs-danger rs-block")))
      )
    )
  )
}

# The whole schema file as text: the Ace editor when shinyAce is installed
# (line numbers, long lines folded at the edge, colours, Ctrl+F to find and
# replace), otherwise a plain text box. Either way its value is input$schema_text.
schema_text_editor <- function() {
  if (isTRUE(HAS_ACE))
    div(class = "rs-ace-wrap",
        shinyAce::aceEditor("schema_text", value = "", mode = "text", theme = "textmate",
                            height = "62vh", fontSize = 13, debounce = 250,
                            wordWrap = TRUE, showLineNumbers = TRUE, highlightActiveLine = TRUE,
                            tabSize = 4, useSoftTabs = TRUE, showPrintMargin = FALSE,
                            setBehavioursEnabled = FALSE, autoComplete = "disabled"))
  else textAreaInput("schema_text", label = NULL, value = "",
                     width = "100%", height = "440px", resize = "vertical")
}
set_schema_text <- function(session, value) {
  if (isTRUE(HAS_ACE)) shinyAce::updateAceEditor(session, "schema_text", value = value)
  else updateTextAreaInput(session, "schema_text", value = value)
}

schema_ui <- function() {
  when_to_ask <- function(rows_id, words_id, more_id = NULL, less_id = NULL) tagList(
    p(strong("When to ask it")),
    p(class = "help-block", COND_HELP),
    uiOutput(rows_id),
    if (!is.null(more_id)) fluidRow(
      column(6, actionButton(more_id, "Add condition", icon = icon("plus"),
                             class = "rs-block", style = "font-size:.9em;")),
      column(6, actionButton(less_id, "Remove last", icon = icon("minus"),
                             class = "rs-block", style = "font-size:.9em;"))),
    uiOutput(words_id))
  # One row of tabs, each using the whole width. The forms are in two halves:
  # what the question is on the left, when it is asked on the right.
  div(class = "rs-schema",
    tabsetPanel(id = "schema_tabs",
      tabPanel("Edit field",
        br(),
        uiOutput("editf_picker_ui"),
        fluidRow(
          column(7, uiOutput("editf_form_ui")),
          column(5,
            conditionalPanel("input.editf_field && input.editf_field !== ''",
              when_to_ask("editf_cond_rows_ui", "editf_cond_words_ui",
                          "btn_editf_cond_more", "btn_editf_cond_less")),
            uiOutput("editf_file_ui"))),
        div(class = "rs-btn-row",
          actionButton("btn_edit_field_save", "Save changes", icon = icon("floppy-disk"), class = "rs-primary"),
          actionButton("btn_edit_field_reset", "Reset to current", icon = icon("rotate-left")))),
      tabPanel("Add field",
        br(),
        fluidRow(
          column(7,
          textInput("addf_prompt", "Question, as analysts will see it:", placeholder = "e.g. Edge angle (degrees)", width = "100%"),
          textInput("addf_name",   "Field name: the column in the data file (letters, digits and _):", placeholder = "e.g. EDGEANGLE", width = "100%"),
          selectInput("addf_type", "Type of answer:", choices = FIELD_TYPES),
          uiOutput("addf_place_ui"),
          textInput("addf_help", "Help shown under the question (optional):",
                    placeholder = "e.g. Measure with the goniometer at mid-edge", width = "100%"),
          fileInput("addf_figure", FIGURE_LABEL, accept = c(".png", ".jpg", ".jpeg", ".gif", ".svg", ".webp"), width = "100%"),
          textInput("addf_figure_caption", "Figure caption or source (optional):",
                    placeholder = "e.g. Redrawn after Soriano et al. 2007", width = "100%"),
          conditionalPanel("input.addf_type == 'MENU'",
            textAreaInput("addf_options", MENU_OPTIONS_LABEL,
                          placeholder = "ACU | Acute | Less than 45 degrees\nRIG | Right\nOBT | Obtuse",
                          width = "100%", height = "120px")),
          conditionalPanel("input.addf_type == 'NUMERIC'",
            fluidRow(
              column(6, textInput("addf_min", "Min value:", placeholder = "0")),
              column(6, textInput("addf_max", "Max value:", placeholder = "100")))),
          conditionalPanel("input.addf_type == 'TEXT' || input.addf_type == 'NUMERIC'",
            textInput("addf_pattern", "Regex pattern (optional):",
                      placeholder = "^[A-Z]+-[0-9]+$"),
            textInput("addf_pattern_message", PATTERN_MESSAGE_LABEL, width = "100%",
                      placeholder = "e.g. Write the ID as EX-0001")),
          textAreaInput("addf_checks", CHECKS_LABEL, width = "100%", height = "70px",
                        placeholder = "e.g. EdgeAngle <= 90 | Edge angle above 90 degrees"),
          checkboxInput("addf_required", "Required", FALSE),
          checkboxInput("addf_carry",    "Carry over to next record", FALSE)),
          column(5, when_to_ask("cond_rows_ui", "cond_words_ui"))),
        actionButton("btn_add_field", "Add to schema", icon = icon("circle-plus"),
                     class = "rs-primary", style = "margin-top:8px;")),
      tabPanel("Reorder / delete",
        br(),
        fluidRow(
          column(7,
            p("Pick a question, then move it one step, or straight to its new place. A question moved into another section joins that section."),
            uiOutput("reorder_ui"),
            div(class = "rs-btn-row",
              actionButton("btn_field_up",   "Move up",   icon = icon("arrow-up")),
              actionButton("btn_field_down", "Move down", icon = icon("arrow-down"))),
            br(),
            uiOutput("moveto_ui"),
            div(class = "rs-btn-row",
              actionButton("btn_field_moveto", "Move", icon = icon("right-to-bracket")),
              actionButton("btn_field_del",  "Delete question", icon = icon("trash"), class = "rs-danger"))),
          column(5, uiOutput("reorder_file_ui")))),
      tabPanel("Schema file",
        br(),
        p("The whole schema as text. Edit it here for bigger changes: comments, several questions at once,",
          "or settings the forms don't show. Then ", strong("Validate"), " and ", strong("Apply & save"), "."),
        schema_text_editor(),
        div(class = "rs-btn-row",
          actionButton("schema_validate", "Validate", icon = icon("circle-check")),
          actionButton("schema_apply",    "Apply & save", icon = icon("floppy-disk"), class = "rs-primary"),
          actionButton("schema_reload",   "Reload from file", icon = icon("rotate"))),
        br(),
        verbatimTextOutput("schema_status")),
      tabPanel("Info",
        br(),
        verbatimTextOutput("schema_info"))
    )
  )
}

# Colour swatch buttons for Settings > Appearance.
accent_swatches <- function() {
  div(class = "rs-swatches",
      lapply(names(ACCENT_PRESETS), function(nm)
        tags$button(type = "button", class = "rs-swatch",
                    `data-color` = ACCENT_PRESETS[[nm]],
                    style = sprintf("--sw:%s;", ACCENT_PRESETS[[nm]]),
                    title = sprintf("%s (%s)", nm, ACCENT_PRESETS[[nm]]),
                    span(class = "dot"), nm)),
      tags$label(class = "rs-custom-colour", `for` = "set_accent_custom",
                 tags$input(type = "color", id = "set_accent_custom",
                            value = tolower(ACCENT_PRESETS[["Flint"]])),
                 "Custom"))
}

settings_ui <- function() {
  fluidRow(
    column(6,
      box(width = 12, title = "Appearance", status = "primary", solidHeader = TRUE,
          p(class = "rs-setting-note",
            "Changes apply straight away and are saved for this project."),
          radioButtons("set_theme", "Theme:",
                       choices = c("Light" = "light", "Dark" = "dark"),
                       selected = "light", inline = TRUE),
          tags$label(class = "control-label", "Highlight colour:"),
          accent_swatches(),
          br(),
          radioButtons("set_text_size", "Text size:",
                       choices = c("Small" = "s", "Normal" = "m", "Large" = "l", "Extra large" = "xl"),
                       selected = "m", inline = TRUE),
          radioButtons("set_density", "Spacing:",
                       choices = c("Roomy" = "roomy", "Compact" = "compact"),
                       selected = "roomy", inline = TRUE),
          checkboxInput("set_touch", "Tablet / touch mode: big buttons and an on-screen number pad", FALSE),
          checkboxInput("set_key_hints", "Show keyboard keys on answer buttons", TRUE),
          tags$hr(),
          tags$label(class = "control-label", "Project logo (shown top left):"),
          uiOutput("logo_preview"),
          fileInput("upload_logo", label = NULL, accept = c(".png", ".jpg", ".jpeg", ".svg"),
                    buttonLabel = "Choose image…", placeholder = "PNG, JPG or SVG"),
          actionButton("btn_remove_logo", "Remove logo", icon = icon("xmark"))),
      box(width = 12, title = "Data entry", status = "info", solidHeader = TRUE,
          radioButtons("set_menu_style", "Answers with a short list of options appear as:",
                       choices = c("Buttons" = "buttons",
                                   "Buttons up to 6 options, a dropdown for longer lists" = "auto",
                                   "A dropdown" = "dropdown"),
                       selected = "buttons"),
          radioButtons("set_id_mode", "After saving a record, the next ID is:",
                       choices = c("Kept the same - you edit it each time" = "manual",
                                   "Auto-incremented - consecutive numbering" = "increment"),
                       selected = "manual"),
          radioButtons("set_carry_mode", "Values carried over from the last record (e.g. square, unit, bag):",
                       choices = c("Ask me to confirm each one" = "ask",
                                   "Accept them automatically - click one in This record to change it" = "accept"),
                       selected = "ask"),
          radioButtons("set_enter_mode", "Enter, on a list with nothing chosen yet:",
                       choices = c("Picks the first option - fastest" = "first",
                                   "Does nothing - choose with the option's key, the arrows or a click" = "choose"),
                       selected = "first"),
          radioButtons("set_feedback", "When a record is saved:",
                       choices = c("Show a confirmation" = "flash",
                                   "Show a confirmation and play a sound" = "sound",
                                   "Don't show anything" = "off"),
                       selected = "flash"),
          p(class = "rs-setting-note",
            "A duplicate ID is always refused, so an existing record can't be overwritten by accident.")),
      box(width = 12, title = "About RStone", status = "info", solidHeader = TRUE,
          p(sprintf("RStone %s, running in %s.", RSTONE_VERSION, rstone_system())),
          checkboxInput("set_update_check", "Tell me when a new version of RStone is released", TRUE),
          p(class = "rs-setting-note",
            "When RStone opens, it looks up the number of the latest release on GitHub. Nothing is downloaded, ",
            "and nothing about your project is sent. Without an internet connection, it does nothing."),
          p(class = "rs-about-links",
            tags$a(href = paste0(RSTONE_SITE, "feedback.html"), target = "_blank", rel = "noopener",
                   icon("comment"), " Ask a question or suggest a change"),
            tags$a(href = rstone_problem_url(RSTONE_VERSION), target = "_blank", rel = "noopener",
                   icon("bug"), " Report a problem")))),
    column(6,
      box(width = 12, title = "Site and data file", status = "primary", solidHeader = TRUE,
          textInput("set_site",    "Site name:", ""),
          textInput("set_analyst", "Analyst:", "",
                    placeholder = "Your name (saved in the audit log)"),
          textInput("set_db_file", "Data file (CSV path):", ""),
          p(class = "rs-setting-note",
            "A ", code(".json"), " copy is written next to the CSV. The last 50 versions are kept in ",
            code("backups/"), " and one per day in ", code("backups/daily/"), "."),
          div(class = "rs-btn-row",
            actionButton("btn_save_settings", "Save settings", icon = icon("floppy-disk"), class = "rs-primary"),
            actionButton("btn_reset_config", "Run welcome setup", icon = icon("rotate")))),
      box(width = 12, title = "Schema file", status = "primary", solidHeader = TRUE,
          selectInput("set_schema_file", "Active schema:", choices = character(0)),
          actionButton("btn_load_schema", "Load selected schema", icon = icon("download"),
                       style = "margin-bottom:12px;"),
          fileInput("upload_schema", "Upload a CFG schema file:",
                    accept = c(".cfg", ".CFG", ".txt", ".ini")),
          fileInput("upload_xlsform", "Or import a form made as an XLSForm (ODK, KoboToolbox):",
                    accept = c(".xlsx", ".xls"), buttonLabel = "Choose XLSForm\u2026"),
          p(class = "rs-setting-note",
            "The form is converted to a new RStone schema; anything that can't be converted is listed ",
            "for you to check. Your current schema and data aren't changed.")),
      box(width = 12, title = "Bring in existing data", status = "primary", solidHeader = TRUE,
          p("Records from E5 (its ", code(".json"), " database), E4 (", code(".dbf"), "), or a spreadsheet (",
            code(".csv"), ", ", code(".xlsx"), "). Their columns are matched to the questions of the ",
            strong("active schema"), ", so load the schema that goes with them first: for E5, upload its ",
            code(".cfg"), " above."),
          fileInput("import_data_file", "Data file to bring in:", accept = IMPORT_TYPES,
                    buttonLabel = "Choose file\u2026"),
          p(class = "rs-setting-note",
            "You see what was found before anything is written. The records go into a new data file, ",
            "so your current data isn't changed.")),
      counts_settings_box(),
      box(width = 12, title = "Audit log (recent activity)", status = "info",
          DT::DTOutput("audit_table"))
    )
  )
}

export_ui <- function() {
  fluidRow(
    column(6, box(width = 12, title = "Export data", status = "primary", solidHeader = TRUE,
                  div(class = "rs-stack",
                    downloadButton("dl_csv",  "Download CSV", class = "rs-primary"),
                    downloadButton("dl_json", "Download JSON"),
                    downloadButton("dl_audit","Download audit log")),
                  tags$hr(),
                  h5("Documentation and publishing"),
                  p(class = "rs-setting-note",
                    "The codebook describes every field: its question, when it's asked, the allowed ",
                    "codes with their labels and definitions, and how often each occurs. The data ",
                    "package bundles the CSV, the codebook, the schema and a ", code("datapackage.json"),
                    " in the Frictionless Data standard, ready for a repository such as Zenodo."),
                  div(class = "rs-stack",
                    downloadButton("dl_codebook", "Codebook (HTML, printable)", icon = icon("book")),
                    downloadButton("dl_datapackage", "Data package (.zip)", icon = icon("box-archive"))),
                  br(),
                  h5("Data files in use:"),
                  verbatimTextOutput("db_path_disp"))),
    column(6, box(width = 12, title = "Git", status = "success", solidHeader = TRUE,
                  div(class = "rs-stack",
                    actionButton("git_pull", "Pull from GitHub", icon = icon("arrow-down")),
                    actionButton("git_push", "Commit & push", icon = icon("arrow-up"), class = "rs-primary")),
                  br(),
                  verbatimTextOutput("git_log")),
                  counts_export_box(),
                  box(width = 12, title = "Cite RStone", status = "info", solidHeader = TRUE,
                    p("If you use RStone in your research, please cite it. Reports, R scripts, the codebook and the data package already include this reference."),
                    tags$pre(id = "rs_cite_text", class = "rs-code rs-cite", paste(rstone_citation(), collapse = "")),
                    tags$pre(id = "rs_cite_bib", class = "rs-code rs-cite", paste(rstone_bibtex(), collapse = "\n")),
                    div(class = "rs-btn-row",
                      tags$button(type = "button", class = "btn btn-default rs-copy", `data-copy` = "rs_cite_text", icon("copy"), " Copy reference"),
                      tags$button(type = "button", class = "btn btn-default rs-copy", `data-copy` = "rs_cite_bib", icon("copy"), " Copy BibTeX"))))
  )
}
