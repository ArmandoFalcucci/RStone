# modules/analysis_code.R
# Every chart, table and test in Explore & check is made from R code written
# here. The app runs that code to show the result, and the same code goes
# into the exported R scripts and the Quarto report. So an exported script
# reproduces exactly what was on screen.

.rs_find <- function(rel) {
  for (p in c(rel, file.path("..", "..", rel))) if (file.exists(p)) return(p)
  rel
}
RS_HELPERS_FILE <- normalizePath(.rs_find(file.path("modules", "analysis_helpers.R")), mustWork = FALSE)
RS_HELPER_ENV <- local({
  e <- new.env(parent = globalenv())
  sys.source(RS_HELPERS_FILE, envir = e, keep.source = FALSE)
  e
})
rs_helper_lines <- function() readLines(RS_HELPERS_FILE, encoding = "UTF-8", warn = FALSE)

CHART_TYPES <- c("Bar chart" = "bar", "Stacked bars" = "stacked", "Grouped bars" = "grouped",
                 "Proportions (100% bars)" = "proportional", "Box plot" = "box",
                 "Violin plot" = "violin", "Density" = "density", "Histogram" = "hist",
                 "Scatter plot" = "scatter")

# Which variables each chart uses, and which of them are measurements.
.chart_roles <- function(type) switch(type,
  bar = , stacked = , grouped = , proportional = c("x", "g", "facet"),
  box = , violin = , scatter = c("x", "y", "g", "facet"),
  density = , hist = c("x", "g", "facet"),
  measures = character(), character())
.numeric_roles <- function(type) switch(type,
  box = , violin = "y", density = , hist = "x", scatter = c("x", "y"), character())

.q <- function(x) encodeString(enc2utf8(as.character(x)), quote = '"')
.fill <- function(tpl, ...) {
  v <- list(...)
  for (k in names(v)) tpl <- gsub(paste0("{", k, "}"), v[[k]], tpl, fixed = TRUE)
  tpl
}

# ---- what to draw ------------------------------------------------------------

# A chart specification: the variables and everything needed to write its code
# without the schema (labels, option labels, colours, filters).
chart_spec <- function(sch, type, x = "", y = "", g = "", facet = "", flip = FALSE,
                       accent = RS_HELPER_ENV$rs_palette[1], conds = list(),
                       filter_text = character(), fields = character()) {
  roles <- .chart_roles(type)
  pick <- function(r, v) if (r %in% roles && !is.null(v) && length(v) && !is.na(v[1])) as.character(v[1]) else ""
  x <- pick("x", x); y <- pick("y", y); g <- pick("g", g); facet <- pick("facet", facet)
  if (identical(g, x)) g <- ""
  vars <- unique(Filter(nzchar, c(x, y, g, facet, fields)))
  lab <- function(f) sub("\\s*\\?$", "", prompt_label(sch$PROMPTS[[f]] %||% f))
  opts <- list()
  for (f in vars) if (toupper(sch$TYPES[[f]] %||% "TEXT") == "MENU" && length(sch$OPTS[[f]]))
    opts[[f]] <- setNames(opt_label(sch, f, sch$OPTS[[f]]), sch$OPTS[[f]])
  list(type = type, x = x, y = y, g = g, facet = facet, flip = isTRUE(flip),
       fields = fields, accent = accent %||% RS_HELPER_ENV$rs_palette[1],
       conds = conds %||% list(), filter_text = filter_text %||% character(),
       labels = setNames(vapply(vars, lab, ""), vars), options = opts)
}

# NULL when the chart can be drawn, otherwise what is still missing.
chart_missing <- function(spec) {
  t <- spec$type
  if (t == "measures") return(if (length(spec$fields)) NULL else "Choose at least one measurement.")
  if (!nzchar(spec$x)) return(if (t %in% c("density", "hist", "scatter")) "Choose the measurement for X." else "Choose the variable for X.")
  if (t %in% c("box", "violin", "scatter") && !nzchar(spec$y)) return("Choose the measurement for Y.")
  if (t %in% c("stacked", "grouped", "proportional") && !nzchar(spec$g)) return("Choose the variable to group by.")
  NULL
}

chart_title <- function(spec) {
  L <- spec$labels; t <- spec$type
  switch(t,
    bar = if (nzchar(spec$g)) paste(L[[spec$g]], "by", L[[spec$x]]) else L[[spec$x]],
    stacked = , grouped = , proportional = paste(L[[spec$g]], "by", L[[spec$x]]),
    box = , violin = paste(L[[spec$y]], "by", L[[spec$x]]),
    density = , hist = if (nzchar(spec$g)) paste(L[[spec$x]], "by", L[[spec$g]]) else L[[spec$x]],
    scatter = paste(L[[spec$y]], "against", L[[spec$x]]),
    measures = "Measurements", "Chart")
}

# ---- the code ----------------------------------------------------------------

.filter_code <- function(conds) {
  if (!length(conds)) return(character())
  blank_token <- if (exists("FILTER_BLANK")) FILTER_BLANK else "__RSTONE_BLANK__"
  vapply(conds, function(cnd) {
    f <- cnd$field; has_blank <- blank_token %in% cnd$values
    vals <- setdiff(cnd$values, blank_token)
    v_expr <- if (!length(vals)) NULL else if (length(vals) == 1) sprintf("%s == %s", f, .q(vals))
              else sprintf("%s %%in%% c(%s)", f, paste(.q(vals), collapse = ", "))
    b_expr <- sprintf("(is.na(%s) | trimws(%s) == \"\")", f, f)
    e <- if (has_blank && !is.null(v_expr)) sprintf("(%s | %s)", v_expr, b_expr)
         else if (has_blank) b_expr else v_expr
    sprintf("  filter(%s) |>", e)
  }, character(1))
}

# Option labels of the menu questions used, as R code.
labels_code <- function(specs) {
  opts <- list()
  for (s in specs) for (f in names(s$options)) opts[[f]] <- s$options[[f]]
  if (!length(opts)) return(character())
  body <- vapply(names(opts), function(f) {
    o <- opts[[f]]
    sprintf("  %s = c(%s)", f, paste(sprintf("%s = %s", .q(names(o)), .q(o)), collapse = ", "))
  }, character(1))
  c("# Answers are stored as codes. These are their labels, in the schema's order.",
    "labels <- list(", paste0(body, c(rep(",", length(body) - 1), "")), ")")
}

.caption_code <- function(spec, what = "records") {
  ft <- if (length(spec$filter_text)) paste0(". Filter: ", paste(spec$filter_text, collapse = "; ")) else ""
  sprintf("caption <- paste0(\"n = \", nrow(d), \" %s\", %s)", what, .q(ft))
}

.prep_code <- function(spec) {
  if (spec$type == "measures") {
    f <- spec$fields
    return(c(
      sprintf("measures <- c(%s)", paste(sprintf("%s = %s", f, .q(spec$labels[f])), collapse = ", ")),
      "d <- df |>", .filter_code(spec$conds),
      sprintf("  transmute(%s)", paste(sprintf("%s = as_number(%s)", f, f), collapse = ", ")),
      .caption_code(spec)))
  }
  num_vars <- unique(unlist(lapply(.numeric_roles(spec$type), function(r) spec[[r]])))
  vars <- unique(Filter(nzchar, c(spec$x, spec$y, spec$g, spec$facet)))
  conv <- vapply(vars, function(f) {
    if (f %in% num_vars) sprintf("%s = as_number(%s)", f, f)
    else if (!is.null(spec$options[[f]])) sprintf("%s = as_labels(%s, labels$%s)", f, f, f)
    else sprintf("%s = as_labels(%s)", f, f)
  }, character(1))
  out <- c("d <- df |>", .filter_code(spec$conds),
           sprintf("  mutate(%s) |>", paste(conv, collapse = ", ")),
           sprintf("  filter(%s)", paste(sprintf("!is.na(%s)", vars), collapse = ", ")))
  if (nzchar(spec$g)) out <- c(out,
    sprintf("d$%s <- fold_groups(d$%s)", spec$g, spec$g),
    sprintf("colours <- group_colours(d$%s)", spec$g))
  c(out, "d <- droplevels(d)", .caption_code(spec))
}

.plot_code <- function(spec) {
  t <- spec$type; X <- spec$x; Y <- spec$y; G <- spec$g; Fc <- spec$facet
  L <- spec$labels; ACC <- .q(spec$accent); TITLE <- .q(chart_title(spec))
  facet <- if (nzchar(Fc)) sprintf("  facet_wrap(vars(%s)) +", Fc) else character()
  wrapx <- "  scale_x_discrete(labels = scales::label_wrap(14)) +"
  flip <- if (spec$flip && t %in% c("stacked", "grouped", "proportional", "box", "violin")) "p <- p + coord_flip()" else character()
  grp_scales <- function(aes = c("fill")) vapply(aes, function(a) sprintf("  scale_%s_manual(values = colours) +", a), "")
  by <- function(...) paste(Filter(nzchar, c(...)), collapse = ", ")
  code <- switch(t,
    bar = if (!nzchar(G)) {
      if (!spec$flip) c(
        sprintf("cnt <- count(d, %s)", by(X, Fc)),
        sprintf("p <- ggplot(cnt, aes(x = n, y = %s)) +", X),
        sprintf("  geom_col(fill = %s, width = 0.7) +", ACC),
        "  geom_text(aes(label = n), hjust = -0.3, size = 3.4, colour = \"grey20\") +",
        "  scale_y_discrete(limits = rev) +",
        "  scale_x_continuous(breaks = whole_breaks, expand = expansion(mult = c(0, 0.12))) +", facet,
        sprintf("  labs(title = %s, x = \"Count\", y = NULL, caption = caption) +", TITLE),
        "  rs_theme() + theme(panel.grid.major.y = element_blank())")
      else c(
        sprintf("cnt <- count(d, %s)", by(X, Fc)),
        sprintf("p <- ggplot(cnt, aes(x = %s, y = n)) +", X),
        sprintf("  geom_col(fill = %s, width = 0.7) +", ACC),
        "  geom_text(aes(label = n), vjust = -0.5, size = 3.4, colour = \"grey20\") +", wrapx,
        "  scale_y_continuous(breaks = whole_breaks, expand = expansion(mult = c(0, 0.12))) +", facet,
        sprintf("  labs(title = %s, x = NULL, y = \"Count\", caption = caption) +", TITLE),
        "  rs_theme() + theme(panel.grid.major.x = element_blank())")
    } else NULL,
    stacked = , grouped = , proportional = NULL,
    box = c(
      sprintf("p <- ggplot(d, aes(x = %s, y = %s%s)) +", X, Y, if (nzchar(G)) paste0(", fill = ", G) else ""),
      if (!nzchar(G)) c(
        sprintf("  geom_boxplot(fill = %s, alpha = 0.25, colour = \"grey25\", outlier.shape = NA, width = 0.6) +", ACC),
        sprintf("  geom_point(colour = %s, position = position_jitter(width = 0.15, height = 0, seed = 1), size = 1.5, alpha = 0.7) +", ACC))
      else c(
        "  geom_boxplot(alpha = 0.55, colour = \"grey25\", outlier.shape = NA, width = 0.7) +",
        sprintf("  geom_point(aes(colour = %s), position = position_jitterdodge(jitter.width = 0.12, dodge.width = 0.7, seed = 1), size = 1.3, alpha = 0.8, show.legend = FALSE) +", G),
        grp_scales(c("fill", "colour"))),
      wrapx, facet,
      sprintf("  labs(title = %s, x = %s, y = %s%s, caption = caption) +", TITLE, .q(L[[X]]), .q(L[[Y]]),
              if (nzchar(G)) paste0(", fill = ", .q(L[[G]])) else ""),
      "  rs_theme() + theme(panel.grid.major.x = element_blank())"),
    violin = c(
      sprintf("p <- ggplot(d, aes(x = %s, y = %s%s)) +", X, Y, if (nzchar(G)) paste0(", fill = ", G) else ""),
      if (!nzchar(G)) c(
        sprintf("  geom_violin(fill = %s, alpha = 0.25, colour = \"grey45\", scale = \"width\") +", ACC),
        "  geom_boxplot(width = 0.12, fill = \"white\", colour = \"grey25\", outlier.size = 1) +")
      else c(
        "  geom_violin(alpha = 0.45, colour = \"grey45\", scale = \"width\", position = position_dodge(0.9)) +",
        "  geom_boxplot(width = 0.12, fill = \"white\", colour = \"grey25\", outlier.size = 1, position = position_dodge(0.9)) +",
        grp_scales("fill")),
      wrapx, facet,
      sprintf("  labs(title = %s, x = %s, y = %s%s, caption = caption) +", TITLE, .q(L[[X]]), .q(L[[Y]]),
              if (nzchar(G)) paste0(", fill = ", .q(L[[G]])) else ""),
      "  rs_theme() + theme(panel.grid.major.x = element_blank())"),
    density = c(
      if (!nzchar(G)) c(
        sprintf("p <- ggplot(d, aes(x = %s)) +", X),
        sprintf("  geom_density(fill = %s, colour = %s, alpha = 0.3, linewidth = 0.7) +", ACC, ACC))
      else c(
        sprintf("p <- ggplot(d, aes(x = %s, fill = %s, colour = %s)) +", X, G, G),
        "  geom_density(alpha = 0.2, linewidth = 0.7) +", grp_scales(c("fill", "colour"))),
      facet,
      sprintf("  labs(title = %s, x = %s, y = \"Density\"%s, caption = caption) +", TITLE, .q(L[[X]]),
              if (nzchar(G)) sprintf(", fill = %s, colour = %s", .q(L[[G]]), .q(L[[G]])) else ""),
      "  rs_theme()"),
    hist = c(
      if (!nzchar(G)) c(
        sprintf("p <- ggplot(d, aes(x = %s)) +", X),
        sprintf("  geom_histogram(bins = 20, fill = %s, colour = \"white\", linewidth = 0.3) +", ACC),
        "  scale_y_continuous(breaks = whole_breaks) +")
      else c(
        sprintf("p <- ggplot(d, aes(x = %s, fill = %s)) +", X, G),
        "  geom_histogram(bins = 20, colour = \"white\", linewidth = 0.3) +", grp_scales("fill"),
        "  scale_y_continuous(breaks = whole_breaks) +"),
      facet,
      sprintf("  labs(title = %s, x = %s, y = \"Count\"%s, caption = caption) +", TITLE, .q(L[[X]]),
              if (nzchar(G)) paste0(", fill = ", .q(L[[G]])) else ""),
      "  rs_theme()"),
    scatter = c(
      if (nzchar(G)) "shapes <- setNames(rs_shapes[seq_along(colours)], names(colours))",
      sprintf("p <- ggplot(d, aes(x = %s, y = %s)) +", X, Y),
      "  geom_smooth(method = \"lm\", formula = y ~ x, se = FALSE, colour = \"grey40\", linetype = \"dashed\", linewidth = 0.5) +",
      if (!nzchar(G)) sprintf("  geom_point(colour = %s, size = 2, alpha = 0.8) +", ACC)
      else c(sprintf("  geom_point(aes(colour = %s, shape = %s), size = 2.2, alpha = 0.85) +", G, G),
             "  scale_colour_manual(values = colours) +", "  scale_shape_manual(values = shapes) +"),
      facet,
      sprintf("  labs(title = %s, x = %s, y = %s%s, caption = caption) +", TITLE, .q(L[[X]]), .q(L[[Y]]),
              if (nzchar(G)) sprintf(", colour = %s, shape = %s", .q(L[[G]]), .q(L[[G]])) else ""),
      "  rs_theme()"),
    measures = c(
      "long <- tidyr::pivot_longer(d, everything(), names_to = \"Measurement\", values_to = \"Value\") |>",
      "  filter(!is.na(Value)) |>",
      "  mutate(Measurement = factor(measures[Measurement], levels = measures))",
      "p <- ggplot(long, aes(x = \"\", y = Value)) +",
      sprintf("  geom_violin(fill = %s, alpha = 0.25, colour = NA, scale = \"width\") +", ACC),
      "  geom_boxplot(width = 0.18, fill = \"white\", colour = \"grey25\", outlier.size = 1) +",
      "  facet_wrap(vars(Measurement), scales = \"free_y\") +",
      sprintf("  labs(title = %s, x = NULL, y = NULL, caption = caption) +", TITLE),
      "  rs_theme() + theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())"))
  if (is.null(code)) {
    # counts of two categorical variables: stacked, grouped (also a bar chart with a group) or proportions
    tt <- if (t == "bar") "grouped" else t
    geom <- switch(tt,
      stacked = "  geom_col(width = 0.7, colour = \"white\", linewidth = 0.3) +",
      grouped = "  geom_col(position = position_dodge(preserve = \"single\"), width = 0.75, colour = \"white\", linewidth = 0.3) +",
      proportional = c("  geom_col(position = \"fill\", width = 0.7, colour = \"white\", linewidth = 0.3) +",
                       sprintf("  geom_text(data = count(d, %s), aes(x = %s, y = 1, label = paste(\"n =\", n)), inherit.aes = FALSE, vjust = -0.6, size = 3, colour = \"grey30\") +", by(X, Fc), X),
                       "  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.08))) +"))
    code <- c(
      sprintf("cnt <- count(d, %s)", by(X, G, Fc)),
      sprintf("p <- ggplot(cnt, aes(x = %s, y = n, fill = %s)) +", X, G),
      geom, grp_scales("fill"), if (tt != "proportional") "  scale_y_continuous(breaks = whole_breaks) +", wrapx, facet,
      sprintf("  labs(title = %s, x = %s, y = %s, fill = %s, caption = caption) +", TITLE, .q(L[[X]]),
              .q(if (tt == "proportional") "Share" else "Count"), .q(L[[G]])),
      "  rs_theme() + theme(panel.grid.major.x = element_blank())")
  }
  c(code, flip)
}

.table_code <- function(spec) {
  t <- spec$type; X <- spec$x; Y <- spec$y; G <- spec$g; L <- spec$labels
  labs_vec <- function(vars) {
    vars <- Filter(nzchar, vars)
    sprintf("c(%s)", paste(sprintf("%s = %s", vars, .q(L[vars])), collapse = ", "))
  }
  by_vec <- function(vars) {
    vars <- Filter(nzchar, vars)
    if (!length(vars)) "character()" else sprintf("c(%s)", paste(.q(vars), collapse = ", "))
  }
  switch(t,
    bar = if (nzchar(G)) sprintf("tab <- cross_table(d$%s, d$%s, %s)", X, G, .q(L[[X]]))
          else sprintf("tab <- count_table(d$%s, %s)", X, .q(L[[X]])),
    stacked = , grouped = , proportional = sprintf("tab <- cross_table(d$%s, d$%s, %s)", X, G, .q(L[[X]])),
    box = , violin = sprintf("tab <- label_columns(describe(d, %s, by = %s), %s)", .q(Y), by_vec(c(X, G)), labs_vec(c(X, G))),
    density = , hist = if (nzchar(G)) sprintf("tab <- label_columns(describe(d, %s, by = %s), %s)", .q(X), by_vec(G), labs_vec(G))
                       else sprintf("tab <- describe(d, %s)", .q(X)),
    scatter = c(
      sprintf("tab <- rbind(cbind(Measurement = %s, describe(d, %s, by = %s)),", .q(L[[X]]), .q(X), by_vec(G)),
      sprintf("             cbind(Measurement = %s, describe(d, %s, by = %s)))", .q(L[[Y]]), .q(Y), by_vec(G)),
      if (nzchar(G)) sprintf("tab <- label_columns(tab, %s)", labs_vec(G))),
    measures = "tab <- do.call(rbind, lapply(names(measures), function(f) cbind(Measurement = measures[[f]], describe(d, f))))",
    "tab <- NULL")
}

.test_code <- function(spec) {
  t <- spec$type; X <- spec$x; Y <- spec$y; G <- spec$g
  switch(t,
    bar = if (nzchar(G)) sprintf("test <- test_independence(d$%s, d$%s)", X, G) else "test <- NA_character_",
    stacked = , grouped = , proportional = sprintf("test <- test_independence(d$%s, d$%s)", X, G),
    box = , violin = sprintf("test <- test_groups(d$%s, d$%s)", Y, X),
    density = , hist = if (nzchar(G)) sprintf("test <- test_groups(d$%s, d$%s)", X, G) else "test <- NA_character_",
    scatter = sprintf("test <- test_correlation(d$%s, d$%s)", X, Y),
    "test <- NA_character_")
}

chart_code <- function(spec) {
  list(prep = .prep_code(spec), plot = .plot_code(spec),
       table = .table_code(spec), test = .test_code(spec))
}

# ---- running it in the app ---------------------------------------------------

# Runs the chart's code on the data (all records, stored codes), exactly as an
# exported script would. Returns the plot, table, test text and n.
run_chart <- function(spec, df) {
  miss <- chart_missing(spec)
  if (!is.null(miss)) return(list(plot = message_plot(miss), table = NULL, test = NA_character_, n = 0, error = miss))
  code <- chart_code(spec)
  env <- new.env(parent = RS_HELPER_ENV)
  env$df <- df
  res <- tryCatch({
    eval(parse(text = c(labels_code(list(spec)), code$prep)), env)
    if (!nrow(env$d)) stop("No records with these answers.")
    eval(parse(text = c(code$plot, code$table, code$test)), env)
    list(plot = env$p, table = env$tab, test = env$test, n = nrow(env$d), error = NULL)
  }, error = function(e) list(plot = message_plot(conditionMessage(e)), table = NULL,
                              test = NA_character_, n = 0, error = conditionMessage(e)))
  res$code <- code
  res
}

# Charts in the app are drawn here rather than handed back to renderPlot().
# Handed back, Shiny adds click-and-hover data for every panel of a chart split
# into panels; RStone doesn't use it, and jsonlite prints a notice in the R
# console each time such a chart is redrawn. The chart looks the same either way.
draw_plot <- function(p) {
  if (!is.null(p)) print(p)
  invisible(NULL)
}

message_plot <- function(msg) {
  ggplot2::ggplot() + ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg, size = 5, colour = "grey45") +
    ggplot2::theme_void()
}

# ---- exported files ----------------------------------------------------------


.header_lines <- function(title, meta) {
  c("# ============================================================",
    paste("#", title),
    sprintf("# Made with RStone %s on %s.", meta$version %||% "", format(Sys.time(), "%Y-%m-%d %H:%M")),
    if (nzchar(meta$site %||% "")) paste("# Project:", meta$site),
    sprintf("# Data: %s (schema %s)", meta$data_file %||% "", meta$schema %||% ""),
    "#",
    "# If you use RStone in your research, please cite it:",
    paste("#", strwrap(rstone_citation(meta$version %||% ""), 74)),
    "# ============================================================", "")
}

.setup_lines <- function(meta) {
  c("suppressPackageStartupMessages({",
    "  library(dplyr)",
    "  library(ggplot2)",
    "})",
    "",
    "# The data file, relative to the RStone folder. Run this from that folder,",
    "# or write the file's full path here.",
    sprintf("data_file <- %s", .q(meta$data_file %||% "data/data.csv")),
    "if (!file.exists(data_file))",
    "  stop(\"Can't find \", data_file, \". Run this from the RStone folder, or write the full path above.\")",
    "df <- utils::read.csv(data_file, colClasses = \"character\", na.strings = \"\",",
    "                      check.names = FALSE, fileEncoding = \"UTF-8\")")
}

# One chart as a standalone R script.
chart_script <- function(spec, meta) {
  code <- chart_code(spec)
  c(.header_lines(paste("RStone chart:", chart_title(spec)), meta),
    .setup_lines(meta), "", rs_helper_lines(), "",
    labels_code(list(spec)), "",
    "# ---- the chart ----", code$prep, "", code$plot, "print(p)", "",
    "# Save it, e.g. for a publication:",
    "# ggsave(\"chart.pdf\", p, width = 8, height = 5)",
    "# ggsave(\"chart.png\", p, width = 8, height = 5, dpi = 300)", "",
    "# ---- the table ----", code$table, "print(tab)", "",
    "# ---- exploratory test ----", code$test, "if (!is.na(test)) cat(test, \"\\n\")")
}

# Several charts in one script (the Overview, or the Report builder's items).
charts_script <- function(specs, meta, title = "RStone charts") {
  out <- c(.header_lines(title, meta), .setup_lines(meta), "", rs_helper_lines(), "",
           labels_code(specs), "")
  for (i in seq_along(specs)) {
    s <- specs[[i]]; code <- chart_code(s)
    out <- c(out, sprintf("# ---- %d. %s ----", i, chart_title(s)), code$prep, code$plot, "print(p)",
             code$table, "print(tab)", code$test, "if (!is.na(test)) cat(test, \"\\n\")", "")
  }
  out
}

# The Quarto report: text to rework, figures, tables and tests, methods and references.
quarto_report <- function(items, meta) {
  is_counts <- function(it) identical(it$type, "counts") && !is.null(it$cspec)
  specs <- Filter(Negate(is.null), lapply(Filter(Negate(is_counts), items), `[[`, "spec"))
  has_counts <- any(vapply(items, is_counts, logical(1)))
  yaml_str <- function(x) .q(x)
  out <- c("---",
    paste("title:", yaml_str(meta$title %||% "RStone report")),
    if (nzchar(meta$subtitle %||% "")) paste("subtitle:", yaml_str(meta$subtitle)),
    if (nzchar(meta$analyst %||% "")) paste("author:", yaml_str(meta$analyst)),
    "date: today",
    "format:",
    "  html:",
    "    embed-resources: true",
    "    toc: true",
    "  docx:",
    "    toc: true",
    "execute:",
    "  echo: false",
    "  warning: false",
    "  message: false",
    "fig-width: 8",
    "fig-height: 5",
    "---", "",
    "<!--",
    sprintf("Made with RStone %s on %s.", meta$version %||% "", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "Save this file in your RStone folder, open it in RStudio, write your text",
    "where the notes say, then click Render. It makes a web page (HTML) by",
    "default; for a Word file, choose 'Render DOCX' from the Render menu.",
    "Every figure, table and test is made by the R code below, from the data",
    "file named in the first code chunk.",
    "-->", "",
    "```{r}", "#| label: setup", "#| include: false",
    .setup_lines(meta), "", rs_helper_lines(), "", if (has_counts) c(counts_helper_lines(), ""),
    labels_code(specs), "```", "",
    if (nzchar(meta$intro %||% "")) c(meta$intro, "")
    else "<!-- Write the introduction here: the assemblage, the questions, what the report shows. -->", "")
  k <- 0; kc <- 0
  for (it in items) {
    if (identical(it$type, "heading")) { out <- c(out, paste("#", it$label), ""); next }
    if (is_counts(it)) {
      kc <- kc + 1
      is_chart <- isTRUE(it$cspec$chart)
      out <- c(out, paste("##", it$label), "",
               if (nzchar(it$text %||% "")) c(it$text, "")
               else c(sprintf("<!-- Describe what this %s shows. -->", if (is_chart) "figure" else "table"), ""),
               "```{r}", sprintf("#| label: counts-%d", kc), counts_code(it$cspec),
               if (is_chart) "p" else "report_table(tab)", "```", "",
               if (!is_chart) c("`r if (!is.null(attr(tab, \"note\"))) paste0(\"*\", attr(tab, \"note\"), \"*\")`", ""))
      next
    }
    if (is.null(it$spec)) next
    k <- k + 1; code <- chart_code(it$spec)
    out <- c(out, paste("##", it$label), "",
             if (nzchar(it$text %||% "")) c(it$text, "")
             else c("<!-- Describe what this figure shows. -->", ""),
             "```{r}", sprintf("#| label: chart-%d", k), code$prep, code$plot,
             "p + labs(title = NULL)   # the section heading above is the title", "```", "",
             "```{r}", code$test, "```", "",
             "`r if (!is.na(test)) paste('*Exploratory test.*', test)`", "",
             "```{r}", code$table, "report_table(tab)", "```", "")
  }
  out <- c(out, "## Data and methods", "",
    sprintf("The data are %s, entered with RStone %s [@rstone] using the schema %s. %s",
            "`r nrow(df)` records", meta$version %||% "", meta$schema %||% "",
            "Each figure gives the number of records it uses and any filter applied."),
    if (has_counts) paste("Following the sampling strategy, other pieces were counted per bag, by raw material and category, rather than recorded one by one:",
                          "`r nrow(cn$bags)` bags with `r format(sum(counts_long(cn)$COUNT), big.mark = ',')` pieces."),
    "Answers are shown with their labels; the data file stores short codes, listed in the project codebook.",
    "The tests are exploratory: chi-square or Fisher's exact test with Cram\u00e9r's V for two categorical variables, the Kruskal-Wallis test with epsilon-squared for a measurement across groups, and Spearman's rank correlation for two measurements. They are run one at a time, without correction for multiple comparisons.",
    "", "## References", "",
    rstone_citation(meta$version %||% ""), "",
    "`r format(citation(), style = 'text')`", "",
    "`r format(citation('ggplot2'), style = 'text')`", "")
  sub("\\[@rstone\\]", "(Falcucci 2026)", out)
}

# ---- bag counts tables ---------------------------------------------------------
# A table of totals from Bag counts → Summary, for the Report builder. Like a
# chart, it's kept as a specification and made by R code (counts_helpers.R),
# which the app runs and the report and scripts contain.

RS_COUNTS_HELPERS_FILE <- normalizePath(.rs_find(file.path("modules", "counts_helpers.R")), mustWork = FALSE)
RS_COUNTS_ENV <- local({
  e <- new.env(parent = RS_HELPER_ENV)
  sys.source(RS_COUNTS_HELPERS_FILE, envir = e, keep.source = FALSE)
  e
})
counts_helper_lines <- function() readLines(RS_COUNTS_HELPERS_FILE, encoding = "UTF-8", warn = FALSE)

# chart = TRUE: a bar chart of the totals instead of the table; percent = TRUE
# makes each bar 100%.
counts_table_spec <- function(by, records = FALSE, filters = list(), layout = "long",
                              labels = character(), value_labels = list(), counts_file = "counts/bags.csv",
                              chart = FALSE, percent = FALSE) {
  chart <- isTRUE(chart) && length(by) > 0
  list(by = as.character(by), records = isTRUE(records), filters = filters[lengths(filters) > 0],
       layout = if (!chart && identical(layout, "cross") && length(by) >= 2) "cross" else "long",
       labels = labels, value_labels = value_labels, counts_file = counts_file,
       chart = chart, percent = chart && isTRUE(percent))
}

counts_table_title <- function(spec, name_of = function(x) x) {
  what <- if (length(spec$by)) paste("Pieces by", paste(tolower(vapply(spec$by, name_of, "")), collapse = " and ")) else "All pieces"
  paste0(what, if (spec$records) ", counted and recorded" else ", counted")
}

.r_vec <- function(x) if (!length(x)) "character()" else
  sprintf("c(%s)", paste(if (is.null(names(x)) || !any(nzchar(names(x)))) .q(x)
                         else sprintf("%s = %s", .q(names(x)), .q(x)), collapse = ", "))
.r_list <- function(l) if (!length(l)) "list()" else
  sprintf("list(%s)", paste(sprintf("%s = %s", .q(names(l)), vapply(l, .r_vec, "")), collapse = ",\n       "))

# The code that makes the table (tab), from the counts file and, when the
# recorded pieces are added, the records (df).
counts_code <- function(spec) {
  c(sprintf("cn <- read_counts(%s)", .q(spec$counts_file)),
    "tab <- counts_table(cn,",
    sprintf("  by = %s,", .r_vec(spec$by)),
    sprintf("  records = %s,", if (spec$records) "df" else "NULL"),
    sprintf("  filters = %s,", .r_list(spec$filters)),
    sprintf("  layout = %s,", .q(spec$layout)),
    sprintf("  labels = %s,", .r_vec(spec$labels)),
    sprintf("  value_labels = %s%s)", .r_list(spec$value_labels), if (isTRUE(spec$chart)) ", total = FALSE" else ""),
    if (isTRUE(spec$chart)) sprintf("p <- counts_chart(tab, percent = %s)", if (isTRUE(spec$percent)) "TRUE" else "FALSE"))
}

# Runs that code, as an exported script would: the counts file named in the
# spec, and the records in df.
run_counts_table <- function(spec, df, cn = NULL) {
  env <- new.env(parent = RS_COUNTS_ENV)
  env$df <- df
  tryCatch({
    code <- counts_code(spec)
    if (!is.null(cn)) { env$cn <- cn; code <- code[-1] }
    eval(parse(text = code), env)
    list(table = env$tab, plot = if (isTRUE(spec$chart)) env$p, error = NULL)
  }, error = function(e) list(table = NULL, plot = NULL, error = conditionMessage(e)))
}

counts_script <- function(spec, title, meta) {
  c(.header_lines(paste("RStone bag counts:", title), meta),
    if (spec$records) c(.setup_lines(meta), "") else
      c("# The counts file, relative to the RStone folder. Run this from that folder,",
        "# or write the file's full path in read_counts() below.", ""),
    counts_helper_lines(), "",
    if (isTRUE(spec$chart)) c(
      "# ---- the chart ----", counts_code(spec), "print(p)", "",
      "# Save it, e.g. for a publication:",
      "# ggplot2::ggsave(\"counts_chart.pdf\", p, width = 8, height = 5)",
      "# ggplot2::ggsave(\"counts_chart.png\", p, width = 8, height = 5, dpi = 300)")
    else c(
      "# ---- the table ----", counts_code(spec), "print(tab)", "if (!is.null(attr(tab, \"note\"))) cat(attr(tab, \"note\"), \"\\n\")", "",
      "# Save it, e.g. to open in a spreadsheet:",
      "# utils::write.csv(tab, \"counts_table.csv\", row.names = FALSE)"))
}
