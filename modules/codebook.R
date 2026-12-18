# modules/codebook.R
# Turns the schema (+ the data) into:
#   - a printable HTML codebook: every field, its question, type, when it is
#     shown, allowed values with codes, labels, definitions and counts;
#   - a Frictionless Data Package descriptor (datapackage.json), the standard
#     way to publish a table together with its data dictionary;
#   - a zip with both, the CSV, and the schema files.
# Pure functions (no Shiny), so they can be tested and used from scripts:
#   source("helpers.R"); source("modules/codebook.R")
#   sch <- build_schema("schemas/default.cfg")
#   writeLines(codebook_html(sch, read_data_file("data/x.csv", ...)), "codebook.html")

TYPE_NAMES <- c(MENU = "Menu (one choice)", TEXT = "Text", NOTE = "Notes (long text)",
                NUMERIC = "Number", INSTRUMENT = "Number", IMAGE = "Image file path",
                DATETIME = "Date and time (filled in automatically)")

.html_esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}

# "Raw material is Other" / "Category is not Core" / "... is one of A, B"
.cond_phrase <- function(cl, sch) {
  lbl <- prompt_label(sch$PROMPTS[[cl$f]] %||% cl$f)
  vals <- opt_label(sch, cl$f, cl$v)
  verb <- if (length(vals) > 1) (if (isTRUE(cl$not)) "is not one of" else "is one of")
          else (if (isTRUE(cl$not)) "is not" else "is")
  sprintf("%s %s %s", lbl, verb, paste(vals, collapse = ", "))
}
# Plain-language version of a condition list, following eval_conds():
# OR binds tighter than AND.
condition_text <- function(conds, sch) {
  if (!length(conds)) return("")
  groups <- list(); cur <- list(conds[[1]])
  if (length(conds) > 1) for (i in seq_len(length(conds) - 1)) {
    if (isTRUE(conds[[i]]$or)) cur <- c(cur, list(conds[[i + 1]]))
    else { groups <- c(groups, list(cur)); cur <- list(conds[[i + 1]]) }
  }
  groups <- c(groups, list(cur))
  parts <- vapply(groups, function(g) {
    ph <- vapply(g, .cond_phrase, "", sch = sch)
    if (length(ph) > 1 && length(groups) > 1) sprintf("(%s)", paste(ph, collapse = " or "))
    else paste(ph, collapse = " or ")
  }, "")
  paste(parts, collapse = " and ")
}

required_text <- function(f, sch) {
  if (f %in% sch$REQUIRED) return("Yes")
  rq <- sch$REQUIRED_IF[[f]]
  if (!is.null(rq)) return(paste("When", .cond_phrase(rq, sch)))
  "No"
}

.num_summary <- function(x) {
  n <- suppressWarnings(as.numeric(x[!is.na(x) & nzchar(trimws(x))]))
  bad <- sum(is.na(n)); n <- n[!is.na(n)]
  if (!length(n)) return(NULL)
  list(n = length(n), min = min(n), median = stats::median(n), max = max(n), bad = bad)
}

codebook_font_css <- function() {
  f <- file.path("www", "fonts", "atkinson-hyperlegible-next-latin-wght-normal.woff2")
  if (!file.exists(f)) return("")
  sprintf("@font-face{font-family:'Atkinson Hyperlegible Next';src:url(%s) format('woff2');font-weight:200 800;}",
          base64enc::dataURI(file = f, mime = "font/woff2"))
}

codebook_html <- function(sch, df = NULL, site = NULL, data_file = NULL,
                          generated = Sys.time()) {
  df <- df %||% data.frame()
  n_rec <- nrow(df)
  title <- site %||% sch$site_name %||% "RStone"
  tag <- sch$version_tag %||% schema_version_tag(sch)
  esc <- .html_esc
  secs <- sch$SECTION_ORDER
  field_sec <- vapply(sch$fields, function(f) sch$SECTIONS[[f]] %||% "", "")
  groups <- if (length(secs)) c(if (any(!nzchar(field_sec))) "", secs) else ""

  field_html <- function(f) {
    type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
    x <- if (f %in% names(df)) as.character(df[[f]]) else character(0)
    filled <- sum(!is.na(x) & nzchar(trimws(x)))
    rows <- c(
      sprintf("<dt>Type</dt><dd>%s</dd>", esc(TYPE_NAMES[[type_]] %||% type_)),
      sprintf("<dt>Required</dt><dd>%s</dd>", esc(required_text(f, sch))),
      sprintf("<dt>Asked</dt><dd>%s</dd>",
              if (length(sch$CONDS[[f]])) esc(paste("When", condition_text(sch$CONDS[[f]], sch))) else "Always"),
      if (type_ %in% c("NUMERIC", "INSTRUMENT") && (!is.null(sch$MIN[[f]]) || !is.null(sch$MAX[[f]])))
        sprintf("<dt>Allowed range</dt><dd>%s to %s</dd>",
                esc(sch$MIN[[f]] %||% "-"), esc(sch$MAX[[f]] %||% "-")),
      if (!is.null(sch$PATTERN[[f]]))
        sprintf("<dt>Pattern</dt><dd><code>%s</code>%s</dd>", esc(sch$PATTERN[[f]]),
                if (!is.null(sch$PATTERN_MESSAGE[[f]])) paste0(": ", esc(sch$PATTERN_MESSAGE[[f]])) else ""),
      if (f %in% sch$UNIQUE) "<dt>Unique</dt><dd>Yes, no two records share a value</dd>",
      if (length(sch$CHECKS[[f]]))
        sprintf("<dt>Soft check</dt><dd>%s</dd>", paste(vapply(sch$CHECKS[[f]], function(ck)
          sprintf("Warns when <em>%s</em> isn't true: %s", esc(sub("\\s*\\|.*$", "", ck$text)), esc(ck$message)), ""),
          collapse = "<br>")),
      if (f %in% sch$CARRY) "<dt>Carried over</dt><dd>Pre-filled from the previous record</dd>",
      if (n_rec) sprintf("<dt>Filled in</dt><dd>%d of %d records</dd>", filled, n_rec)
    )
    opts_tbl <- ""
    if (type_ == "MENU" && length(sch$OPTS[[f]])) {
      o <- sch$OPTS[[f]]
      cnt <- if (n_rec) vapply(o, function(v) sum(x == v, na.rm = TRUE), 0) else rep(NA, length(o))
      other <- if (n_rec) sum(!is.na(x) & nzchar(x) & !(x %in% o)) else 0
      has_lab <- !is.null(sch$LABELS[[f]]); has_def <- length(sch$DEFS[[f]]) > 0
      head <- paste0("<tr><th>Code</th>", if (has_lab) "<th>Label</th>" else "",
                     if (has_def) "<th>Definition</th>" else "",
                     if (n_rec) "<th class='n'>Records</th>" else "", "</tr>")
      body <- vapply(seq_along(o), function(i) paste0(
        "<tr><td><code>", esc(o[i]), "</code></td>",
        if (has_lab) paste0("<td>", esc(opt_label(sch, f, o[i])), "</td>") else "",
        if (has_def) paste0("<td>", esc(opt_def(sch, f, o[i])), "</td>") else "",
        if (n_rec) sprintf("<td class='n'>%d</td>", as.integer(cnt[i])) else "",
        "</tr>"), "")
      if (other) body <- c(body, sprintf(
        "<tr class='warn'><td colspan='%d'>Values not in this list</td><td class='n'>%d</td></tr>",
        1 + has_lab + has_def, other))
      opts_tbl <- paste0("<table class='opts'><thead>", head, "</thead><tbody>",
                         paste(body, collapse = ""), "</tbody></table>")
    }
    num <- ""
    if (type_ %in% c("NUMERIC", "INSTRUMENT") && n_rec) {
      ns <- .num_summary(x)
      if (!is.null(ns)) num <- sprintf(
        "<p class='num'>In the data: %d values, from %s to %s (median %s)%s.</p>",
        ns$n, format(ns$min), format(ns$max), format(round(ns$median, 2)),
        if (ns$bad) sprintf("; %d entries aren't numbers", ns$bad) else "")
    }
    help <- if (!is.null(sch$HELP[[f]])) sprintf("<p class='help'>%s</p>", esc(sch$HELP[[f]])) else ""
    if (!is.null(sch$FIGURES[[f]])) {
      fp <- figure_file(sch, f); cap <- sch$FIGURES[[f]]$caption
      help <- paste0(help, if (!is.null(fp))
        sprintf("<figure class='fig'><img src='%s' alt='%s'>%s</figure>", figure_data_uri(fp),
                esc(if (nzchar(cap)) cap else prompt_label(sch$PROMPTS[[f]] %||% f)),
                if (nzchar(cap)) sprintf("<figcaption>%s</figcaption>", esc(cap)) else "")
      else sprintf("<p class='help'>Figure not found: %s</p>", esc(sch$FIGURES[[f]]$path)))
    }
    sprintf(paste0("<section class='field' id='f-%s'><h3>%s <code class='fname'>%s</code></h3>",
                   "%s<dl>%s</dl>%s%s</section>"),
            esc(f), esc(prompt_label(sch$PROMPTS[[f]] %||% f)), esc(f), help,
            paste(unlist(rows), collapse = ""), opts_tbl, num)
  }

  toc <- paste0("<ol class='toc'>", paste(vapply(groups, function(g) {
    fs <- sch$fields[field_sec == g]
    if (!length(fs)) return("")
    sprintf("<li><a href='#s-%s'>%s</a> <span>%d fields</span></li>",
            esc(gsub("[^A-Za-z0-9]+", "-", if (nzchar(g)) g else "general")),
            esc(if (nzchar(g)) g else "General"), length(fs))
  }, ""), collapse = ""), "</ol>")

  body <- paste(vapply(groups, function(g) {
    fs <- sch$fields[field_sec == g]
    if (!length(fs)) return("")
    sprintf("<h2 id='s-%s'>%s</h2>%s",
            esc(gsub("[^A-Za-z0-9]+", "-", if (nzchar(g)) g else "general")),
            esc(if (nzchar(g)) g else "General"),
            paste(vapply(fs, field_html, ""), collapse = ""))
  }, ""), collapse = "")

  sys_cols <- paste0(
    "<h2 id='s-system'>Columns added by RStone</h2>",
    "<section class='field'><h3>Date entered <code class='fname'>DATEOFDATAENTRY</code></h3>",
    "<p class='help'>When the record was saved, as YYYY-MM-DD HH:MM:SS (computer clock).</p></section>",
    "<section class='field'><h3>Schema version <code class='fname'>SCHEMAVERSION</code></h3>",
    "<p class='help'>The version of this schema the record was entered with: the schema's VERSION ",
    "(if set) and a fingerprint of its fields and options. Every version used is kept in ",
    "<code>schemas/history/</code>.</p></section>")

  css <- paste0(codebook_font_css(), "
:root{--ink:#23292F;--muted:#5D676F;--line:#D4D9D2;--raised:#F5F6F3}
*{box-sizing:border-box}
body{font-family:'Atkinson Hyperlegible Next',system-ui,-apple-system,'Segoe UI',sans-serif;color:var(--ink);
  margin:0;line-height:1.5;font-size:15px;background:#fff}
main{max-width:860px;margin:0 auto;padding:40px 28px 80px}
h1{font-size:2.1em;line-height:1.15;margin:0 0 6px;letter-spacing:-.015em}
.meta{color:var(--muted);margin:0 0 26px}
.meta span{display:inline-block;margin-right:18px}
h2{font-size:1.35em;margin:42px 0 6px;padding-bottom:6px;border-bottom:2px solid var(--ink)}
h3{font-size:1.08em;margin:0 0 4px}
.fname{font-size:.78em;color:var(--muted);font-weight:400;margin-left:6px}
code{font-family:ui-monospace,'SFMono-Regular',Consolas,monospace;font-size:.92em}
.field{padding:16px 0 14px;border-bottom:1px solid var(--line);break-inside:avoid}
.help{margin:2px 0 8px;max-width:70ch}
.fig{margin:6px 0 12px}.fig img{max-width:100%;max-height:520px;border:1px solid #ddd;border-radius:4px}
.fig figcaption{color:#5d676f;font-size:.9em;margin-top:4px}
dl{display:grid;grid-template-columns:9em 1fr;gap:2px 14px;margin:6px 0 8px;font-size:.93em}
dt{color:var(--muted)} dd{margin:0}
table.opts{border-collapse:collapse;width:100%;font-size:.92em;margin:8px 0 4px}
table.opts th{text-align:left;color:var(--muted);font-weight:600;border-bottom:1.5px solid var(--ink);padding:4px 8px 4px 0}
table.opts td{border-bottom:1px solid var(--line);padding:4px 8px 4px 0;vertical-align:top}
table.opts .n{text-align:right;font-variant-numeric:tabular-nums;white-space:nowrap}
a{color:var(--ink)} a:hover{color:#2E5E7E}
tr.warn td{color:#8A5A00}
.num{font-size:.93em;color:var(--muted);margin:4px 0}
.toc{columns:2;padding-left:1.2em;margin:0 0 10px} .toc span{color:var(--muted);font-size:.88em}
.intro{background:var(--raised);border-radius:8px;padding:12px 16px;font-size:.95em;max-width:70ch}
footer.cite{margin-top:48px;padding-top:14px;border-top:1px solid var(--line);color:var(--muted);font-size:13px}
@media print{main{padding:0}h2{break-after:avoid}.field{break-inside:avoid}a{color:inherit;text-decoration:none}}
")
  meta <- paste0(
    "<p class='meta'>",
    sprintf("<span>Schema version <code>%s</code></span>", esc(tag)),
    if (!is.null(data_file)) sprintf("<span>Data file <code>%s</code></span>", esc(basename(data_file))) else "",
    if (n_rec) sprintf("<span>%d records</span>", n_rec) else "",
    sprintf("<span>Generated %s</span>", esc(format(generated, "%d %B %Y, %H:%M"))),
    if (nzchar(sch$author %||% "")) sprintf("<span>Author %s</span>", esc(sch$author)) else "",
    "</p>")
  intro <- paste0(
    "<p class='intro'>",
    if (nzchar(sch$description %||% ""))
      paste0(esc(sub("([^.!?])$", "\\1.", trimws(sch$description))), " ") else "",
    "Each field below is one column of the data file. <em>Code</em> is the value stored in the ",
    "file; <em>Label</em> is what analysts saw while recording. <em>Asked</em> says when the ",
    "question appears; a field that wasn't asked is left empty.</p>")

  paste0("<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'>",
         "<meta name='viewport' content='width=device-width,initial-scale=1'>",
         sprintf("<title>%s codebook</title>", esc(title)),
         "<style>", css, "</style></head><body><main>",
         sprintf("<h1>%s codebook</h1>", esc(title)), meta, intro, toc, body, sys_cols,
         sprintf("<footer class='cite'>Recorded with RStone. If you use RStone in your research, please cite: %s</footer>",
                 esc(rstone_citation())),
         "</main></body></html>")
}

# ----- Frictionless Data Package -----
.slug <- function(x) {
  s <- tolower(gsub("[^A-Za-z0-9._-]+", "-", x %||% "data"))
  s <- gsub("^-+|-+$", "", s)
  if (!nzchar(s)) "data" else s
}

datapackage_descriptor <- function(sch, df = NULL, site = NULL, csv_path = "data/data.csv",
                                   created = Sys.time()) {
  df <- df %||% data.frame()
  title <- site %||% sch$site_name %||% "RStone"
  tag <- sch$version_tag %||% schema_version_tag(sch)
  idf <- sch$UNIQUE[1] %||% sch$fields[1]
  col_vals <- function(f) if (f %in% names(df)) {
    x <- as.character(df[[f]]); x[!is.na(x) & nzchar(x)]
  } else character(0)

  fld <- function(f) {
    type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
    x <- col_vals(f)
    out <- list(name = f, title = prompt_label(sch$PROMPTS[[f]] %||% f))
    notes <- character(0)
    if (!is.null(sch$HELP[[f]])) notes <- c(notes, sch$HELP[[f]])
    if (length(sch$CONDS[[f]])) notes <- c(notes, paste0("Asked when ", condition_text(sch$CONDS[[f]], sch), "."))
    for (ck in sch$CHECKS[[f]])
      notes <- c(notes, sprintf("Soft check: %s is expected (%s); exceptions were confirmed by the analyst.",
                                sub("\\s*\\|.*$", "", ck$text), ck$message))
    cons <- list()
    if (type_ %in% c("NUMERIC", "INSTRUMENT")) {
      bad <- sum(is.na(suppressWarnings(as.numeric(x))))
      if (bad) { out$type <- "string"; notes <- c(notes, sprintf("Intended as a number; %d entries are not numbers.", bad)) }
      else {
        out$type <- "number"
        n <- suppressWarnings(as.numeric(x))
        mn <- sch$MIN[[f]]; mx <- sch$MAX[[f]]
        if (!is.null(mn) && !is.na(mn) && all(n >= mn)) cons$minimum <- mn
        if (!is.null(mx) && !is.na(mx) && all(n <= mx)) cons$maximum <- mx
      }
    } else {
      out$type <- "string"
      if (type_ == "MENU" && length(sch$OPTS[[f]])) {
        o <- sch$OPTS[[f]]
        if (all(x %in% o)) cons$enum <- as.list(o)
        else notes <- c(notes, "Some entries are not in the menu list (see the codebook).")
        out$categories <- lapply(o, function(v) {
          c(list(value = v, label = opt_label(sch, f, v)),
            if (nzchar(opt_def(sch, f, v))) list(description = opt_def(sch, f, v)))
        })
      }
      if (type_ == "IMAGE") notes <- c(notes, "Path to an image file.")
      pat <- sch$PATTERN[[f]]
      if (!is.null(pat) && nzchar(pat)) {
        p2 <- sub("^\\^", "", sub("\\$$", "", pat))
        if (all(grepl(paste0("^(?:", p2, ")$"), x, perl = TRUE))) cons$pattern <- p2
      }
    }
    if (f %in% sch$REQUIRED && f %in% names(df) && length(x) == nrow(df)) cons$required <- TRUE
    if (f == idf && length(x) == nrow(df) && !anyDuplicated(x)) cons$unique <- TRUE
    if (length(notes)) out$description <- paste(notes, collapse = " ")
    if (length(cons)) out$constraints <- cons
    out
  }

  dt <- col_vals("DATEOFDATAENTRY")
  date_field <- if (all(grepl("^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}$", dt)))
    list(name = "DATEOFDATAENTRY", title = "Date entered", type = "datetime",
         format = "%Y-%m-%d %H:%M:%S", description = "When the record was saved (computer clock).")
  else list(name = "DATEOFDATAENTRY", title = "Date entered", type = "string",
            description = "When the record was saved (computer clock).")

  cols <- if (ncol(df)) names(df) else c("DATEOFDATAENTRY", sch$fields)
  fields <- lapply(cols, function(cl) {
    if (cl == "DATEOFDATAENTRY") return(date_field)
    if (cl == "SCHEMAVERSION") return(list(name = cl, title = "Schema version", type = "string",
      description = "Schema version the record was entered with (VERSION@fingerprint)."))
    if (cl %in% sch$fields) return(fld(cl))
    list(name = cl, type = "string", description = "Column not in the current schema (kept from earlier data).")
  })

  ids <- col_vals(idf)
  schema <- list(fields = fields, missingValues = list(""))
  if (idf %in% cols && length(ids) == nrow(df) && !anyDuplicated(ids)) schema$primaryKey <- idf

  dp <- list(
    profile = "tabular-data-package",
    name = .slug(title),
    title = paste(title, "lithic data"),
    version = if (nzchar(sch$version %||% "")) sch$version else NULL,
    created = format(as.POSIXct(created), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    description = paste0(
      if (nzchar(sch$description %||% "")) paste0(sch$description, " ") else "",
      sprintf("Recorded with RStone %s (https://doi.org/%s). Schema version %s. See codebook.html for definitions.",
              .rstone_version(), rstone_doi(), tag)),
    contributors = if (nzchar(sch$author %||% "")) list(list(title = sch$author, role = "author")) else NULL,
    resources = list(list(
      name = .slug(tools::file_path_sans_ext(basename(csv_path))),
      path = csv_path, profile = "tabular-data-resource",
      format = "csv", mediatype = "text/csv", encoding = "utf-8",
      schema = schema))
  )
  dp[!vapply(dp, is.null, logical(1))]
}

# Build the zip: datapackage.json, data/<file>.csv, codebook.html, schema/.
write_data_package <- function(zip_path, sch, df, site = NULL, data_file = "data.csv",
                               schema_file = NULL) {
  tmp <- tempfile("rstone_pkg_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(file.path(tmp, "data")); dir.create(file.path(tmp, "schema"))
  csv_rel <- file.path("data", basename(data_file))
  readr::write_csv(df, file.path(tmp, csv_rel), na = "")
  dp <- datapackage_descriptor(sch, df, site = site, csv_path = csv_rel)
  jsonlite::write_json(dp, file.path(tmp, "datapackage.json"), auto_unbox = TRUE,
                       pretty = TRUE, null = "null", digits = NA)
  writeLines(enc2utf8(codebook_html(sch, df, site = site, data_file = data_file)),
             file.path(tmp, "codebook.html"), useBytes = TRUE)
  if (!is.null(schema_file) && file.exists(schema_file)) {
    file.copy(schema_file, file.path(tmp, "schema", basename(schema_file)))
    mf <- unique(c(unlist(sch$MENU_FILES), unlist(lapply(sch$FIGURES, `[[`, "path"))))
    if (length(mf)) for (m in mf) {
      p <- resolve_menu_path(m, dirname(schema_file))
      if (!is.null(p)) {
        dest <- file.path(tmp, "schema", m)
        dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
        file.copy(p, dest)
      }
    }
  }
  files <- list.files(tmp, recursive = TRUE)
  zip_path <- normalizePath(zip_path, mustWork = FALSE)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zip(zip_path, files = files, root = tmp, mode = "mirror",
             include_directories = FALSE)
  } else {
    old <- setwd(tmp); on.exit(setwd(old), add = TRUE)
    res <- utils::zip(zip_path, files, flags = "-r9Xq")
    if (!identical(as.integer(res), 0L))
      stop("Couldn't create the zip. Install the 'zip' package: install.packages('zip')")
  }
  invisible(zip_path)
}
