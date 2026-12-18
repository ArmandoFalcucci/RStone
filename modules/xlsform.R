# modules/xlsform.R
# Import a form designed as an XLSForm (the spreadsheet format used by ODK,
# KoboToolbox and Ona) and turn it into an RStone CFG schema.
#
#   res <- xlsform_to_cfg("my_form.xlsx")
#   res$cfg        CFG text
#   res$menus      named list: file name -> data.frame(code, label, definition)
#   res$report     character vector: what was converted / skipped and why
#
# What carries over:
#   survey sheet   type, name, label, hint (-> HELP), required, relevant
#                  (-> CONDITIONs), constraint (simple ranges / regex),
#                  begin_group/end_group (-> sections)
#   choices sheet  list_name, name (-> stored code), label, and an optional
#                  "definition"/"description" column
#   settings sheet form_id (-> TABLE), form_title (-> DESCRIPTION), version
# Anything RStone can't represent (calculations, repeats, select_multiple,
# complex expressions...) is listed in the report rather than silently lost.

.xf_col <- function(df, base) {
  nm <- names(df); low <- tolower(nm)
  hit <- which(low == base)
  if (!length(hit)) hit <- which(startsWith(low, paste0(base, "::")))
  if (!length(hit)) return(rep("", nrow(df)))
  v <- as.character(df[[hit[1]]]); v[is.na(v)] <- ""; trimws(v)
}
.xf_truthy <- function(x) tolower(trimws(x)) %in% c("yes", "true", "true()", "1", "y")

# Field names in CFG must be single tokens; XLSForm names already are.
.xf_name <- function(x) toupper(gsub("[^A-Za-z0-9_]", "_", x))

# Parse a single comparison: ${f} = 'v', ${f} != 'v', selected(${f}, 'v'),
# not(selected(${f}, 'v')). Returns list(f, v, not) or NULL.
.xf_term <- function(t) {
  t <- trimws(t)
  while (grepl("^\\(.*\\)$", t) && .xf_balanced(substr(t, 2, nchar(t) - 1))) t <- trimws(substr(t, 2, nchar(t) - 1))
  neg <- FALSE
  m <- regmatches(t, regexec("^not\\s*\\((.*)\\)$", t, perl = TRUE))[[1]]
  if (length(m)) { neg <- TRUE; t <- trimws(m[2]) }
  val <- "(?:'([^']*)'|\"([^\"]*)\"|(-?[0-9.]+))"
  m <- regmatches(t, regexec(paste0("^selected\\s*\\(\\s*\\$\\{([A-Za-z0-9_.-]+)\\}\\s*,\\s*", val, "\\s*\\)$"), t, perl = TRUE))[[1]]
  if (length(m)) return(list(f = m[2], v = paste0(m[3], m[4], m[5]), not = neg))
  m <- regmatches(t, regexec(paste0("^\\$\\{([A-Za-z0-9_.-]+)\\}\\s*(!=|=)\\s*", val, "$"), t, perl = TRUE))[[1]]
  if (length(m)) return(list(f = m[2], v = paste0(m[4], m[5], m[6]), not = xor(neg, m[3] == "!=")))
  NULL
}
.xf_balanced <- function(s) {
  d <- 0; inq <- ""
  for (ch in strsplit(s, "")[[1]]) {
    if (nzchar(inq)) { if (ch == inq) inq <- ""; next }
    if (ch %in% c("'", '"')) { inq <- ch; next }
    if (ch == "(") d <- d + 1 else if (ch == ")") { d <- d - 1; if (d < 0) return(FALSE) }
  }
  d == 0
}
# Split on a keyword (" and " / " or ") at parenthesis depth 0, outside quotes.
.xf_split_top <- function(s, kw) {
  out <- character(0); d <- 0; inq <- ""; start <- 1; i <- 1; n <- nchar(s)
  pat <- paste0(" ", kw, " ")
  while (i <= n) {
    ch <- substr(s, i, i)
    if (nzchar(inq)) { if (ch == inq) inq <- ""; i <- i + 1; next }
    if (ch %in% c("'", '"')) { inq <- ch; i <- i + 1; next }
    if (ch == "(") d <- d + 1 else if (ch == ")") d <- d - 1
    if (d == 0 && tolower(substr(s, i, i + nchar(pat) - 1)) == pat) {
      out <- c(out, substr(s, start, i - 1)); i <- i + nchar(pat); start <- i; next
    }
    i <- i + 1
  }
  trimws(c(out, substr(s, start, n)))
}

# Convert an XLSForm "relevant" expression into RStone CONDITION lines.
# RStone evaluates OR-chains first, then AND between them, so we accept:
#   a and b and c       (a or b) and c        a or b or c
# where each term is a comparison as in .xf_term(). Same-field ORs become one
# condition with several values. Returns list(lines, ok, why).
relevant_to_conditions <- function(expr, name_map) {
  e <- gsub("\\s+", " ", trimws(expr))
  if (!nzchar(e)) return(list(lines = character(0), ok = TRUE))
  ors <- .xf_split_top(e, "or")
  if (length(ors) > 1 && any(vapply(ors, function(p) length(.xf_split_top(p, "and")) > 1, logical(1))))
    return(list(lines = character(0), ok = FALSE, why = "mixes 'and' and 'or' without brackets"))
  groups <- if (length(ors) > 1) list(ors) else lapply(.xf_split_top(e, "and"), function(p) {
    p <- trimws(p)
    if (grepl("^\\(.*\\)$", p) && .xf_balanced(substr(p, 2, nchar(p) - 1)))
      p <- substr(p, 2, nchar(p) - 1)
    inner <- .xf_split_top(trimws(p), "or")
    if (any(vapply(inner, function(q) length(.xf_split_top(q, "and")) > 1, logical(1)))) return(NULL)
    inner
  })
  if (any(vapply(groups, is.null, logical(1))))
    return(list(lines = character(0), ok = FALSE, why = "nested 'and' inside 'or'"))
  conds <- list()
  for (g in groups) {
    terms <- lapply(g, .xf_term)
    if (any(vapply(terms, is.null, logical(1))))
      return(list(lines = character(0), ok = FALSE, why = "uses an expression RStone can't evaluate"))
    # merge same-field, non-negated ORs into one multi-value condition
    fs <- vapply(terms, `[[`, "", "f"); ng <- vapply(terms, `[[`, FALSE, "not")
    if (length(terms) > 1 && length(unique(fs)) == 1 && !any(ng))
      terms <- list(list(f = fs[1], v = vapply(terms, `[[`, "", "v"), not = FALSE))
    for (k in seq_along(terms)) {
      t <- terms[[k]]
      if (!t$f %in% names(name_map))
        return(list(lines = character(0), ok = FALSE, why = sprintf("refers to unknown field ${%s}", t$f)))
      if (any(grepl("[, ]", t$v)))
        return(list(lines = character(0), ok = FALSE, why = "compares with a value containing a comma or space"))
      conds[[length(conds) + 1]] <- list(f = name_map[[t$f]], v = t$v, not = t$not,
                                         or = k < length(terms))
    }
  }
  lines <- vapply(seq_along(conds), function(i) {
    c <- conds[[i]]
    sprintf("CONDITION%d=%s%s %s%s", i, c$f, if (c$not) " NOT" else "",
            paste(c$v, collapse = ","), if (c$or) " OR" else "")
  }, "")
  list(lines = lines, ok = TRUE)
}

# Simple constraints: ". >= 0 and . <= 500", ". > 0", "regex(., '^[A-Z]+$')"
constraint_to_keys <- function(expr, name_map = list(), field = NULL, message = "") {
  e <- trimws(expr); if (!nzchar(e)) return(list(lines = character(0), ok = TRUE))
  parts <- .xf_split_top(gsub("\\s+", " ", e), "and"); out <- character(0); n_ck <- 0
  for (p in parts) {
    p <- trimws(p)
    # comparison with another question -> soft check (RStone warns, doesn't block)
    m <- regmatches(p, regexec("^\\.\\s*(<=|>=|!=|<|>|=)\\s*\\$\\{([A-Za-z0-9_.-]+)\\}$", p))[[1]]
    if (length(m) && !is.null(field) && m[3] %in% names(name_map)) {
      n_ck <- n_ck + 1
      msg <- if (nzchar(message)) gsub("[;|\r\n]+", " ", message) else
               sprintf("%s %s %s is expected", field, m[2], name_map[[m[3]]])
      out <- c(out, sprintf("CHECK%d=%s %s %s | %s", n_ck, field, m[2], name_map[[m[3]]], msg))
      next
    }
    m <- regmatches(p, regexec("^\\.\\s*(>=|>|<=|<)\\s*(-?[0-9.]+)$", p))[[1]]
    if (length(m)) { out <- c(out, sprintf("%s=%s", if (m[2] %in% c(">=", ">")) "MIN" else "MAX", m[3])); next }
    m <- regmatches(p, regexec("^(-?[0-9.]+)\\s*(<=|<)\\s*\\.$", p))[[1]]
    if (length(m)) { out <- c(out, sprintf("MIN=%s", m[2])); next }
    m <- regmatches(p, regexec("^regex\\s*\\(\\s*\\.\\s*,\\s*'(.*)'\\s*\\)$", p))[[1]]
    if (length(m)) {
      out <- c(out, sprintf("PATTERN=%s", m[2]))
      if (nzchar(message)) out <- c(out, sprintf("PATTERN_MESSAGE=%s", gsub("[;\r\n]+", " ", message)))
      next
    }
    return(list(lines = character(0), ok = FALSE))
  }
  list(lines = out, ok = TRUE, strict = grepl("(^|[^<>])[<>][^=]", e))
}

xlsform_to_cfg <- function(path, source_name = basename(path)) {
  if (!requireNamespace("readxl", quietly = TRUE))
    stop("Reading XLSForms needs the 'readxl' package: install.packages('readxl')")
  sheets <- readxl::excel_sheets(path)
  low <- tolower(sheets)
  if (!"survey" %in% low) stop("This file has no 'survey' sheet, so it isn't an XLSForm.")
  rd <- function(nm) {
    i <- which(low == nm); if (!length(i)) return(NULL)
    d <- readxl::read_excel(path, sheet = sheets[i[1]], col_types = "text", .name_repair = "minimal")
    as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  }
  survey <- rd("survey"); choices <- rd("choices"); settings <- rd("settings")
  report <- character(0); note <- function(...) report <<- c(report, sprintf(...))

  stype <- .xf_col(survey, "type"); sname <- .xf_col(survey, "name")
  slabel <- .xf_col(survey, "label"); shint <- .xf_col(survey, "hint")
  sreq <- .xf_col(survey, "required"); srel <- .xf_col(survey, "relevant")
  scon <- .xf_col(survey, "constraint"); sapp <- tolower(.xf_col(survey, "appearance"))
  sparams <- .xf_col(survey, "parameters")
  smsg <- .xf_col(survey, "constraint_message")

  # choices -> menu tables
  menus <- list()
  if (!is.null(choices) && nrow(choices)) {
    ln <- .xf_col(choices, "list_name"); if (!any(nzchar(ln))) ln <- .xf_col(choices, "list name")
    cn <- .xf_col(choices, "name"); cl <- .xf_col(choices, "label")
    cd <- .xf_col(choices, "definition"); if (!any(nzchar(cd))) cd <- .xf_col(choices, "description")
    for (l in unique(ln[nzchar(ln)])) {
      k <- ln == l & nzchar(cn)
      menus[[l]] <- data.frame(code = cn[k], label = ifelse(nzchar(cl[k]), cl[k], cn[k]),
                               definition = cd[k], stringsAsFactors = FALSE)
    }
  }

  form_id <- title <- version <- ""
  if (!is.null(settings) && nrow(settings)) {
    form_id <- .xf_col(settings, "form_id")[1]; title <- .xf_col(settings, "form_title")[1]
    version <- .xf_col(settings, "version")[1]
  }
  if (!nzchar(form_id)) form_id <- tools::file_path_sans_ext(source_name)
  form_slug <- gsub("[^A-Za-z0-9_]+", "_", form_id)

  # first pass: which rows become fields (needed to resolve ${refs})
  name_map <- list(); rows <- list(); section <- character(0)
  for (i in seq_len(nrow(survey))) {
    t <- tolower(gsub("\\s+", " ", stype[i])); nm <- sname[i]
    if (!nzchar(t)) next
    if (t %in% c("begin group", "begin_group")) { section <- c(section, if (nzchar(slabel[i])) slabel[i] else nm); next }
    if (t %in% c("end group", "end_group")) { section <- head(section, -1); next }
    if (t %in% c("begin repeat", "begin_repeat")) { note("Repeat '%s': repeats aren't supported; its questions are imported as ordinary fields.", nm); next }
    if (t %in% c("end repeat", "end_repeat")) next
    kind <- NULL; list_name <- NULL
    if (grepl("^select_one ", t) || grepl("^select_one_from_file ", t)) {
      kind <- "MENU"; list_name <- trimws(sub("^select_one(_from_file)? ", "", stype[i]))
    } else if (grepl("^select_multiple", t)) {
      kind <- "TEXT"; note("'%s' is select_multiple: imported as a text field (RStone records one choice per field).", nm)
    } else if (t %in% c("text", "barcode")) {
      kind <- if (grepl("multiline", sapp[i])) "NOTE" else "TEXT"
    } else if (t %in% c("integer", "decimal", "range")) {
      kind <- "NUMERIC"
    } else if (t %in% c("image", "photo")) {
      kind <- "IMAGE"
    } else if (t %in% c("date")) {
      kind <- "TEXT"
    } else if (t %in% c("start", "end", "today", "deviceid", "username", "phonenumber", "audit",
                        "simserial", "subscriberid", "start-geopoint")) {
      note("'%s' (%s) is device metadata: skipped (RStone stamps DATEOFDATAENTRY itself).", nm, t); next
    } else if (t %in% c("note")) {
      note("Note '%s' is display-only: skipped. Consider moving its text into a hint.", nm); next
    } else if (t %in% c("calculate", "hidden")) {
      note("'%s' is a %s field: skipped (RStone doesn't compute values).", nm, t); next
    } else {
      note("'%s' has type '%s', which RStone doesn't support: skipped.", nm, stype[i]); next
    }
    if (!nzchar(nm)) { note("Row %d has no name: skipped.", i + 1); next }
    fn <- .xf_name(nm)
    if (fn %in% unlist(name_map)) { note("Duplicate name '%s': later one skipped.", nm); next }
    name_map[[nm]] <- fn
    rows[[length(rows) + 1]] <- list(i = i, name = nm, field = fn, kind = kind, list_name = list_name,
                                     date = t == "date", range = t == "range",
                                     section = if (length(section)) tail(section, 1) else "")
  }
  if (!length(rows)) stop("No questions in this form could be imported.")

  # RStone needs a unique record ID as the first field. Use the form's own ID
  # question if it has one (id, specimen_id, catalogue_no, find_number, ...).
  fields_all <- vapply(rows, `[[`, "", "field")
  id_like <- grepl(paste0("^(ID|[A-Z]*_?ID|(SPECIMEN|CATALOG|CATALOGUE|FIND|OBJECT|ARTEFACT|ARTIFACT|",
                          "ITEM|SAMPLE|RECORD|INVENTORY|ACCESSION)_?(NO|NUM|NUMBER|ID|CODE)?)$"),
                   fields_all) & vapply(rows, function(r) r$kind %in% c("TEXT", "NUMERIC"), logical(1))
  id_field <- if ("ID" %in% fields_all) "ID" else if (any(id_like)) fields_all[which(id_like)[1]] else NULL
  has_id <- !is.null(id_field)
  lines <- c(sprintf("; Imported from the XLSForm '%s' on %s by RStone.", source_name, format(Sys.Date())),
             "; Check the import notes shown in the app before recording.", "",
             "[RStone]", sprintf("TABLE=%s", form_slug),
             sprintf("DATABASE=data/%s.csv", form_slug),
             if (nzchar(version)) sprintf("VERSION=%s", version),
             if (nzchar(title)) sprintf("DESCRIPTION=%s", gsub(";", ",", title)), "")
  if (!has_id) {
    lines <- c(lines, "[ID]", "TYPE=TEXT", "PROMPT=Specimen ID", "REQUIRED=True", "UNIQUE=True", "")
    note("Added an ID field first: RStone needs a unique ID for every record.")
  } else {
    id_row <- which(fields_all == id_field)
    rows <- c(rows[id_row], rows[-id_row])
    note("'%s' is used as the record ID: it's asked first, is required and must be unique.",
         rows[[1]]$name)
  }
  menus_used <- list(); cur_sec <- ""
  for (r in rows) {
    i <- r$i
    if (!identical(r$section, cur_sec) && nzchar(r$section)) {
      lines <- c(lines, sprintf("[*%s*]", gsub("[\\[\\]*;]", "", r$section)), "")
    }
    cur_sec <- r$section
    b <- c(sprintf("[%s]", r$field), sprintf("TYPE=%s", r$kind),
           sprintf("PROMPT=%s", gsub(";", ",", if (nzchar(slabel[i])) gsub("[*_#]", "", slabel[i]) else r$name)))
    if (nzchar(shint[i])) b <- c(b, sprintf("HELP=%s", gsub("[;\r\n]+", " ", shint[i])))
    if (has_id && r$field == id_field) b <- c(b, "REQUIRED=True", "UNIQUE=True")
    else if (.xf_truthy(sreq[i])) b <- c(b, "REQUIRED=True")
    else if (nzchar(sreq[i]) && !tolower(sreq[i]) %in% c("no", "false", "false()", "0"))
      note("'%s': conditional 'required' (%s) not imported; the field is optional.", r$name, sreq[i])
    if (r$kind == "MENU") {
      m <- menus[[r$list_name]]
      if (is.null(m) || !nrow(m)) {
        note("'%s': choice list '%s' not found; imported as text.", r$name, r$list_name)
        b[2] <- "TYPE=TEXT"
      } else {
        fname <- sprintf("%s_%s.csv", form_slug, gsub("[^A-Za-z0-9_]+", "_", r$list_name))
        menus_used[[fname]] <- m
        b <- c(b, sprintf("MENU_FILE=menus/%s", fname))
      }
    }
    if (r$date) b <- c(b, "PATTERN=^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
                       if (!nzchar(shint[i])) "HELP=Date as YYYY-MM-DD")
    if (r$range && nzchar(sparams[i])) {
      st <- regmatches(sparams[i], regexec("start\\s*=\\s*(-?[0-9.]+)", sparams[i]))[[1]]
      en <- regmatches(sparams[i], regexec("end\\s*=\\s*(-?[0-9.]+)", sparams[i]))[[1]]
      if (length(st)) b <- c(b, sprintf("MIN=%s", st[2]))
      if (length(en)) b <- c(b, sprintf("MAX=%s", en[2]))
    }
    if (nzchar(scon[i])) {
      ck <- constraint_to_keys(scon[i], name_map, r$field, smsg[i])
      if (ck$ok && any(grepl("^CHECK", ck$lines)))
        note("'%s': constraint '%s' imported as a soft check (RStone warns instead of blocking).",
             r$name, scon[i])
      if (ck$ok) {
        b <- c(b, ck$lines)
        if (isTRUE(ck$strict)) note("'%s': strict limit in '%s' imported as inclusive MIN/MAX.", r$name, scon[i])
      } else note("'%s': constraint '%s' not imported.", r$name, scon[i])
    }
    if (nzchar(srel[i])) {
      rc <- relevant_to_conditions(srel[i], name_map)
      if (rc$ok) b <- c(b, rc$lines)
      else note("'%s': condition '%s' not imported (%s); the question is always asked.", r$name, srel[i], rc$why)
    }
    lines <- c(lines, b, "")
  }
  if (any(grepl("^CONDITION[0-9]+=\\S+ NOT ", lines)))
    note(paste("Conditions with 'not equal' are imported. Unlike ODK, RStone doesn't ask such a",
               "question when the field it depends on was left empty."))
  summary <- sprintf("Imported %d fields%s.", length(rows) + !has_id,
                     if (length(menus_used)) sprintf(" and %d option lists", length(menus_used)) else "")
  list(cfg = paste(lines[!is.na(lines)], collapse = "\n"), menus = menus_used,
       report = c(summary, report), form_id = form_slug)
}

# Write the converted schema into schemas/ (never overwriting an existing file).
save_imported_schema <- function(res, schema_dir = "schemas") {
  base <- res$form_id; path <- file.path(schema_dir, paste0(base, ".cfg")); k <- 1
  while (file.exists(path)) { k <- k + 1; path <- file.path(schema_dir, sprintf("%s_%d.cfg", base, k)) }
  if (length(res$menus)) {
    dir.create(file.path(schema_dir, "menus"), showWarnings = FALSE, recursive = TRUE)
    for (fn in names(res$menus))
      readr::write_csv(res$menus[[fn]], file.path(schema_dir, "menus", fn), na = "")
  }
  writeLines(enc2utf8(res$cfg), path, useBytes = TRUE)
  path
}
