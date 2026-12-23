# helpers.R - core data, schema, condition, validation, persistence
# Sourced by app.R

# ===== utility =====

`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (length(a) == 0) return(b)
  # Only NA / empty-string checks make sense for atomic length-1 values.
  # Functions, lists and environments are returned as-is (calling is.na()
  # on them would warn "applied to non-(list or vector)" and can error).
  if (is.atomic(a) && length(a) == 1) {
    if (is.na(a)) return(b)
    if (is.character(a) && !nzchar(a)) return(b)
  }
  a
}

# ===== schema metadata block =====
# The optional block at the top of a CFG holds project metadata (TABLE=, DATABASE=)
# rather than a recording field. Any block with one of these names is treated as
# metadata. "[RStone]" is the natural choice; "[E5]" is kept for compatibility
# with schemas written in the original E5 format.
META_BLOCK_NAMES <- c("RSTONE", "E5", "META", "CONFIG", "SCHEMA", "SETTINGS")

# A block is metadata if it carries a recognised name, OR it looks like metadata
# (has TABLE=/DATABASE= and none of the field-defining keys). The second test
# stops a stray title block from silently becoming a phantom first field.
is_meta_block <- function(nm, b) {
  if (toupper(nm) %in% META_BLOCK_NAMES) return(TRUE)
  keys <- toupper(names(b))
  has_meta_key  <- any(c("TABLE", "DATABASE") %in% keys)
  has_field_key <- any(c("TYPE", "PROMPT", "MENU", "MENU_FILE",
                         "MIN", "MAX", "PATTERN", "CARRY", "UNIQUE",
                         "REQUIRED", "REQUIRED_IF") %in% keys)
  has_meta_key && !has_field_key
}

is_empty_val <- function(v) {
  tryCatch({
    if (is.null(v)) return(TRUE)
    if (length(v) == 0) return(TRUE)
    v1 <- v[1]
    if (is.na(v1)) return(TRUE)
    !nzchar(trimws(as.character(v1)))
  }, error = function(e) TRUE)
}

# Display-friendly version of a PROMPT - drops trailing ':' so we don't end up
# with "Square::" when callers append their own ':' or punctuation.
prompt_label <- function(p) {
  if (is.null(p) || !length(p)) return("")
  trimws(sub("[\\s:]+$", "", as.character(p)[1], perl = TRUE))
}

# ===== logging =====

LOG_FILE <- "log/rstone.log"

log_event <- function(level, msg) {
  tryCatch({
    if (!dir.exists("log")) dir.create("log", recursive = TRUE)
    line <- sprintf("[%s] %-5s %s",
                    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    toupper(level), msg)
    cat(line, "\n", file = LOG_FILE, append = TRUE, sep = "")
  }, error = function(e) NULL)
}
log_info  <- function(msg) log_event("info",  msg)
log_warn  <- function(msg) log_event("warn",  msg)
log_error <- function(msg) log_event("error", msg)

# ===== CFG parser (with sections) =====

parse_cfg <- function(text) {
  if (length(text) == 1 && grepl("\n", text, fixed = TRUE)) {
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  } else {
    lines <- text
  }
  lines <- sub(";.*$", "", lines)
  lines <- trimws(lines)
  lines <- lines[lines != "" & !startsWith(lines, "#")]

  blocks   <- list()
  sections <- list()   # field name -> section label
  current_section <- NULL
  current <- NULL
  repeated <- character()

  for (line in lines) {
    # Section marker: [*Section Name*]
    if (grepl("^\\[\\*.+\\*\\]$", line)) {
      current_section <- trimws(sub("^\\[\\*(.+)\\*\\]$", "\\1", line))
      next
    }
    if (grepl("^\\[.+\\]$", line)) {
      current <- toupper(sub("^\\[(.+)\\]$", "\\1", line))
      if (!is.null(blocks[[current]])) repeated <- c(repeated, current)
      blocks[[current]] <- list()
      if (!is.null(current_section) && !current %in% META_BLOCK_NAMES)
        sections[[current]] <- current_section
    } else if (!is.null(current) && grepl("=", line, fixed = TRUE)) {
      eq  <- regexpr("=", line, fixed = TRUE)
      key <- trimws(toupper(substr(line, 1, eq - 1)))
      val <- trimws(substr(line, eq + 1, nchar(line)))
      blocks[[current]][[key]] <- val
    }
  }
  list(blocks = blocks, sections = sections, repeated = unique(repeated))
}

parse_condition <- function(s) {
  s <- trimws(s %||% "")
  if (!nzchar(s)) return(NULL)
  or_flag <- FALSE
  if (grepl("\\s+OR\\s*$",  s, ignore.case = TRUE)) {
    or_flag <- TRUE
    s <- sub("\\s+OR\\s*$",  "", s, ignore.case = TRUE)
  } else if (grepl("\\s+AND\\s*$", s, ignore.case = TRUE)) {
    s <- sub("\\s+AND\\s*$", "", s, ignore.case = TRUE)
  }
  parts <- strsplit(trimws(s), "\\s+", perl = TRUE)[[1]]
  if (length(parts) < 2) return(NULL)
  field <- toupper(parts[1])
  rest  <- parts[-1]
  not_flag <- FALSE
  if (length(rest) && toupper(rest[1]) == "NOT") {
    not_flag <- TRUE
    rest <- rest[-1]
  }
  values <- trimws(strsplit(paste(rest, collapse = " "), ",", fixed = TRUE)[[1]])
  values <- values[nzchar(values)]
  list(f = field, v = values, not = not_flag, or = or_flag)
}

# Split a MENU= value into options. Plain comma lists work as in E5; an
# option that itself contains a comma can be written in double quotes:
#   MENU=Complete,"Proximal, nearly complete",Distal
split_menu <- function(val) {
  val <- val %||% ""
  if (!nzchar(trimws(val))) return(character(0))
  if (!grepl('"', val, fixed = TRUE)) {
    o <- trimws(strsplit(val, ",", fixed = TRUE)[[1]])
    return(o[nzchar(o)])
  }
  o <- tryCatch(scan(text = val, what = "character", sep = ",", quote = '"',
                     strip.white = TRUE, quiet = TRUE),
                error = function(e) trimws(strsplit(val, ",", fixed = TRUE)[[1]]))
  o[nzchar(o)]
}

# Menu options from an external file (E5 MENU_FILE). Two layouts:
#   - one option per line (as in E5);
#   - a CSV/TSV whose first row is a header starting with "code" (or
#     "value"), with optional "label" and "definition" columns:
#         code,label,definition
#         CHT,Chert,"Fine-grained siliceous rock ..."
#     The code is what's stored in the data; the label is what analysts see;
#     the definition is shown while choosing and printed in the codebook.
# Returns list(values, labels, defs) - labels/defs are named by code.
resolve_menu_path <- function(path, schema_dir = "schemas") {
  candidates <- unique(c(path, file.path(schema_dir, basename(path)),
                         file.path(schema_dir, path)))
  for (p in candidates) if (file.exists(p)) return(p)
  NULL
}
read_menu_file <- function(path, schema_dir = "schemas") {
  p <- resolve_menu_path(path, schema_dir)
  empty <- list(values = character(0), labels = character(0), defs = character(0))
  if (is.null(p)) { warning("MENU_FILE not found: ", path); return(empty) }
  lines <- readLines(p, warn = FALSE, encoding = "UTF-8")
  lines <- sub("^\ufeff", "", lines)            # strip a UTF-8 BOM
  nonblank <- trimws(lines)[nzchar(trimws(lines))]
  if (!length(nonblank)) return(empty)
  first <- tolower(trimws(gsub('"', "", strsplit(nonblank[1], "[,\t;]")[[1]][1])))
  if (first %in% c("code", "value", "name")) {
    sep <- if (grepl("\t", nonblank[1])) "\t" else if (grepl(";", nonblank[1]) && !grepl(",", nonblank[1])) ";" else ","
    df <- utils::read.table(text = paste(lines, collapse = "\n"), sep = sep, header = TRUE,
                            quote = '"', comment.char = "", colClasses = "character",
                            na.strings = character(0), strip.white = TRUE,
                            blank.lines.skip = TRUE, check.names = FALSE, encoding = "UTF-8")
    names(df) <- tolower(trimws(names(df)))
    codes <- trimws(df[[1]])
    keep <- nzchar(codes)
    codes <- codes[keep]
    lab_col <- intersect(c("label", "labels", "name_label"), names(df))[1]
    def_col <- intersect(c("definition", "description", "definitions", "help"), names(df))[1]
    labels <- if (!is.na(lab_col)) trimws(df[[lab_col]][keep]) else codes
    labels[!nzchar(labels)] <- codes[!nzchar(labels)]
    defs <- if (!is.na(def_col)) trimws(df[[def_col]][keep]) else rep("", length(codes))
    return(list(values = codes, labels = stats::setNames(labels, codes),
                defs = stats::setNames(defs, codes)[nzchar(defs)]))
  }
  list(values = nonblank, labels = character(0), defs = character(0))
}
load_menu_file <- function(path, schema_dir = "schemas") read_menu_file(path, schema_dir)$values

build_schema <- function(text_or_path, schema_dir = "schemas") {
  text <- if (length(text_or_path) == 1 && file.exists(text_or_path)) {
    paste(readLines(text_or_path, warn = FALSE), collapse = "\n")
  } else {
    text_or_path
  }
  parsed <- parse_cfg(text)
  menu_problems <- character()
  blocks <- parsed$blocks
  sections <- parsed$sections
  is_meta <- vapply(names(blocks),
                    function(nm) is_meta_block(nm, blocks[[nm]]), logical(1))
  meta   <- if (any(is_meta)) blocks[[ which(is_meta)[1] ]] else list()
  fields <- names(blocks)[!is_meta]
  if (!length(fields)) stop("Schema has no field definitions.")

  OPTS <- list(); TYPES <- list(); PROMPTS <- list(); CONDS <- list()
  MINV <- list(); MAXV <- list(); PATTS <- list(); PATT_MSG <- list(); REQ_IF <- list()
  LABELS <- list(); DEFS <- list(); HELP <- list(); MENU_FILES <- list()
  CHECKS <- list(); FIGURES <- list()
  CARRY <- character(); REQ <- character(); UNQ <- character()

  for (f in fields) {
    b <- blocks[[f]]
    type_ <- toupper(b[["TYPE"]] %||% "TEXT")
    if (type_ == "INSTRUMENT") type_ <- "NUMERIC"
    if (type_ == "BOOLEAN") {
      OPTS[[f]] <- c("True", "False")
      type_ <- "MENU"
    }
    TYPES[[f]]   <- type_
    PROMPTS[[f]] <- b[["PROMPT"]] %||% f

    if (type_ == "MENU") {
      if (!is.null(b[["MENU_FILE"]])) {
        m <- withCallingHandlers(read_menu_file(b[["MENU_FILE"]], schema_dir),
               warning = function(w) {
                 menu_problems <<- c(menu_problems, sprintf(
                   "%s: the menu file %s wasn't found (looked in %s).", f, b[["MENU_FILE"]], schema_dir))
                 invokeRestart("muffleWarning")
               })
        OPTS[[f]] <- m$values
        MENU_FILES[[f]] <- b[["MENU_FILE"]]
        if (length(m$labels) && any(m$labels != names(m$labels))) LABELS[[f]] <- m$labels
        if (length(m$defs)) DEFS[[f]] <- m$defs
      } else if (!is.null(b[["MENU"]])) {
        OPTS[[f]] <- split_menu(b[["MENU"]])
      }
      if (anyDuplicated(OPTS[[f]]))
        stop(sprintf("Field %s: menu option '%s' is listed twice.", f,
                     OPTS[[f]][anyDuplicated(OPTS[[f]])]))
    }
    if (!is.null(b[["HELP"]]) && nzchar(b[["HELP"]])) HELP[[f]] <- b[["HELP"]]
    if (!is.null(b[["FIGURE"]]) && nzchar(trimws(b[["FIGURE"]])))
      FIGURES[[f]] <- list(path = trimws(b[["FIGURE"]]), caption = trimws(b[["FIGURE_CAPTION"]] %||% ""))
    ck_names <- grep("^CHECK[0-9]*$", names(b), value = TRUE)
    if (length(ck_names)) {
      ck_names <- ck_names[order(suppressWarnings(as.integer(sub("CHECK", "", ck_names))), na.last = FALSE)]
      CHECKS[[f]] <- lapply(ck_names, function(cn) parse_check(b[[cn]], f))
    }
    if (toupper(b[["CARRY"]] %||% "FALSE") == "TRUE")    CARRY <- c(CARRY, f)
    if (toupper(b[["REQUIRED"]] %||% "FALSE") == "TRUE") REQ   <- c(REQ,   f)
    if (toupper(b[["UNIQUE"]] %||% "FALSE") == "TRUE")   UNQ   <- c(UNQ,   f)

    # Numeric range
    if (!is.null(b[["MIN"]])) MINV[[f]] <- suppressWarnings(as.numeric(b[["MIN"]]))
    if (!is.null(b[["MAX"]])) MAXV[[f]] <- suppressWarnings(as.numeric(b[["MAX"]]))
    # Regex pattern
    if (!is.null(b[["PATTERN"]])) PATTS[[f]] <- b[["PATTERN"]]
    if (!is.null(b[["PATTERN_MESSAGE"]]) && nzchar(trimws(b[["PATTERN_MESSAGE"]])))
      PATT_MSG[[f]] <- trimws(b[["PATTERN_MESSAGE"]])
    # Conditional required
    if (!is.null(b[["REQUIRED_IF"]]))
      REQ_IF[[f]] <- parse_condition(b[["REQUIRED_IF"]])

    cnames <- grep("^CONDITION", names(b), value = TRUE)
    if (length(cnames)) cnames <- cnames[order(as.integer(gsub("CONDITION", "", cnames)))]
    cl <- list()
    for (cn in cnames) {
      pc <- parse_condition(b[[cn]])
      if (!is.null(pc)) cl[[length(cl) + 1]] <- pc
    }
    CONDS[[f]] <- cl
  }

  # Soft checks may only compare fields that exist.
  for (f in names(CHECKS)) for (ck in CHECKS[[f]]) {
    for (side in check_fields(ck))
      if (!side %in% fields)
        stop(sprintf("Field %s: CHECK refers to unknown field '%s' (%s)", f, side, ck$text))
  }

  problems <- schema_problems(fields, blocks, parsed$repeated, TYPES, OPTS, CONDS, REQ_IF,
                              MINV, MAXV, PATTS, menu_problems)

  if (!length(REQ)) REQ <- fields[1]
  if (!length(UNQ)) UNQ <- fields[1]

  # ordered section list (in order of first appearance among fields)
  ordered_sections <- character()
  for (f in fields) {
    s <- sections[[f]] %||% ""
    if (nzchar(s) && !(s %in% ordered_sections))
      ordered_sections <- c(ordered_sections, s)
  }

  list(
    meta         = meta,
    site_name    = meta$TABLE %||% "RStone",
    suggested_db = meta$DATABASE %||% file.path("data", paste0(meta$TABLE %||% "data", ".csv")),
    fields       = fields,
    version      = meta$VERSION %||% "",
    description  = meta$DESCRIPTION %||% "",
    author       = meta$AUTHOR %||% "",
    OPTS         = OPTS, TYPES = TYPES, PROMPTS = PROMPTS, CONDS = CONDS,
    LABELS       = LABELS, DEFS = DEFS, HELP = HELP, MENU_FILES = MENU_FILES,
    CHECKS       = CHECKS,
    FIGURES      = FIGURES,
    schema_dir   = schema_dir,
    MIN = MINV, MAX = MAXV, PATTERN = PATTS, PATTERN_MESSAGE = PATT_MSG, REQUIRED_IF = REQ_IF,
    CARRY        = CARRY,
    REQUIRED     = REQ,
    UNIQUE       = UNQ,
    SECTIONS     = sections,
    SECTION_ORDER = ordered_sections,
    problems     = problems
  )
}

KNOWN_TYPES <- c("MENU", "TEXT", "NUMERIC", "INSTRUMENT", "NOTE", "BOOLEAN", "IMAGE", "DATETIME")

# Mistakes that build_schema can still read but that would break data entry
# (errors), or that are probably typos (warnings). The schema editor refuses
# to save a schema with errors; at startup they are shown to the user.
schema_problems <- function(fields, blocks, repeated, TYPES, OPTS, CONDS, REQ_IF,
                            MINV, MAXV, PATTS, menu_problems = character()) {
  err <- character(); wrn <- character()
  for (f in repeated)
    err <- c(err, sprintf("%s is defined more than once. Each field needs its own name.", f))
  for (f in fields) {
    b <- blocks[[f]]
    if (grepl("[[:space:],\"=]", f))
      err <- c(err, sprintf("[%s]: a field name can't contain spaces, commas, quotes or '='.", f))
    if (f == "SCHEMAVERSION")
      err <- c(err, "SCHEMAVERSION is filled in by RStone, so it can't be a field name.")
    raw_type <- toupper(trimws(b[["TYPE"]] %||% "TEXT"))
    if (!raw_type %in% KNOWN_TYPES)
      wrn <- c(wrn, sprintf("%s: TYPE=%s isn't a known type, so it is asked as a text answer. Known types: %s.",
                            f, b[["TYPE"]], paste(setdiff(KNOWN_TYPES, "INSTRUMENT"), collapse = ", ")))
    if (identical(TYPES[[f]], "MENU") && !length(OPTS[[f]]) && is.null(b[["MENU_FILE"]]))
      err <- c(err, sprintf("%s is a MENU with no options. Add MENU= or MENU_FILE=.", f))
    for (k in c("MIN", "MAX")) if (!is.null(b[[k]]) && is.na(suppressWarnings(as.numeric(b[[k]]))))
      err <- c(err, sprintf("%s: %s=%s isn't a number.", f, k, b[[k]]))
    mn <- MINV[[f]]; mx <- MAXV[[f]]
    if (!is.null(mn) && !is.null(mx) && !is.na(mn) && !is.na(mx) && mn > mx)
      err <- c(err, sprintf("%s: MIN (%s) is larger than MAX (%s).", f, mn, mx))
    if (!is.null(PATTS[[f]])) {
      ok <- tryCatch({ grepl(PATTS[[f]], "", perl = TRUE); TRUE }, error = function(e) FALSE,
                     warning = function(w) FALSE)
      if (!ok) err <- c(err, sprintf("%s: PATTERN=%s isn't a valid regular expression.", f, PATTS[[f]]))
    }
    if (!is.null(b[["PATTERN_MESSAGE"]]) && is.null(PATTS[[f]]))
      err <- c(err, sprintf("%s: PATTERN_MESSAGE= is the message for a PATTERN=, and there's no PATTERN= here.", f))
    cnames <- grep("^CONDITION", names(b), value = TRUE)
    rules <- c(stats::setNames(lapply(cnames, function(cn) parse_condition(b[[cn]])), cnames),
               if (!is.null(b[["REQUIRED_IF"]])) list(REQUIRED_IF = REQ_IF[[f]]))
    for (key in names(rules)) {
      cnd <- rules[[key]]
      if (is.null(cnd)) {
        err <- c(err, sprintf("%s: %s=%s should be a field name then its values, e.g. BLANK Flake,Blade.",
                              f, key, b[[key]])); next
      }
      if (!cnd$f %in% fields) {
        err <- c(err, sprintf("%s: %s refers to %s, which isn't a field in this schema.", f, key, cnd$f)); next
      }
      if (cnd$f == f)
        err <- c(err, sprintf("%s: %s refers to the field itself.", f, key))
      opts <- OPTS[[cnd$f]]
      if (identical(TYPES[[cnd$f]], "MENU") && length(opts)) {
        bad <- setdiff(cnd$v, opts)
        if (length(bad))
          wrn <- c(wrn, sprintf("%s: %s uses %s, which %s not an option of %s (options are codes: %s).",
                                f, key, paste(bad, collapse = ", "),
                                if (length(bad) == 1) "is" else "are", cnd$f,
                                paste(utils::head(opts, 12), collapse = ", ")))
      }
    }
  }
  list(errors = c(err, menu_problems), warnings = wrn)
}

# build_schema plus a refusal if the schema has errors. Used before anything
# is saved from the schema editor or loaded from Settings.
# Everything the app reads from a question's block, in a form that can be
# compared: two blocks that mean the same give identical definitions, however
# they are written (CARRY=False or nothing, condition answers in any order).
field_definition <- function(sch, field) {
  keys <- Filter(function(k) { x <- sch[[k]]; !is.null(names(x)) && field %in% names(x) }, names(sch))
  d <- lapply(stats::setNames(keys, keys), function(k) sch[[k]][[field]])
  if (!is.null(d$CONDS)) d$CONDS <- lapply(d$CONDS, function(cn) { cn$v <- sort(as.character(cn$v)); cn })
  d
}

# Writes text with the file's own line endings (CRLF or LF), so a save from the
# app doesn't change every line of a file made on another system. A new file
# gets the usual endings of this computer.
write_text_keep_eol <- function(text, path) {
  eol <- if (.Platform$OS.type == "windows") "\r\n" else "\n"
  if (file.exists(path) && isTRUE(file.size(path) > 0)) {
    r <- readBin(path, "raw", n = min(file.size(path), 65536))
    eol <- if (any(r == as.raw(13))) "\r\n" else "\n"
  }
  text <- paste(text, collapse = "\n")
  lines <- strsplit(text, "\r?\n")[[1]]   # writeLines ends every line, the last one too
  con <- file(path, open = "wb"); on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = eol, useBytes = TRUE)
  invisible(path)
}

check_schema <- function(text_or_path, schema_dir = "schemas") {
  sch <- build_schema(text_or_path, schema_dir)
  e <- sch$problems$errors
  if (length(e))
    stop(paste0(if (length(e) == 1) "1 problem" else paste(length(e), "problems"),
                " in the schema:\n- ", paste(e, collapse = "\n- ")), call. = FALSE)
  sch
}

schema_warning_text <- function(sch) {
  w <- sch$problems$warnings
  if (!length(w)) return("")
  paste0("\n\nPlease check (", length(w), "):\n- ", paste(w, collapse = "\n- "))
}

# ===== figures shown with a question (FIGURE=, FIGURE_CAPTION=) =====

FIGURE_TYPES <- c(png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg", gif = "image/gif",
                  svg = "image/svg+xml", webp = "image/webp")

# The figure file of a field, resolved like a menu file (relative to the schema
# folder), or NULL if the field has none or the file is missing.
figure_file <- function(sch, field) {
  fg <- sch$FIGURES[[field]]
  if (is.null(fg)) return(NULL)
  resolve_menu_path(fg$path, sch$schema_dir %||% "schemas")
}

figure_data_uri <- function(path) {
  ext <- tolower(tools::file_ext(path))
  mime <- FIGURE_TYPES[[ext]] %||% "application/octet-stream"
  paste0("data:", mime, ";base64,", base64enc::base64encode(path))
}

# Where the browser loads the figure from: the schema folder is served as
# "rstone-schemas", with the file's time as a version so a replaced figure
# isn't taken from the cache. A file outside that folder is sent inline.
figure_src <- function(sch, field, served_dir = "schemas") {
  p <- figure_file(sch, field)
  if (is.null(p)) return(NULL)
  root <- normalizePath(served_dir, winslash = "/", mustWork = FALSE)
  full <- normalizePath(p, winslash = "/", mustWork = FALSE)
  if (startsWith(full, paste0(root, "/"))) {
    rel <- substring(full, nchar(root) + 2)
    parts <- vapply(strsplit(rel, "/", fixed = TRUE)[[1]], utils::URLencode, "", reserved = TRUE)
    sprintf("rstone-schemas/%s?v=%s", paste(parts, collapse = "/"),
            format(as.numeric(file.mtime(full)), scientific = FALSE))
  } else figure_data_uri(p)
}

# Copy an uploaded image into <schema_dir>/figures/<FIELD>.<ext>; returns the
# path to write in FIGURE= (relative to the schema folder).
save_figure_file <- function(field, upload_path, original_name, schema_dir = "schemas") {
  ext <- tolower(tools::file_ext(original_name))
  if (!ext %in% names(FIGURE_TYPES))
    stop("A figure must be a PNG, JPG, GIF, SVG or WebP image.")
  d <- file.path(schema_dir, "figures")
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
  rel <- file.path("figures", paste0(toupper(field), ".", ext))
  if (!file.copy(upload_path, file.path(schema_dir, rel), overwrite = TRUE))
    stop("Could not save the figure in ", d, ".")
  rel
}

# ===== condition eval =====

eval_conds <- function(conds, vals) {
  if (!length(conds)) return(TRUE)
  n <- length(conds)
  res <- logical(n)
  for (i in seq_len(n)) {
    cl <- conds[[i]]
    v  <- vals[[cl$f]]
    if (is_empty_val(v)) { res[i] <- FALSE; next }
    v1 <- v[1]
    m <- as.character(v1) %in% as.character(cl$v)
    res[i] <- if (isTRUE(cl$not)) !m else m
  }
  grps <- list(); cur <- res[1]
  if (n > 1) {
    for (i in seq_len(n - 1)) {
      if (isTRUE(conds[[i]]$or)) cur <- cur | res[i + 1]
      else { grps <- c(grps, list(cur)); cur <- res[i + 1] }
    }
  }
  grps <- c(grps, list(cur))
  isTRUE(Reduce("&", grps))
}

# ===== validation =====

validate_value <- function(field, value, schema) {
  # returns NULL if OK, else error string
  if (is_empty_val(value)) return(NULL)
  type_ <- toupper(schema$TYPES[[field]] %||% "TEXT")
  v <- as.character(value[1])

  if (type_ %in% c("NUMERIC","INSTRUMENT")) {
    n <- suppressWarnings(as.numeric(v))
    if (is.na(n)) return(sprintf("Not a number: '%s'", v))
    if (!is.null(schema$MIN[[field]]) && !is.na(schema$MIN[[field]]) && n < schema$MIN[[field]])
      return(sprintf("Below minimum (%s)", schema$MIN[[field]]))
    if (!is.null(schema$MAX[[field]]) && !is.na(schema$MAX[[field]]) && n > schema$MAX[[field]])
      return(sprintf("Above maximum (%s)", schema$MAX[[field]]))
  }
  if (type_ == "MENU") {
    opts <- schema$OPTS[[field]] %||% character()
    if (length(opts) && !(v %in% opts))
      return(sprintf("Not a valid option: '%s'", v))
  }
  if (!is.null(schema$PATTERN[[field]])) {
    if (!grepl(schema$PATTERN[[field]], v, perl = TRUE))
      return(schema$PATTERN_MESSAGE[[field]] %||%
             sprintf("Doesn't match pattern: %s", schema$PATTERN[[field]]))
  }
  NULL
}

# Conditional required: REQUIRED_IF condition met -> required
field_is_required <- function(field, entries, schema) {
  if (field %in% schema$REQUIRED) return(TRUE)
  cond <- schema$REQUIRED_IF[[field]]
  if (is.null(cond)) return(FALSE)
  eval_conds(list(cond), entries)
}

# ===== data I/O with atomic write + backups + lock =====
#
# How saving works
# ----------------
# Every change (add, edit, delete, mass-edit) goes through modify_data_file():
#   1. take the lock on the CSV,
#   2. RE-READ the file from disk (never trust this session's in-memory copy -
#      another browser tab, another RStone window or a colleague on a shared
#      drive may have saved since),
#   3. apply just that one change to the fresh copy,
#   4. back up, write atomically, verify, release the lock.
# If the file can't be read or written, NOTHING is changed and the caller gets
# ok = FALSE with a message to show the user.

LOCK_FILE_SUFFIX <- ".lock"
BACKUP_DIR       <- "backups"
MAX_BACKUPS      <- 50          # rolling backups (one per save)
DAILY_BACKUP_DIR <- file.path(BACKUP_DIR, "daily")   # one per day, never pruned

acquire_lock <- function(path) {
  lf <- paste0(path, LOCK_FILE_SUFFIX)
  if (file.exists(lf)) {
    mtime <- file.mtime(lf)
    if (!is.na(mtime) && difftime(Sys.time(), mtime, units = "secs") < 600) {
      return(list(ok = FALSE,
                  msg = sprintf("Locked by another process (lockfile %s, %s old). Delete it manually if you're sure no one else is editing.",
                                lf, format(round(difftime(Sys.time(), mtime, units = "secs"))))))
    }
  }
  tryCatch({
    writeLines(as.character(Sys.getpid()), lf)
    list(ok = TRUE, file = lf)
  }, error = function(e) list(ok = FALSE, msg = paste("Could not lock:", e$message)))
}

release_lock <- function(path) {
  lf <- paste0(path, LOCK_FILE_SUFFIX)
  if (file.exists(lf)) try(file.remove(lf), silent = TRUE)
}

rotate_backups <- function(path) {
  if (!file.exists(path)) return(invisible())
  if (!dir.exists(BACKUP_DIR)) dir.create(BACKUP_DIR, recursive = TRUE)
  base <- basename(path)
  # Millisecond timestamp so two saves in the same second don't share a name.
  ts <- gsub(".", "", format(Sys.time(), "%Y%m%d_%H%M%OS3"), fixed = TRUE)
  dest <- file.path(BACKUP_DIR, sprintf("%s.%s.bak", base, ts))
  tryCatch(file.copy(path, dest, overwrite = TRUE), error = function(e) NULL)

  # Daily snapshot: the file as it was before the first change of each day.
  # These are never pruned, so you can always get back to "how it was this
  # morning" even after many saves.
  tryCatch({
    if (!dir.exists(DAILY_BACKUP_DIR)) dir.create(DAILY_BACKUP_DIR, recursive = TRUE)
    daily <- file.path(DAILY_BACKUP_DIR,
                       sprintf("%s.%s.bak", base, format(Sys.Date(), "%Y%m%d")))
    if (!file.exists(daily)) file.copy(path, daily)
  }, error = function(e) NULL)

  # prune old rolling backups for this file
  bks <- list.files(BACKUP_DIR, full.names = TRUE)
  bks <- bks[startsWith(basename(bks), paste0(base, ".")) & endsWith(bks, ".bak")]
  if (length(bks) > MAX_BACKUPS) {
    bks <- bks[order(file.mtime(bks), bks)]
    file.remove(head(bks, length(bks) - MAX_BACKUPS))
  }
}

# Read the data CSV exactly as stored. Throws an error if the file exists but
# can't be read - callers that are about to WRITE must never mistake an
# unreadable file for an empty one.
#   - every column is read as text;
#   - only truly empty cells become NA, so a typed value "NA" (e.g. "not
#     applicable") survives a save/reload round trip;
#   - column names are matched to the schema case-insensitively (a header
#     edited to "RawMaterial" still maps to field RAWMATERIAL);
#   - columns that aren't in the schema are KEPT (after the schema columns),
#     so deleting a field from the schema never deletes its data.
# Damage that read_csv doesn't report: NUL bytes, an unterminated quote (the
# rest of the file would vanish into one cell or be dropped), and text that
# isn't UTF-8 (a CSV re-saved from Excel in its default Windows encoding).
check_data_bytes <- function(path) {
  n <- file.info(path)$size
  if (is.na(n) || n == 0) return(invisible(TRUE))
  raw <- readBin(path, "raw", n)
  if (any(raw == as.raw(0)))
    stop("it contains binary (NUL) characters, so it is damaged. Restore the last good copy from the backups folder",
         call. = FALSE)
  if (sum(raw == as.raw(0x22)) %% 2 == 1)
    stop(paste0("it has a quote mark (\") that is never closed, so some lines can't be read. ",
                "Fix it in a text editor, or restore the last good copy from the backups folder"), call. = FALSE)
  if (!validUTF8(rawToChar(raw)))
    stop(paste0("it isn't saved as UTF-8 text (this happens when a CSV is saved from Excel as plain 'CSV'). ",
                "Restore the last good copy from the backups folder, or save it again as 'CSV UTF-8'"), call. = FALSE)
  invisible(TRUE)
}

read_data_file <- function(path, cols) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) {
    df <- as.data.frame(matrix(NA_character_, 0, length(cols)),
                        stringsAsFactors = FALSE)
    names(df) <- cols
    return(tibble::as_tibble(df))
  }
  check_data_bytes(path)
  df <- suppressWarnings(readr::read_csv(path,
                        col_types = readr::cols(.default = readr::col_character()),
                        na = "", trim_ws = FALSE,
                        show_col_types = FALSE, progress = FALSE))
  # A file RStone wrote always reads cleanly. Anything else (a line with the
  # wrong number of columns, an embedded NUL) means it was damaged or edited
  # by hand. Refuse it: every save re-reads the file this way, so nothing is
  # ever written over a file that can't be read exactly.
  probs <- readr::problems(df)
  if (nrow(probs)) {
    p1 <- probs[1, ]
    what <- if (nzchar(p1$expected)) sprintf("expected %s, found %s", p1$expected, p1$actual) else p1$actual
    stop(sprintf(paste0("line %d can't be read (%s)%s. Fix or remove that line in a text editor, ",
                        "or restore the last good copy from the backups folder"),
                 p1$row, what,
                 if (nrow(probs) > 1) sprintf(", and %d more problem%s after it", nrow(probs) - 1,
                                              if (nrow(probs) > 2) "s" else "") else ""),
         call. = FALSE)
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)

  # case-insensitive header match
  nms <- names(df)
  for (c in cols) {
    if (c %in% nms) next
    hit <- which(toupper(nms) == toupper(c))
    if (length(hit)) nms[hit[1]] <- c
  }
  names(df) <- nms
  for (c in cols) if (!c %in% names(df)) df[[c]] <- rep(NA_character_, nrow(df))
  extra <- setdiff(names(df), cols)
  tibble::as_tibble(df[, c(cols, extra), drop = FALSE], .name_repair = "minimal")
}

# Lenient loader used for display. Never throws: on a read error it logs, and
# returns an empty frame with attr(, "load_error") set so the UI can warn.
load_data_for <- function(path, cols) {
  tryCatch(read_data_file(path, cols), error = function(e) {
    log_error(sprintf("read_csv failed for %s: %s", path, conditionMessage(e)))
    df <- read_data_file(NULL, cols)
    attr(df, "load_error") <- conditionMessage(e)
    df
  })
}

# Write a CSV via a temp file, check the temp file reads back with the right
# number of rows, then swap it into place. Throws if anything fails - in
# particular when the target can't be replaced (on Windows: the CSV is open
# in Excel), instead of reporting success.
atomic_write_csv <- function(df, path) {
  if (dir.exists(path)) stop(sprintf("'%s' is a folder, not a file", path))
  tmp <- paste0(path, ".tmp.", Sys.getpid())
  on.exit(if (file.exists(tmp)) try(file.remove(tmp), silent = TRUE), add = TRUE)
  readr::write_csv(df, tmp, na = "")
  back <- readr::read_csv(tmp, col_types = readr::cols(.default = readr::col_character()),
                          na = "", show_col_types = FALSE, progress = FALSE)
  if (nrow(back) != nrow(df))
    stop(sprintf("verification failed: wrote %d rows but read back %d", nrow(df), nrow(back)))
  ok <- suppressWarnings(file.rename(tmp, path))
  if (!isTRUE(ok)) {
    ok <- suppressWarnings(file.copy(tmp, path, overwrite = TRUE))
    if (!isTRUE(ok))
      stop(sprintf(paste0("could not replace '%s'. Is it open in another program ",
                          "(e.g. Excel)? Close it and try again."), path))
  }
  invisible(TRUE)
}

json_path_for <- function(path) {
  jp <- sub("\\.csv$", ".json", path, ignore.case = TRUE)
  if (identical(jp, path)) jp <- paste0(path, ".json")
  jp
}

# Back up + write CSV (+ parallel JSON). Assumes the caller holds the lock.
# Returns list(ok, json_ok, msg). ok refers to the CSV, which is the master
# copy; a JSON failure is logged and reported but doesn't undo the CSV.
write_data_file <- function(df, path) {
  d <- dirname(path)
  if (d != "" && !dir.exists(d)) dir.create(d, recursive = TRUE)
  rotate_backups(path)
  csv_err <- tryCatch({ atomic_write_csv(df, path); NULL },
                      error = function(e) conditionMessage(e))
  if (!is.null(csv_err)) {
    log_error(sprintf("CSV write failed: %s", csv_err))
    return(list(ok = FALSE, json_ok = FALSE,
                msg = paste("Could not save the data file:", csv_err)))
  }
  json_path <- json_path_for(path)
  json_err <- tryCatch({
    tmp <- paste0(json_path, ".tmp.", Sys.getpid())
    on.exit(if (file.exists(tmp)) try(file.remove(tmp), silent = TRUE), add = TRUE)
    jsonlite::write_json(df, tmp, pretty = TRUE, na = "null", dataframe = "rows")
    if (!isTRUE(suppressWarnings(file.rename(tmp, json_path))) &&
        !isTRUE(suppressWarnings(file.copy(tmp, json_path, overwrite = TRUE))))
      stop("could not replace ", json_path)
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(json_err)) log_error(sprintf("JSON write failed: %s", json_err))
  log_info(sprintf("Saved %d records to %s", nrow(df), path))
  list(ok = TRUE, json_ok = is.null(json_err),
       msg = if (is.null(json_err)) "" else
         paste("Data saved, but the JSON copy could not be updated:", json_err))
}

# Whole-frame save (kept for scripts/tests). The app itself uses
# modify_data_file(), which can't overwrite other people's changes.
save_data_to <- function(df, path) {
  if (is.null(path) || !nzchar(path)) return(invisible(FALSE))
  d <- dirname(path); if (d != "" && !dir.exists(d)) dir.create(d, recursive = TRUE)
  lk <- acquire_lock(path)
  if (!lk$ok) { log_warn(lk$msg); warning(lk$msg); return(invisible(FALSE)) }
  on.exit(release_lock(path), add = TRUE)
  res <- write_data_file(df, path)
  if (!res$ok) warning(res$msg)
  invisible(isTRUE(res$ok) && isTRUE(res$json_ok))
}

# The one safe way to change the data file. `change` is a function that takes
# the CURRENT contents of the file (freshly read under the lock) and returns
# the new data frame - or calls stop("message for the user") to refuse, in
# which case nothing is written.
# Returns list(ok, data, msg, json_ok). On success `data` is what's now on
# disk; on failure `data` is the latest readable copy (or NULL).
modify_data_file <- function(path, cols, change) {
  if (is.null(path) || !nzchar(path))
    return(list(ok = FALSE, data = NULL,
                msg = "No data file is set (Settings > Database file)."))
  d <- dirname(path); if (d != "" && !dir.exists(d)) dir.create(d, recursive = TRUE)

  lk <- acquire_lock(path)
  if (!lk$ok) { log_warn(lk$msg); return(list(ok = FALSE, data = NULL, msg = lk$msg)) }
  on.exit(release_lock(path), add = TRUE)

  current <- tryCatch(read_data_file(path, cols), error = function(e) e)
  if (inherits(current, "error")) {
    msg <- paste("Could not read the data file, so nothing was changed:",
                 conditionMessage(current))
    log_error(msg)
    return(list(ok = FALSE, data = NULL, msg = msg))
  }

  new_df <- tryCatch(change(current), error = function(e) e)
  if (inherits(new_df, "error"))
    return(list(ok = FALSE, data = current, msg = conditionMessage(new_df)))

  w <- write_data_file(new_df, path)
  if (!w$ok) return(list(ok = FALSE, data = current, msg = w$msg))
  list(ok = TRUE, data = new_df, msg = w$msg, json_ok = w$json_ok)
}

# ===== record operations (pure functions used inside modify_data_file) =====

.blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

# Add any missing columns (as NA) so rbind / assignment line up.
align_columns <- function(df, cols) {
  for (c in cols) if (!c %in% names(df)) df[[c]] <- rep(NA_character_, nrow(df))
  df
}

# Find the row in `df` that is the record `rec` (a 1-row data frame or list).
# Matches on the ID field; if several rows share that ID (or the ID is blank),
# picks the row whose contents are identical to `rec`. Returns NA if the
# record can't be identified unambiguously.
find_record_row <- function(df, rec, id_field) {
  if (is.null(df) || !nrow(df) || !id_field %in% names(df)) return(NA_integer_)
  key  <- rec[[id_field]][1]
  ids  <- as.character(df[[id_field]])
  cand <- if (.blank(key)) which(.blank(ids)) else
            which(!is.na(ids) & ids == as.character(key))
  if (length(cand) == 1 && !.blank(key)) return(cand)
  if (!length(cand)) return(NA_integer_)
  cmp <- intersect(names(rec), names(df))
  same <- vapply(cand, function(i) {
    all(vapply(cmp, function(cl) {
      a <- df[[cl]][i]; b <- rec[[cl]][1]
      (.blank(a) && .blank(b)) ||
        (!.blank(a) && !.blank(b) && identical(as.character(a), as.character(b)))
    }, logical(1)))
  }, logical(1))
  if (any(same)) cand[which(same)[1]] else NA_integer_
}

op_add_record <- function(df, new_row, id_field) {
  new_row <- as.data.frame(new_row, stringsAsFactors = FALSE, check.names = FALSE)
  id_val <- new_row[[id_field]][1]
  if (!.blank(id_val) && id_field %in% names(df) &&
      any(!is.na(df[[id_field]]) & as.character(df[[id_field]]) == as.character(id_val)))
    stop(sprintf("ID '%s' already exists. Change it to a unique value.", id_val),
         call. = FALSE)
  df      <- align_columns(df, names(new_row))
  new_row <- align_columns(new_row, names(df))
  dplyr::bind_rows(df, new_row[, names(df), drop = FALSE])
}

# Update record `orig` with `new_vals` (named list field -> value).
op_update_record <- function(df, orig, new_vals, id_field) {
  i <- find_record_row(df, orig, id_field)
  if (is.na(i))
    stop(sprintf(paste0("Record '%s' is no longer in the data file (it may have ",
                        "been deleted or changed in another window). Nothing was saved."),
                 as.character(orig[[id_field]][1])), call. = FALSE)
  new_id <- new_vals[[id_field]]
  if (!is.null(new_id) && !.blank(new_id)) {
    others <- setdiff(seq_len(nrow(df)), i)
    if (any(!is.na(df[[id_field]][others]) &
            as.character(df[[id_field]][others]) == as.character(new_id)))
      stop(sprintf("ID '%s' is already used by another record. Pick a different value.",
                   new_id), call. = FALSE)
  }
  df <- align_columns(df, names(new_vals))
  for (f in names(new_vals)) {
    v <- new_vals[[f]]
    df[[f]][i] <- if (is.null(v) || .blank(v)) NA_character_ else as.character(v[1])
  }
  df
}

op_delete_record <- function(df, rec, id_field) {
  i <- find_record_row(df, rec, id_field)
  if (is.na(i))
    stop(sprintf(paste0("Record '%s' is no longer in the data file (it may already ",
                        "have been deleted or changed in another window)."),
                 as.character(rec[[id_field]][1])), call. = FALSE)
  df[-i, , drop = FALSE]
}

# Set `field` to `value` for every record whose ID is in `ids`.
op_mass_update <- function(df, ids, field, value, id_field) {
  ids <- as.character(ids[!.blank(ids)])
  hit <- which(!is.na(df[[id_field]]) & as.character(df[[id_field]]) %in% ids)
  df <- align_columns(df, field)
  df[[field]][hit] <- if (.blank(value)) NA_character_ else as.character(value)
  attr(df, "n_changed") <- length(hit)
  df
}

# Cheap signature of the file on disk, used to notice changes made elsewhere.
data_file_signature <- function(path) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) return("")
  fi <- file.info(path)
  paste(as.numeric(fi$mtime), fi$size)
}

# ===== config =====

load_config <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE),
           error = function(e) { log_warn(paste("Bad config:", e$message)); NULL })
}
save_config <- function(cfg, path) {
  tryCatch(jsonlite::write_json(cfg, path, pretty = TRUE, auto_unbox = TRUE),
           error = function(e) NULL)
}

# ===== id auto-increment =====

next_id <- function(last_id) {
  if (is_empty_val(last_id)) return("")
  s <- as.character(last_id[1])
  m <- regmatches(s, regexpr("[0-9]+$", s))
  if (!length(m)) return("")
  # sprintf("%0*.0f") keeps zero-padding and never switches to scientific
  # notation (formatC() turned "X-12345" into "X-1.235e+04").
  paste0(sub("[0-9]+$", "", s), sprintf("%0*.0f", nchar(m), as.numeric(m) + 1))
}

# ===== schema-folder listing =====

list_schemas <- function(dir_path) {
  fs <- list.files(dir_path, pattern = "\\.(cfg|CFG|txt|ini)$",
                   full.names = TRUE)
  if (!length(fs)) return(character(0))
  labels <- basename(fs)
  ord <- order(labels)
  setNames(fs[ord], labels[ord])
}

# ===== CFG block builder for in-app Add Field =====

build_field_block <- function(name, type_, prompt, options = NULL,
                              required = FALSE, carry = FALSE,
                              min_val = NULL, max_val = NULL, pattern = NULL,
                              pattern_message = NULL,
                              conditions = list(), help = NULL, menu_file = NULL,
                              extra_lines = character(0), checks = character(0),
                              figure = NULL, figure_caption = NULL) {
  if (!nzchar(name)) stop("give the field a name.")
  if (grepl("[\\s,\"=;\\[\\]]", name, perl = TRUE))
    stop("a field name can't contain spaces or punctuation such as , ; = [ ]. Use EDGE_ANGLE or EdgeAngle, for example.")
  if (!nzchar(prompt)) prompt <- name
  # In a CFG file ';' starts a comment, so it would cut the line short.
  no_semicolon <- function(x) gsub("\\s*;\\s*", ", ", x)
  prompt <- no_semicolon(prompt)
  if (is.null(menu_file) || !nzchar(menu_file)) {
    bad <- grep(";", options, fixed = TRUE, value = TRUE)
    if (length(bad))
      stop(sprintf(paste0("The option '%s' contains a semicolon. A CFG file reads ';' as the start ",
                          "of a comment, so use a comma, a dash or a slash instead."), bad[1]))
  }

  block <- c(sprintf("[%s]", toupper(name)),
             sprintf("TYPE=%s", type_),
             sprintf("PROMPT=%s", prompt))
  if (isTRUE(required)) block <- c(block, "REQUIRED=True")
  if (isTRUE(carry))    block <- c(block, "CARRY=True")
  if (!is.null(help) && nzchar(trimws(help)))
    block <- c(block, sprintf("HELP=%s", no_semicolon(gsub("\\s*[\r\n]+\\s*", " ", trimws(help)))))
  if (!is.null(figure) && nzchar(trimws(figure))) {
    block <- c(block, sprintf("FIGURE=%s", trimws(figure)))
    if (!is.null(figure_caption) && nzchar(trimws(figure_caption)))
      block <- c(block, sprintf("FIGURE_CAPTION=%s",
                                no_semicolon(gsub("\\s*[\r\n]+\\s*", " ", trimws(figure_caption)))))
  }
  if (toupper(type_) == "MENU") {
    if (!is.null(menu_file) && nzchar(menu_file)) {
      block <- c(block, sprintf("MENU_FILE=%s", menu_file))
    } else {
      if (!length(options) || !nzchar(paste(options, collapse = "")))
        stop("MENU fields need at least one option.")
      block <- c(block, sprintf("MENU=%s", format_menu_value(options)))
    }
  }
  if (!is.null(min_val) && nzchar(as.character(min_val)))
    block <- c(block, sprintf("MIN=%s", min_val))
  if (!is.null(max_val) && nzchar(as.character(max_val)))
    block <- c(block, sprintf("MAX=%s", max_val))
  if (!is.null(pattern) && nzchar(pattern)) {
    block <- c(block, sprintf("PATTERN=%s", pattern))
    if (!is.null(pattern_message) && nzchar(trimws(pattern_message)))
      block <- c(block, sprintf("PATTERN_MESSAGE=%s",
                                no_semicolon(gsub("\\s*[\r\n]+\\s*", " ", trimws(pattern_message)))))
  }
  if (length(conditions)) {
    for (i in seq_along(conditions)) {
      cn <- conditions[[i]]
      if (!nzchar(cn$field) || !length(cn$values) || !nzchar(paste(cn$values, collapse = "")))
        next
      not_token <- if (isTRUE(cn$not)) " NOT" else ""
      op_token  <- if (i < length(conditions) && nzchar(cn$op) && toupper(cn$op) != "AND")
                     paste0(" ", toupper(cn$op)) else ""
      block <- c(block,
                 sprintf("CONDITION%d=%s%s %s%s",
                         i, cn$field, not_token,
                         paste(cn$values, collapse = ","),
                         op_token))
    }
  }
  checks <- trimws(checks[nzchar(trimws(checks))])
  for (i in seq_along(checks)) {
    parse_check(checks[i], toupper(name))        # stops with a clear message if malformed
    block <- c(block, sprintf("CHECK%d=%s", i, gsub(";", ",", checks[i])))
  }
  block <- c(block, extra_lines[nzchar(trimws(extra_lines))])
  paste(block, collapse = "\n")
}

# Lines of an existing block that the field editor doesn't manage (e.g.
# REQUIRED_IF=, UNIQUE=, comments), so editing a field never drops them.
unmanaged_block_lines <- function(block_text) {
  if (is.null(block_text)) return(character(0))
  lines <- strsplit(block_text, "\n", fixed = TRUE)[[1]][-1]
  managed <- c("TYPE", "PROMPT", "MENU", "MENU_FILE", "REQUIRED", "CARRY", "MIN", "MAX",
               "PATTERN", "PATTERN_MESSAGE", "HELP", "FIGURE", "FIGURE_CAPTION")
  # CHECKn lines are managed by the editor's "Soft checks" box
  keep <- vapply(lines, function(l) {
    t <- trimws(l)
    if (!nzchar(t)) return(FALSE)
    if (!grepl("=", t, fixed = TRUE)) return(TRUE)       # comments etc.
    key <- toupper(trimws(sub("=.*$", "", t)))
    !(key %in% managed) && !grepl("^CONDITION[0-9]*$", key) && !grepl("^CHECK[0-9]*$", key)
  }, logical(1))
  unname(lines[keep])
}

# ===== schema reorder / delete (rewrite the CFG text) =====

extract_blocks_text <- function(cfg_text) {
  # Splits a CFG into: header (text before the first block), the blocks (one
  # chunk of text each, with any comments after them), the section each block
  # belongs to, and the text of each section marker ([*Name*] plus comments).
  # Comment lines directly above a header (no blank line between) belong to
  # that header (lead), and the blank lines above each chunk are kept (gaps),
  # so writing the file back changes only what was edited.
  lines <- strsplit(cfg_text, "\n", fixed = TRUE)[[1]]
  bare  <- trimws(sub(";.*$", "", lines))
  blank <- !nzchar(trimws(lines))
  idx_block <- grep("^\\[.+\\]$", bare)
  empty <- list(header = sub("\\s+$", "", cfg_text), blocks = character(), names = character(),
                sections = character(), markers = list(), lead = character(), gaps = integer(),
                marker_lead = list(), marker_gaps = list())
  if (!length(idx_block)) return(empty)
  first <- vapply(seq_along(idx_block), function(k) {
    j <- idx_block[k] - 1; lo <- if (k == 1) idx_block[1] else idx_block[k - 1] + 1
    while (j >= lo && grepl("^\\s*;", lines[j])) j <- j - 1
    j + 1
  }, numeric(1))
  gap_above <- function(i) { j <- i - 1; n <- 0L; while (j >= 1 && blank[j]) { n <- n + 1L; j <- j - 1 }; n }
  header <- sub("\\s+$", "", paste(lines[seq_len(first[1] - 1)], collapse = "\n"))
  ends <- c(first[-1] - 1, length(lines))
  blocks <- character(); nms <- character(); secs <- character(); markers <- list()
  lead <- character(); gaps <- integer(); marker_lead <- list(); marker_gaps <- list()
  cur <- ""
  for (i in seq_along(idx_block)) {
    ld <- if (first[i] < idx_block[i]) paste(lines[first[i]:(idx_block[i] - 1)], collapse = "\n") else ""
    chunk <- sub("\\s+$", "", paste(lines[idx_block[i]:ends[i]], collapse = "\n"))
    g <- if (i == 1 && !nzchar(header)) 1L else gap_above(first[i])
    h <- bare[idx_block[i]]
    if (grepl("^\\[\\*.+\\*\\]$", h)) {
      cur <- trimws(sub("^\\[\\*(.+)\\*\\]$", "\\1", h))
      if (is.null(markers[[cur]])) { markers[[cur]] <- chunk; marker_lead[[cur]] <- ld; marker_gaps[[cur]] <- g }
      next
    }
    blocks <- c(blocks, chunk); lead <- c(lead, ld); gaps <- c(gaps, g)
    nms    <- c(nms, toupper(sub("^\\[(.+)\\]$", "\\1", h)))
    secs   <- c(secs, cur)
  }
  list(header = header, blocks = blocks, names = nms, sections = secs, markers = markers,
       lead = lead, gaps = gaps, marker_lead = marker_lead, marker_gaps = marker_gaps)
}

# Put a CFG back together from extract_blocks_text(), with the blocks in the
# given order. Each field stays in its own section: a section marker is
# written wherever the section changes (so editing, reordering or deleting
# fields in the app never loses the sections).
assemble_cfg <- function(ex, order = seq_along(ex$blocks)) {
  parts <- character(); gaps <- integer()
  add <- function(txt, ld, g) {
    parts <<- c(parts, if (!is.null(ld) && nzchar(ld)) paste(ld, txt, sep = "\n") else txt)
    gaps  <<- c(gaps, if (is.null(g) || is.na(g)) 1L else g)
  }
  if (nzchar(ex$header)) add(ex$header, "", 0L)
  is_meta <- toupper(ex$names) %in% META_BLOCK_NAMES
  cur <- ""; written <- character()
  for (i in order) {
    if (!is_meta[i]) {
      s <- ex$sections[i]
      if (nzchar(s) && !identical(s, cur)) {
        if (s %in% written || is.null(ex$markers[[s]])) add(sprintf("[*%s*]", s), "", 1L)
        else add(ex$markers[[s]], ex$marker_lead[[s]], ex$marker_gaps[[s]])
        written <- c(written, s)
      }
      cur <- s
    }
    add(ex$blocks[i], ex$lead[i], ex$gaps[i])
  }
  if (!length(parts)) return("\n")
  out <- parts[1]
  for (k in seq_along(parts)[-1]) out <- paste0(out, strrep("\n", gaps[k] + 1L), parts[k])
  paste0(out, "\n")
}

reorder_cfg <- function(cfg_text, ordered_field_names) {
  ex <- extract_blocks_text(cfg_text)
  meta <- which(toupper(ex$names) %in% META_BLOCK_NAMES)   # the metadata block stays first
  others <- setdiff(seq_along(ex$names), meta)
  wanted <- match(intersect(toupper(ordered_field_names), ex$names[others]), ex$names)
  assemble_cfg(ex, c(meta, wanted, setdiff(others, wanted)))
}

# Move a field to a new place. `to` is "^Section" (the start of that section),
# a field name (right after it) or "$" (the end). The field joins the section
# of its new place, so a section is never split in two.
move_cfg_field <- function(cfg_text, field_name, to) {
  ex <- extract_blocks_text(cfg_text)
  i <- which(ex$names == toupper(field_name))[1]
  if (is.na(i)) stop("Field not found in schema: ", field_name)
  is_meta <- toupper(ex$names) %in% META_BLOCK_NAMES
  ord <- setdiff(seq_along(ex$names), i)
  fld <- ord[!is_meta[ord]]
  if (identical(to, "$") || !length(fld)) {
    pos <- length(ord); sec <- if (length(fld)) ex$sections[fld[length(fld)]] else ex$sections[i]
  } else if (startsWith(to, "^")) {
    sec <- substring(to, 2)
    first <- fld[ex$sections[fld] == sec][1]
    if (is.na(first)) { pos <- length(ord) } else pos <- match(first, ord) - 1L
  } else {
    j <- which(ex$names == toupper(to))[1]
    if (is.na(j)) stop("Field not found in schema: ", to)
    pos <- match(j, ord); sec <- ex$sections[j]
  }
  ex$sections[i] <- sec
  assemble_cfg(ex, append(ord, i, after = pos))
}

# One step up or down. At the edge of a section the field first moves into the
# neighbouring section (last of the one above, or first of the one below).
step_cfg_field <- function(cfg_text, field_name, direction = c("up", "down")) {
  direction <- match.arg(direction)
  ex <- extract_blocks_text(cfg_text)
  is_meta <- toupper(ex$names) %in% META_BLOCK_NAMES
  fld <- which(!is_meta)
  k <- match(which(ex$names == toupper(field_name))[1], fld)
  if (is.na(k)) stop("Field not found in schema: ", field_name)
  nb <- if (direction == "up") k - 1L else k + 1L
  if (nb < 1 || nb > length(fld)) return(cfg_text)
  i <- fld[k]; j <- fld[nb]
  ord <- seq_along(ex$names)
  if (!identical(ex$sections[i], ex$sections[j])) ex$sections[i] <- ex$sections[j]
  else ord[c(i, j)] <- ord[c(j, i)]
  assemble_cfg(ex, ord)
}

# Places a field can go, grouped by section, for "Place it" and "Move to".
field_positions <- function(sch, exclude = NULL) {
  secs <- if (length(sch$SECTION_ORDER)) sch$SECTION_ORDER else ""
  out <- list()
  for (s in secs) {
    fs <- sch$fields[vapply(sch$fields, function(f) identical(sch$SECTIONS[[f]] %||% "", s), logical(1))]
    fs <- setdiff(fs, exclude)
    lab <- vapply(fs, function(f) paste("After", prompt_label(sch$PROMPTS[[f]] %||% f)), "")
    group <- c(if (nzchar(s)) setNames(paste0("^", s), paste("At the start of", s)), setNames(fs, lab))
    out[[if (nzchar(s)) s else "Questions"]] <- as.list(group)
  }
  out[["End"]] <- list("At the end of the schema" = "$")
  out
}

# Fields grouped by section, for the field pickers.
fields_by_section <- function(sch, none = NULL) {
  secs <- if (length(sch$SECTION_ORDER)) sch$SECTION_ORDER else ""
  out <- if (!is.null(none)) list(setNames("", none)) else list()
  if (!is.null(none)) names(out) <- " "
  for (s in secs) {
    fs <- sch$fields[vapply(sch$fields, function(f) identical(sch$SECTIONS[[f]] %||% "", s), logical(1))]
    if (!length(fs)) next
    out[[if (nzchar(s)) s else "Questions"]] <-
      as.list(setNames(fs, vapply(fs, function(f) sprintf("%s (%s)", prompt_label(sch$PROMPTS[[f]] %||% f), f), "")))
  }
  out
}

delete_cfg_field <- function(cfg_text, field_name) {
  ex <- extract_blocks_text(cfg_text)
  keep <- toupper(ex$names) != toupper(field_name) | toupper(ex$names) %in% META_BLOCK_NAMES
  assemble_cfg(ex, which(keep))
}

# Replace an existing block in-place. new_block_text is the full text of the
# replacement block (as built by build_field_block).
replace_cfg_field <- function(cfg_text, field_name, new_block_text) {
  ex <- extract_blocks_text(cfg_text)
  idx <- which(toupper(ex$names) == toupper(field_name))
  if (!length(idx)) stop("Field not found in schema: ", field_name)
  ex$blocks[idx[1]] <- new_block_text
  assemble_cfg(ex)
}

get_cfg_field_block <- function(cfg_text, field_name) {
  ex <- extract_blocks_text(cfg_text)
  idx <- which(toupper(ex$names) == toupper(field_name))
  if (!length(idx)) return(NULL)
  ex$blocks[idx[1]]
}

# ===== citation =====
# How to cite RStone. The same text is in CITATION.cff, the README, the
# Export & Git tab, and every report, script, codebook and data package.
RSTONE_REPO <- "https://github.com/ArmandoFalcucci/RStone"
RSTONE_SITE <- "https://armandofalcucci.github.io/RStone/"

# "R 4.5.1 on Windows 11 x64": what to state when reporting a problem.
rstone_system <- function() {
  os <- tryCatch(utils::sessionInfo()$running, error = function(e) NULL)
  if (is.null(os) || !nzchar(os)) os <- paste(Sys.info()[["sysname"]], Sys.info()[["release"]])
  sprintf("R %s on %s", getRversion(), os)
}
# The form for reporting a problem on GitHub, with the versions filled in.
# The parameters are the ids of fields in .github/ISSUE_TEMPLATE/problem.yml.
rstone_problem_url <- function(version, system = rstone_system()) {
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  sprintf("%s/issues/new?template=problem.yml&rstone=%s&system=%s", RSTONE_REPO, enc(version), enc(system))
}
.rstone_version <- function(v = NULL) {
  if (!is.null(v) && length(v) && !is.na(v[1]) && nzchar(v[1])) return(v[1])
  if (exists("RSTONE_VERSION")) get("RSTONE_VERSION") else ""
}
# Zenodo archives every release with a DOI of its own, and one DOI stands for
# all versions (it always leads to the latest). A version that isn't listed
# here yet is cited with the all-versions DOI.
RSTONE_DOI_ALL      <- "10.5281/zenodo.25384280"
RSTONE_DOI_VERSIONS <- c("2.0" = "10.5281/zenodo.25384281", "2.1" = "10.5281/zenodo.25489131")
rstone_doi <- function(version = NULL) {
  d <- unname(RSTONE_DOI_VERSIONS[.rstone_version(version)])
  if (length(d) && !is.na(d)) d else RSTONE_DOI_ALL
}
rstone_citation <- function(version = NULL) {
  sprintf("Falcucci, A. (2026). RStone: a Shiny app for recording and analysing lithic assemblages (version %s) [Computer software]. Zenodo. https://doi.org/%s",
          .rstone_version(version), rstone_doi(version))
}
rstone_bibtex <- function(version = NULL) {
  c("@software{falcucci_rstone_2026,",
    "  author  = {Falcucci, Armando},",
    "  title   = {{RStone}: a {Shiny} app for recording and analysing lithic assemblages},",
    sprintf("  version = {%s},", .rstone_version(version)),
    "  year    = {2026},",
    "  publisher = {Zenodo},",
    sprintf("  doi     = {%s},", rstone_doi(version)),
    sprintf("  url     = {%s}", RSTONE_REPO),
    "}")
}

# ===== audit log =====

AUDIT_FILE <- "audit.log"
EXAMPLE_DATA_FILE <- "data/example-data.csv"

# The example project keeps its own log next to its data, so trying the app
# leaves nothing in the real project's audit.log.
audit_file_for <- function(database_file) {
  db <- sub("^\\./", "", gsub("\\\\", "/", as.character(database_file %||% "")))
  if (identical(db, EXAMPLE_DATA_FILE)) "data/example-audit.log" else AUDIT_FILE
}
# The log of the project open in this window (set when the project is opened).
audit_file <- function() {
  s <- tryCatch(shiny::getDefaultReactiveDomain(), error = function(e) NULL)
  (if (!is.null(s)) s$userData$audit_file) %||% AUDIT_FILE
}

audit <- function(action, id, user = "", note = "") {
  tryCatch({
    line <- jsonlite::toJSON(list(
      ts = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      action = action, id = as.character(id),
      user = as.character(user), note = as.character(note)
    ), auto_unbox = TRUE)
    cat(line, "\n", file = audit_file(), append = TRUE, sep = "")
  }, error = function(e) log_warn(paste("audit failed:", e$message)))
}

# One record as compact JSON, stored in the audit note when a record is
# deleted or overwritten so it can be recovered from audit.log if needed.
record_json <- function(rec) {
  tryCatch({
    l <- lapply(as.list(as.data.frame(rec, stringsAsFactors = FALSE)[1, , drop = FALSE]),
                function(v) if (is.na(v[1])) "" else as.character(v[1]))
    as.character(jsonlite::toJSON(l[nzchar(unlist(l))], auto_unbox = TRUE))
  }, error = function(e) "")
}

read_audit <- function(n = 200) {
  af <- audit_file()
  if (!file.exists(af)) return(data.frame())
  lines <- tail(readLines(af, warn = FALSE), n)
  if (!length(lines)) return(data.frame())
  rows <- lapply(lines, function(l) tryCatch(jsonlite::fromJSON(l), error = function(e) NULL))
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(data.frame())
  do.call(rbind, lapply(rows, as.data.frame))
}

# ===== appearance =====
# Everything here is saved per project in config.json and applied live in
# the browser through CSS variables (see www/rstone.css / www/rstone.js).

# Highlight-colour presets, named after raw materials. All are dark enough
# for white text (WCAG AA contrast >= 4.5:1).
ACCENT_PRESETS <- c(
  Flint     = "#2E5E7E",
  Chert     = "#37704F",
  Jasper    = "#A3392B",
  Ochre     = "#8F5B0E",
  Obsidian  = "#3A3550",
  Quartzite = "#8A4F6A"
)

APPEARANCE_DEFAULTS <- list(
  theme      = "light",     # light | dark
  accent     = "#2E5E7E",   # any hex colour
  text_size  = "m",         # s | m | l | xl
  density    = "roomy",     # roomy | compact
  touch      = FALSE,       # tablet / touch mode
  key_hints  = TRUE,        # show keyboard keys on option buttons
  feedback   = "flash",     # flash | sound | off  (save confirmation)
  menu_style = "buttons",
  carry_mode = "ask",       # ask | accept  (carried-over values)
  enter_mode = "first",     # first | choose  (Enter on a list with nothing chosen yet)
  id_mode    = "manual",
  update_check = TRUE       # say when a new version of RStone is released
)

appearance_value <- function(cfg, key) {
  v <- cfg[[key]]
  if (is.null(v) || (length(v) == 1 && is.na(v))) APPEARANCE_DEFAULTS[[key]] else v
}

.hex_ok <- function(x) is.character(x) && length(x) == 1 &&
  grepl("^#[0-9A-Fa-f]{6}$", x)

.hex_to_rgb <- function(hex) as.numeric(grDevices::col2rgb(hex)[, 1])
.rgb_to_hex <- function(rgb) {
  rgb <- pmin(255, pmax(0, round(rgb)))
  sprintf("#%02X%02X%02X", rgb[1], rgb[2], rgb[3])
}
# Mix colour a towards b by fraction t (0 = a, 1 = b).
.mix <- function(a, b, t) .rgb_to_hex(.hex_to_rgb(a) * (1 - t) + .hex_to_rgb(b) * t)

.rel_lum <- function(hex) {
  c <- .hex_to_rgb(hex) / 255
  c <- ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4)
  0.2126 * c[1] + 0.7152 * c[2] + 0.0722 * c[3]
}
contrast_ratio <- function(a, b) {
  la <- .rel_lum(a); lb <- .rel_lum(b)
  (max(la, lb) + 0.05) / (min(la, lb) + 0.05)
}

# All the colour variables the stylesheet needs, derived from one accent.
accent_palette <- function(accent) {
  if (!.hex_ok(accent)) accent <- APPEARANCE_DEFAULTS$accent
  ink_dark <- "#1F2429"
  on_accent <- if (contrast_ratio(accent, "#FFFFFF") >= 4.5) "#FFFFFF" else ink_dark
  # Text-coloured uses of the accent must stay readable on the page.
  text_light <- accent
  i <- 0
  while (contrast_ratio(text_light, "#FFFFFF") < 4.5 && i < 20) {
    text_light <- .mix(text_light, "#000000", 0.08); i <- i + 1
  }
  text_dark <- .mix(accent, "#FFFFFF", 0.45)
  i <- 0
  while (contrast_ratio(text_dark, "#232A30") < 4.5 && i < 20) {
    text_dark <- .mix(text_dark, "#FFFFFF", 0.1); i <- i + 1
  }
  list(accent = toupper(accent), on_accent = on_accent,
       soft = .mix(accent, "#FFFFFF", 0.88), soft_dk = .mix(accent, "#232A30", 0.72),
       line = .mix(accent, "#FFFFFF", 0.55),
       text = text_light, text_dk = text_dark)
}

# "12,5" -> "12.5" for numeric answers (decimal comma), and trim spaces.
normalise_number <- function(v) {
  if (is.null(v) || !length(v) || is.na(v[1])) return(v)
  v <- trimws(as.character(v[1]))
  if (grepl("^[-+]?[0-9]*,[0-9]+$", v)) v <- sub(",", ".", v, fixed = TRUE)
  v
}

# ===== option labels, definitions and help =====

# The conditions of a question in plain words, grouped the way they are
# evaluated: conditions joined by OR form one group, and every group must
# hold. conds: list(list(field, values, not, op)), op joining to the next.
# Returns list(lead, items): items are the groups when there are several.
condition_words <- function(sch, conds) {
  if (!length(conds)) return(list(lead = "Asked for every piece.", items = character()))
  lab <- function(f) sub("\\s*\\?$", "", prompt_label(sch$PROMPTS[[f]] %||% f))
  any_of <- function(x) if (length(x) <= 1) x else
    paste(paste(utils::head(x, -1), collapse = ", "), "or", utils::tail(x, 1))
  one <- function(cn) {
    v <- any_of(opt_label(sch, cn$field, cn$values))
    if (isTRUE(cn$not)) sprintf("%s has an answer other than %s", lab(cn$field), v)
    else sprintf("%s is %s", lab(cn$field), v)
  }
  groups <- list(); cur <- one(conds[[1]])
  for (i in seq_len(length(conds) - 1)) {
    if (identical(conds[[i]]$op, "OR")) cur <- c(cur, one(conds[[i + 1]]))
    else { groups <- c(groups, list(cur)); cur <- one(conds[[i + 1]]) }
  }
  groups <- c(groups, list(cur))
  items <- vapply(groups, function(g)
    if (length(g) == 2) paste0("either ", g[1], ", or ", g[2]) else paste(g, collapse = ", or "), "")
  if (length(items) == 1) list(lead = paste0("Asked only when ", items, "."), items = character())
  else list(lead = sprintf("Asked only when %s of these hold:", if (length(items) == 2) "both" else "all"),
            items = items)
}

# Label shown for a stored value (the code itself if no label is defined).
opt_label <- function(sch, field, value) {
  lab <- sch$LABELS[[field]]
  v <- as.character(value)
  if (is.null(lab) || !length(v)) return(v)
  out <- unname(lab[v])
  ifelse(is.na(out), v, out)
}
# Definition of a stored value ("" if none).
opt_def <- function(sch, field, value) {
  d <- sch$DEFS[[field]]
  if (is.null(d) || is.na(value) || !nzchar(value)) return("")
  out <- unname(d[as.character(value)])
  if (is.na(out)) "" else out
}
# Named vector for selectInput(): names = labels shown, values = codes stored.
opt_choices <- function(sch, field) {
  o <- sch$OPTS[[field]] %||% character(0)
  stats::setNames(o, opt_label(sch, field, o))
}
# For display (tables, charts): replace codes with labels in menu fields that
# have labels. The data file itself always keeps the codes.
apply_labels <- function(df, sch) {
  if (is.null(df) || is.null(sch) || !length(sch$LABELS)) return(df)
  for (f in intersect(names(sch$LABELS), names(df))) {
    x <- as.character(df[[f]])
    has <- !is.na(x) & nzchar(x)
    x[has] <- opt_label(sch, f, x[has])
    df[[f]] <- x
  }
  df
}

# ===== schema provenance =====
# A short fingerprint of what the schema MEANS (fields, types, options,
# conditions, ranges...), ignoring comments and layout. Every saved record
# carries "<VERSION>@<fingerprint>" in the SCHEMAVERSION column, so you can
# always tell which version of the schema a record was entered with.
SCHEMA_HISTORY_DIR <- file.path("schemas", "history")

schema_fingerprint <- function(sch) {
  keys <- c("fields", "TYPES", "PROMPTS", "OPTS", "LABELS", "CONDS", "MIN", "MAX",
            "PATTERN", "REQUIRED", "REQUIRED_IF", "UNIQUE")
  # (soft CHECKs and HELP don't change what the data means, so they're left
  #  out: adding a warning mid-project doesn't start a new schema version)
  txt <- paste(deparse(unclass(sch[keys]), width.cutoff = 500L), collapse = "\n")
  tf <- tempfile(); on.exit(unlink(tf))
  writeLines(enc2utf8(txt), tf, useBytes = TRUE)
  substr(unname(tools::md5sum(tf)), 1, 8)
}
schema_version_tag <- function(sch) {
  fp <- schema_fingerprint(sch)
  v <- trimws(sch$version %||% "")
  if (nzchar(v)) paste0(v, "@", fp) else fp
}

# Keep a resolved copy of every schema version used (options, labels and
# definitions included), so old records can always be interpreted.
archive_schema <- function(sch, schema_file = NULL) {
  tryCatch({
    tag <- schema_version_tag(sch)
    if (!dir.exists(SCHEMA_HISTORY_DIR)) dir.create(SCHEMA_HISTORY_DIR, recursive = TRUE)
    base <- if (!is.null(schema_file)) tools::file_path_sans_ext(basename(schema_file)) else "schema"
    stem <- file.path(SCHEMA_HISTORY_DIR, sprintf("%s@%s", base, sub(".*@", "", tag)))
    if (!file.exists(paste0(stem, ".json"))) {
      snap <- sch[c("version", "description", "author", "fields", "TYPES", "PROMPTS",
                    "OPTS", "LABELS", "DEFS", "HELP", "CHECKS", "CONDS", "MIN", "MAX", "PATTERN",
                    "PATTERN_MESSAGE",
                    "REQUIRED", "REQUIRED_IF", "UNIQUE", "CARRY", "SECTIONS")]
      snap$schema_version <- tag
      snap$archived <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      jsonlite::write_json(snap, paste0(stem, ".json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
      if (!is.null(schema_file) && file.exists(schema_file))
        file.copy(schema_file, paste0(stem, ".cfg"), overwrite = FALSE)
    }
    tag
  }, error = function(e) { log_warn(paste("archive_schema:", conditionMessage(e))); NULL })
}

# ===== menu editing helpers for the Schema tab =====
# Options typed one per line, either "Chert" or "CHT | Chert" or
# "CHT | Chert | definition". Returns a data frame code/label/definition.
parse_option_lines <- function(text) {
  lines <- trimws(strsplit(text %||% "", "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (!length(lines)) return(data.frame(code = character(0), label = character(0),
                                        definition = character(0), stringsAsFactors = FALSE))
  parts <- lapply(lines, function(l) trimws(strsplit(l, "|", fixed = TRUE)[[1]]))
  code <- vapply(parts, `[`, "", 1)
  label <- vapply(parts, function(p) if (length(p) >= 2 && nzchar(p[2])) p[2] else p[1], "")
  def <- vapply(parts, function(p) if (length(p) >= 3) paste(p[-(1:2)], collapse = " | ") else "", "")
  data.frame(code = code, label = label, definition = def, stringsAsFactors = FALSE)
}
# The reverse, for pre-filling the editor.
format_option_lines <- function(sch, field) {
  o <- sch$OPTS[[field]] %||% character(0)
  if (!length(o)) return("")
  lab <- opt_label(sch, field, o)
  defs <- vapply(o, function(v) opt_def(sch, field, v), "")
  rich <- any(lab != o) || any(nzchar(defs))
  paste(if (rich) ifelse(nzchar(defs), sprintf("%s | %s | %s", o, lab, defs),
                         sprintf("%s | %s", o, lab)) else o,
        collapse = "\n")
}
# Write options with labels/definitions to schemas/menus/<FIELD>.csv and
# return the MENU_FILE= value to use.
# Write an option list as CSV. `rel` (relative to the schema folder) is the
# file the question already uses, so editing rewrites it in place; a new list
# goes to menus/<FIELD>.csv.
write_menu_file <- function(field, opts_df, schema_dir = "schemas", rel = NULL) {
  if (is.null(rel) || !nzchar(rel) || grepl("^(/|[A-Za-z]:|\\.\\.)", rel) || grepl("..", rel, fixed = TRUE))
    rel <- file.path("menus", paste0(toupper(field), ".csv"))
  d <- dirname(file.path(schema_dir, rel))
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
  readr::write_csv(opts_df[, c("code", "label", "definition")], file.path(schema_dir, rel), na = "")
  rel
}
# MENU= value with quotes where an option contains a comma or quote.
format_menu_value <- function(opts) {
  needs <- grepl('[,"]', opts)
  opts[needs] <- sprintf('"%s"', gsub('"', "'", opts[needs]))
  paste(opts, collapse = ",")
}


# ===== soft checks =====
# CHECK=<FIELD> <op> <FIELD, number or 'text'> | message shown to the analyst
#   CHECK1=MaxWidth <= MaxLength | Width is larger than length
#   CHECK2=Weight > 0 | Weight should be more than zero
# A soft check never blocks: when it fails, the wizard shows the message and
# the analyst presses Enter again to keep the value (or corrects it). Checks
# are skipped while either side is empty. Failures are listed in Data quality.
CHECK_OPS <- c("<=", ">=", "!=", "<", ">", "=")

# A check may end with an IF clause: it then runs only on records where the
# IF comparison holds, e.g.
#   CHECK1=COMPLETENESS = 'Complete' IF LITHICARTIFACTCLASS = 'CompFlake' | ...
.parse_cmp <- function(expr) {
  m <- regmatches(expr, regexec("^([A-Za-z0-9_]+)\\s*(<=|>=|!=|<|>|=)\\s*([A-Za-z0-9_.+-]+|'[^']*'|\"[^\"]*\")$", trimws(expr)))[[1]]
  if (!length(m)) return(NULL)
  quoted <- grepl("^['\"].*['\"]$", m[4])
  right_num <- suppressWarnings(as.numeric(m[4]))
  is_field <- !quoted && is.na(right_num)
  rhs <- if (quoted) substr(m[4], 2, nchar(m[4]) - 1) else m[4]
  list(left = toupper(m[2]), op = m[3], right = if (is_field) toupper(rhs) else rhs,
       right_is_field = is_field, shown = sprintf("%s %s %s", m[2], m[3], m[4]))
}

parse_check <- function(s, field = "") {
  txt <- trimws(s %||% "")
  parts <- strsplit(txt, "|", fixed = TRUE)[[1]]
  expr <- trimws(parts[1] %||% "")
  msg  <- trimws(paste(parts[-1], collapse = "|"))
  w <- regmatches(expr, regexec("^(.*?)\\s+IF\\s+(.*)$", expr, ignore.case = TRUE, perl = TRUE))[[1]]
  main <- .parse_cmp(if (length(w)) w[2] else expr)
  when <- if (length(w)) .parse_cmp(w[3]) else NULL
  if (is.null(main) || (length(w) && is.null(when)))
    stop(sprintf(paste0("Field %s: can't read the check '%s'. Write it as ",
                        "FIELD <= OTHERFIELD | message (operators: < <= > >= = !=), ",
                        "optionally with IF FIELD = 'value' before the |."), field, txt))
  default_msg <- if (is.null(when)) sprintf("%s is expected", main$shown)
                 else sprintf("%s is expected when %s", main$shown, when$shown)
  main$shown <- NULL; if (!is.null(when)) when$shown <- NULL
  c(main, list(when = when, message = if (nzchar(msg)) msg else default_msg, text = txt))
}

.cmp <- function(a, op, b) switch(op, "<" = a < b, "<=" = a <= b, ">" = a > b,
                                  ">=" = a >= b, "=" = a == b, "!=" = a != b, TRUE)

# Evaluate one check against a list/1-row data frame of values. Returns NULL
# when it passes (or can't be evaluated because a value is missing), else a
# list(message, left_value, right_value).
# One comparison: TRUE/FALSE, or NA when a value is missing or the two can't be
# compared (text with < or >).
.eval_cmp <- function(cmp, vals) {
  lv <- vals[[cmp$left]]; lv <- if (is.null(lv)) NA else as.character(lv[1])
  rv <- if (cmp$right_is_field) { x <- vals[[cmp$right]]; if (is.null(x)) NA else as.character(x[1]) } else cmp$right
  if (is.na(lv) || is.na(rv) || !nzchar(trimws(lv)) || !nzchar(trimws(rv))) return(list(ok = NA))
  ln <- suppressWarnings(as.numeric(normalise_number(lv)))
  rn <- suppressWarnings(as.numeric(normalise_number(rv)))
  ok <- if (!is.na(ln) && !is.na(rn)) .cmp(ln, cmp$op, rn)
        else if (cmp$op %in% c("=", "!=")) .cmp(trimws(lv), cmp$op, trimws(rv))
        else NA
  list(ok = ok, left = lv, right = rv)
}
eval_check <- function(ck, vals) {
  if (!is.null(ck$when) && !isTRUE(.eval_cmp(ck$when, vals)$ok)) return(NULL)   # IF doesn't hold
  r <- .eval_cmp(ck, vals)
  if (is.na(r$ok) || isTRUE(r$ok)) NULL else list(message = ck$message, left = r$left, right = r$right, check = ck)
}
# The fields a check reads: both sides, and both sides of its IF.
check_fields <- function(ck) unique(c(ck$left, if (ck$right_is_field) ck$right,
                                      ck$when$left, if (isTRUE(ck$when$right_is_field)) ck$when$right))

# All checks that involve `field` (on either side), evaluated against `vals`.
# Used when the analyst confirms `field`, so a check fires as soon as both of
# its values are known, whichever is entered second.
failed_checks_for <- function(sch, field, vals) {
  out <- list()
  for (owner in names(sch$CHECKS)) for (ck in sch$CHECKS[[owner]]) {
    if (!(field %in% check_fields(ck))) next
    r <- eval_check(ck, vals)
    if (!is.null(r)) out[[length(out) + 1]] <- r
  }
  out
}
# Every failing check for a whole record (edit dialog, Data quality).
failed_checks_all <- function(sch, vals) {
  out <- list()
  for (owner in names(sch$CHECKS)) for (ck in sch$CHECKS[[owner]]) {
    r <- eval_check(ck, vals)
    if (!is.null(r)) out[[length(out) + 1]] <- c(r, list(owner = owner))
  }
  out
}
# ----- whole-table versions for Data quality (same rules, one column at a time) -----
# Matches eval_check() record by record, but evaluates each check over the
# whole table at once: tens of thousands of records take well under a second.
.num_vec <- function(x) {
  x <- trimws(x)
  comma <- !is.na(x) & grepl("^[-+]?[0-9]*,[0-9]+$", x)
  x[comma] <- sub(",", ".", x[comma], fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
.col_chr <- function(df, f) if (f %in% names(df)) as.character(df[[f]]) else rep(NA_character_, nrow(df))

failed_checks_frame <- function(sch, df) {
  n <- nrow(df); out <- list(); k <- 0L
  cmp_vec <- function(cmp) {             # TRUE/FALSE per record, NA when it can't be compared
    lv <- .col_chr(df, cmp$left)
    rv <- if (cmp$right_is_field) .col_chr(df, cmp$right) else rep(cmp$right, n)
    have <- !is.na(lv) & !is.na(rv) & nzchar(trimws(lv)) & nzchar(trimws(rv))
    ln <- .num_vec(lv); rn <- .num_vec(rv)
    both <- have & !is.na(ln) & !is.na(rn)
    ok <- rep(NA, n)
    ok[both] <- .cmp(ln[both], cmp$op, rn[both])
    if (cmp$op %in% c("=", "!=")) {
      tx <- have & !both
      ok[tx] <- .cmp(trimws(lv[tx]), cmp$op, trimws(rv[tx]))
    }
    list(ok = ok, lv = lv, rv = rv)
  }
  for (owner in names(sch$CHECKS)) for (ck in sch$CHECKS[[owner]]) {
    k <- k + 1L
    r <- cmp_vec(ck); ok <- r$ok; lv <- r$lv; rv <- r$rv
    applies <- if (is.null(ck$when)) rep(TRUE, n) else { w <- cmp_vec(ck$when)$ok; !is.na(w) & w }
    fail <- which(applies & !is.na(ok) & !ok)
    if (length(fail))
      out[[length(out) + 1L]] <- data.frame(row = fail, k = k, owner = owner, left = lv[fail],
                                            right = rv[fail], message = ck$message,
                                            stringsAsFactors = FALSE)
  }
  if (!length(out))
    return(data.frame(row = integer(0), k = integer(0), owner = character(0), left = character(0),
                      right = character(0), message = character(0), stringsAsFactors = FALSE))
  r <- do.call(rbind, out)
  r[order(r$row, r$k), , drop = FALSE]
}

# eval_conds() for the rows `rows` of a table.
eval_conds_rows <- function(conds, df, rows) {
  n <- length(rows)
  if (!length(conds)) return(rep(TRUE, n))
  res <- lapply(conds, function(cl) {
    v <- .col_chr(df, cl$f)[rows]
    empty <- is.na(v) | !nzchar(trimws(v))
    m <- v %in% as.character(cl$v)
    r <- if (isTRUE(cl$not)) !m else m
    r[empty] <- FALSE
    r
  })
  cur <- res[[1]]; groups <- list()
  if (length(conds) > 1) for (i in seq_len(length(conds) - 1)) {
    if (isTRUE(conds[[i]]$or)) cur <- cur | res[[i + 1]]
    else { groups <- c(groups, list(cur)); cur <- res[[i + 1]] }
  }
  groups <- c(groups, list(cur))
  Reduce(`&`, groups)
}

# Of the records `miss` (where `f` is empty), those where an answer was
# actually needed: the question existed when the record was entered, was
# asked (its conditions hold) and was required (REQUIRED or REQUIRED_IF).
required_missing <- function(sch, df, f, miss) {
  if (!length(miss)) return(integer(0))
  keep <- rep(TRUE, length(miss))
  if ("SCHEMAVERSION" %in% names(df)) {
    tags <- as.character(df$SCHEMAVERSION[miss])
    for (tg in unique(tags[!is.na(tags) & nzchar(tags)])) {
      old <- schema_fields_for_tag(tg)
      if (!is.null(old) && !(f %in% old)) keep[tags == tg & !is.na(tags)] <- FALSE
    }
  }
  keep <- keep & eval_conds_rows(sch$CONDS[[f]] %||% list(), df, miss)
  if (!(f %in% sch$REQUIRED)) {
    cond <- sch$REQUIRED_IF[[f]]
    keep <- keep & if (is.null(cond)) FALSE else eval_conds_rows(list(cond), df, miss)
  }
  miss[keep]
}

# ===== data quality summaries =====

# Per question: in how many records it was asked, how many of those answered it,
# and which were left blank. A question counts only where it applies: its
# conditions hold, and it already existed in the schema version the record was
# entered with. Notes are left out (an empty note is normal).
dq_blank_summary <- function(sch, df, ids) {
  n <- nrow(df); rows <- seq_len(n)
  tags <- if ("SCHEMAVERSION" %in% names(df)) as.character(df$SCHEMAVERSION) else rep(NA_character_, n)
  utags <- unique(tags[!is.na(tags) & nzchar(tags)])
  fields_by_tag <- stats::setNames(lapply(utags, schema_fields_for_tag), utags)
  flds <- Filter(function(f) toupper(sch$TYPES[[f]] %||% "TEXT") != "NOTE", sch$fields)
  out <- lapply(flds, function(f) {
    col <- .col_chr(df, f)
    filled <- !is.na(col) & nzchar(trimws(col))
    applies <- eval_conds_rows(sch$CONDS[[f]] %||% list(), df, rows)
    for (tg in utags) {
      fl <- fields_by_tag[[tg]]
      if (!is.null(fl) && !(f %in% fl)) applies[tags == tg & !is.na(tags)] <- FALSE
    }
    asked <- applies | filled
    blank <- which(asked & !filled)
    data.frame(field = f, asked = sum(asked), answered = sum(asked & filled),
               blank = length(blank), blank_ids = I(list(ids[blank])), stringsAsFactors = FALSE)
  })
  if (!length(out))
    return(data.frame(field = character(0), asked = integer(0), answered = integer(0),
                      blank = integer(0), blank_ids = I(list())))
  do.call(rbind, out)
}

# Per numeric question: count, min, median, max, and the records outside
# 1.5 x the interquartile range (from 4 values on), furthest first.
dq_measure_summary <- function(sch, df, ids) {
  flds <- Filter(function(f) toupper(sch$TYPES[[f]] %||% "TEXT") %in% c("NUMERIC", "INSTRUMENT"), sch$fields)
  out <- lapply(flds, function(f) {
    v <- .num_vec(.col_chr(df, f)); ok <- which(!is.na(v))
    if (!length(ok))
      return(data.frame(field = f, n = 0L, min = NA_real_, median = NA_real_, max = NA_real_,
                        out_ids = I(list(character(0))), out_vals = I(list(numeric(0)))))
    x <- v[ok]; out_i <- integer(0)
    if (length(x) >= 4) {
      q <- stats::quantile(x, c(.25, .75), names = FALSE); iqr <- q[2] - q[1]
      far <- x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr
      out_i <- ok[far]
      out_i <- out_i[order(-abs(v[out_i] - stats::median(x)))]
    }
    data.frame(field = f, n = length(x), min = min(x), median = stats::median(x), max = max(x),
               out_ids = I(list(ids[out_i])), out_vals = I(list(v[out_i])))
  })
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}

check_warning_text <- function(r) sprintf("%s (%s vs %s).", sub("[.]$", "", r$message), r$left, r$right)

# Fields that existed in the schema version a record was entered with, from
# the archive in schemas/history/ (NULL if unknown). Lets Data quality avoid
# flagging old records as "missing" a question that was added later.
.schema_fields_cache <- new.env(parent = emptyenv())
schema_fields_for_tag <- function(tag) {
  if (is.null(tag) || is.na(tag) || !nzchar(tag)) return(NULL)
  fp <- sub("^.*@", "", tag)
  if (exists(fp, envir = .schema_fields_cache, inherits = FALSE)) return(get(fp, envir = .schema_fields_cache))
  hit <- list.files(SCHEMA_HISTORY_DIR, pattern = paste0("@", fp, "\\.json$"), full.names = TRUE)
  out <- if (length(hit)) tryCatch(toupper(unlist(jsonlite::fromJSON(hit[1])$fields)), error = function(e) NULL) else NULL
  assign(fp, out, envir = .schema_fields_cache)
  out
}
