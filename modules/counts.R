# modules/counts.R - Bag counts: pieces counted and weighed per bag, by raw
# material and category, where the sampling strategy counts rather than records them.
#
# Where things are (next to each other, in the folder of the counts file):
#   counts/bags.csv                one row per bag
#   counts/setup/project.csv       key,value       options
#   counts/setup/context.csv       one row per bag field (bag number, square, layer, ...)
#   counts/setup/rawmaterials.csv  code,label      rows of the counting grid
#   counts/setup/categories.csv    code,label,group,<attributes...>   columns of the grid;
#                                  every extra column (ARTIFACTCLASS, ...) is an attribute
#                                  written for each piece in the one-row-per-piece export.
#
# A bag is one row of the counts file: the bag fields, one count column per
# raw material x category (N__<raw>__<category>), optional weights per raw
# material (W__<raw>), the bag WEIGHT, NOTES, and who/when.
#
# Saving follows the same rules as the records file (helpers.R): lock, re-read
# from disk, apply just this change, back up, write a temporary copy, check it,
# swap it in. A file that can't be read exactly is refused, never overwritten.

COUNTS_DEFAULT_FILE  <- file.path("counts", "bags.csv")
COUNTS_TEMPLATE_DIR  <- file.path("examples", "counts-setup")
EXAMPLE_COUNTS_SRC   <- file.path("examples", "example-counts")
EXAMPLE_COUNTS_FILE  <- file.path("data", "example-counts", "example-bags.csv")

COUNTS_RESERVED <- c("ID", "RAWMATERIAL", "CATEGORY", "COUNT", "WEIGHT", "NOTES", "ANALYST",
                     "ENTERED", "UPDATED", "PIECES", "PERCENT", "RECORDING")
CONTEXT_TYPES <- c("text", "list", "number")
COUNTS_PROJECT_DEFAULTS <- list(weight_by_rawmaterial = "no", piece_id = "{BAG}_count_{N}",
                                next_bag = "yes", ask_weight = "yes")
CONTEXT_COLS <- c("field", "label", "type", "options", "required", "carry", "key", "pattern")

yes <- function(x) tolower(trimws(as.character(x %||% ""))) %in% c("yes", "y", "true", "1")
count_col  <- function(raw, cat) paste0("N__", raw, "__", cat)
weight_col <- function(raw) paste0("W__", raw)

# The setup lives in a folder called setup next to the counts file.
counts_setup_dir <- function(counts_file) file.path(dirname(counts_file %||% COUNTS_DEFAULT_FILE), "setup")

# A new counts folder starts from the template in examples/counts-setup.
# Returns "" when the setup is there (or was just copied), or a message.
# A new setup is made to fit the schema in use: `context` (its carried-over
# questions, from context_from_schema()) replaces the template's bag fields,
# and `raw` (code, label: its raw materials) the template's raw materials.
ensure_counts_setup <- function(counts_file, template = COUNTS_TEMPLATE_DIR, raw = NULL, context = NULL) {
  dir <- counts_setup_dir(counts_file)
  need <- c("project.csv", "context.csv", "rawmaterials.csv", "categories.csv")
  if (all(file.exists(file.path(dir, need)))) return("")
  if (!all(file.exists(file.path(template, need))))
    return(sprintf("The setup template %s is missing. Download RStone again to get it.", template))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (f in need) if (!file.exists(file.path(dir, f))) {
    if (f == "rawmaterials.csv" && !is.null(raw) && nrow(raw))
      tryCatch(atomic_write_csv(data.frame(code = raw$code, label = raw$label, stringsAsFactors = FALSE), file.path(dir, f)),
               error = function(e) file.copy(file.path(template, f), file.path(dir, f)))
    else if (f == "context.csv" && !is.null(context) && nrow(context))
      tryCatch(atomic_write_csv(context[, CONTEXT_COLS], file.path(dir, f)),
               error = function(e) file.copy(file.path(template, f), file.path(dir, f)))
    else file.copy(file.path(template, f), file.path(dir, f))
  }
  if (all(file.exists(file.path(dir, need)))) "" else sprintf("Could not create the setup in %s.", dir)
}

# The bag fields a schema suggests: the questions it carries over from one
# piece to the next (square, layer, unit, bag...), which are usually the same
# for a whole bag. One with BAG in its name is the bag number; otherwise a
# BAGNUMBER field is added. NULL when the schema carries nothing over.
context_from_schema <- function(sch) {
  types <- sch$TYPES %||% list()
  cand <- Filter(function(f) (types[[f]] %||% "") %in% c("TEXT", "MENU", "NUMERIC") && f != "RAWMATERIAL" &&
                   !f %in% (sch$UNIQUE %||% character()) && grepl("^[A-Za-z][A-Za-z0-9_]*$", f), sch$CARRY %||% character())
  if (!length(cand)) return(NULL)
  nice <- function(f) {
    l <- trimws(sub("[\\s:?]+$", "", as.character(sch$PROMPTS[[f]] %||% f)[1], perl = TRUE))
    l <- sub("^(please\\s+)?(enter|select|choose|type|record|give)\\s+(the\\s+)?", "", l, ignore.case = TRUE, perl = TRUE)
    if (!nzchar(l)) l <- f
    paste0(toupper(substr(l, 1, 1)), substr(l, 2, nchar(l)))
  }
  bag <- cand[grepl("BAG", toupper(cand))]
  key <- if (length(bag)) bag[1] else "BAGNUMBER"
  fields <- c(key, setdiff(cand, key))
  data.frame(field = fields,
             label = vapply(fields, function(f) if (f == "BAGNUMBER" && !f %in% cand) "Bag number" else nice(f), ""),
             type = ifelse(fields == key, "text", ifelse(vapply(fields, function(f) identical(types[[f]], "NUMERIC"), TRUE), "number", "list")),
             options = "", required = ifelse(fields == key, "yes", "no"), carry = ifelse(fields == key, "no", "yes"),
             key = ifelse(fields == key, "yes", "no"),
             pattern = vapply(fields, function(f) as.character(sch$PATTERN[[f]] %||% ""), ""),
             stringsAsFactors = FALSE, row.names = NULL)
}

# ---------- reading ----------
# A CSV exactly as stored, every column as text. Stops with a message for the
# user if the file can't be read cleanly.
read_csv_strict <- function(path) {
  check_data_bytes(path)
  df <- suppressWarnings(readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                                         na = "", trim_ws = FALSE, show_col_types = FALSE, progress = FALSE))
  probs <- readr::problems(df)
  if (nrow(probs)) {
    p1 <- probs[1, ]
    what <- if (nzchar(p1$expected)) sprintf("expected %s, found %s", p1$expected, p1$actual) else p1$actual
    stop(sprintf("line %d can't be read (%s). Fix or remove that line in a text editor, or restore the last good copy from the backups folder",
                 p1$row, what), call. = FALSE)
  }
  as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
}

read_setup_csv <- function(path) {
  if (!file.exists(path)) stop(sprintf("%s is missing", path), call. = FALSE)
  df <- read_csv_strict(path)
  names(df) <- trimws(names(df))
  df[] <- lapply(df, function(v) trimws(ifelse(is.na(v), "", v)))
  df
}

read_setup <- function(dir) {
  pr <- read_setup_csv(file.path(dir, "project.csv"))
  project <- COUNTS_PROJECT_DEFAULTS
  for (i in seq_len(nrow(pr))) project[[tolower(pr$key[i])]] <- pr$value[i]
  ctx  <- read_setup_csv(file.path(dir, "context.csv"))
  raw  <- read_setup_csv(file.path(dir, "rawmaterials.csv"))
  cats <- read_setup_csv(file.path(dir, "categories.csv"))
  for (c in CONTEXT_COLS) if (!c %in% names(ctx)) ctx[[c]] <- rep("", nrow(ctx))
  for (c in c("code", "label")) if (!c %in% names(raw)) raw[[c]] <- rep("", nrow(raw))
  for (c in c("code", "label", "group")) if (!c %in% names(cats)) cats[[c]] <- rep("", nrow(cats))
  ctx$field <- toupper(ctx$field); ctx$type <- tolower(ctx$type)
  ctx$type[!nzchar(ctx$type)] <- "text"
  ctx$label[!nzchar(ctx$label)] <- ctx$field[!nzchar(ctx$label)]
  raw$label[!nzchar(raw$label)] <- raw$code[!nzchar(raw$label)]
  cats$label[!nzchar(cats$label)] <- cats$code[!nzchar(cats$label)]
  s <- list(project = project, context = ctx, raw = raw, cats = cats,
            attrs = setdiff(names(cats), c("code", "label", "group")))
  s$problems <- setup_problems(s)
  s
}

# Codes of raw materials and categories can be anything a schema uses, apart
# from these few things (they become parts of column names: N__<raw>__<category>).
ok_count_code <- function(x) nzchar(x) & x == trimws(x) & !grepl("__", x, fixed = TRUE) & !grepl("[\"\r\n\t]", x)

setup_problems <- function(s) {
  p <- character()
  ctx <- s$context; raw <- s$raw; cats <- s$cats
  okname <- function(x) grepl("^[A-Za-z][A-Za-z0-9_]*$", x)
  okcode <- ok_count_code
  if (!nrow(ctx)) p <- c(p, "Add at least one bag field (the bag number).")
  bad <- ctx$field[!okname(ctx$field)]
  if (length(bad)) p <- c(p, sprintf("Bag field name '%s': use letters, digits and _ only, starting with a letter.", bad))
  d <- ctx$field[duplicated(ctx$field)]
  if (length(d)) p <- c(p, sprintf("Bag field %s is listed twice.", d))
  r <- ctx$field[ctx$field %in% COUNTS_RESERVED | grepl("^(N|W)__", ctx$field)]
  if (length(r)) p <- c(p, sprintf("%s is a column RStone adds to the counts itself; give the field another name.", r))
  t <- ctx$type[!ctx$type %in% CONTEXT_TYPES]
  if (length(t)) p <- c(p, sprintf("Bag field type '%s' isn't known: use text, list or number.", t))
  if (sum(yes(ctx$key)) != 1) p <- c(p, "Exactly one bag field must be the key (key = yes): the bag number, unique for each bag.")
  for (i in seq_len(nrow(ctx))) if (nzchar(ctx$pattern[i]) &&
      !isTRUE(tryCatch({ grepl(ctx$pattern[i], "", perl = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)))
    p <- c(p, sprintf("%s: the pattern %s isn't a valid regular expression.", ctx$field[i], ctx$pattern[i]))
  if (!nrow(raw)) p <- c(p, "Add at least one raw material.")
  if (!nrow(cats)) p <- c(p, "Add at least one category.")
  for (w in list(list(raw$code, "Raw material"), list(cats$code, "Category"))) {
    b <- w[[1]][!okcode(w[[1]])]
    if (length(b)) p <- c(p, sprintf("%s code '%s': a code can't be empty, start or end with a space, or contain a quote mark or two underscores in a row (__).", w[[2]], b))
    d <- w[[1]][duplicated(w[[1]])]
    if (length(d)) p <- c(p, sprintf("%s code %s is listed twice.", w[[2]], d))
  }
  a <- s$attrs[!okname(s$attrs)]
  if (length(a)) p <- c(p, sprintf("Attribute column '%s': use letters, digits and _ only.", a))
  a <- s$attrs[toupper(s$attrs) %in% c(ctx$field, COUNTS_RESERVED)]
  if (length(a)) p <- c(p, sprintf("Attribute column %s has the same name as a bag field or a column RStone adds.", a))
  p
}

key_field <- function(s) { k <- s$context$field[yes(s$context$key)]; if (length(k)) k[1] else s$context$field[1] }
count_cols <- function(s) as.vector(t(outer(s$raw$code, s$cats$code, count_col)))
weights_on <- function(s) yes(s$project$weight_by_rawmaterial)
bag_cols <- function(s) c(s$context$field, count_cols(s),
                          if (weights_on(s)) weight_col(s$raw$code), "WEIGHT", "NOTES", "ANALYST", "ENTERED", "UPDATED")
list_options <- function(s, field) {
  o <- s$context$options[s$context$field == field]
  if (!length(o) || !nzchar(o)) return(character())
  v <- trimws(strsplit(o, "|", fixed = TRUE)[[1]]); v[nzchar(v)]
}

write_setup <- function(s, dir) {
  if (length(setup_problems(s))) stop(paste(setup_problems(s), collapse = "\n"), call. = FALSE)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  pr <- data.frame(key = names(s$project), value = vapply(s$project, function(v) as.character(v %||% ""), ""),
                   stringsAsFactors = FALSE)
  atomic_write_csv(pr, file.path(dir, "project.csv"))
  atomic_write_csv(s$context[, CONTEXT_COLS], file.path(dir, "context.csv"))
  atomic_write_csv(s$raw[, c("code", "label")], file.path(dir, "rawmaterials.csv"))
  atomic_write_csv(s$cats[, c("code", "label", "group", s$attrs), drop = FALSE], file.path(dir, "categories.csv"))
  invisible(TRUE)
}

# Codes that have counts in the data can't disappear from the setup (their
# counts would no longer show or export). Labels can change freely.
codes_in_use <- function(df, s) {
  cols <- grep("^N__", names(df), value = TRUE)
  used <- cols[vapply(cols, function(c) any(suppressWarnings(as.integer(df[[c]])) > 0, na.rm = TRUE), logical(1))]
  parts <- strsplit(sub("^N__", "", used), "__", fixed = TRUE)
  list(raw = unique(vapply(parts, `[`, "", 1)), cats = unique(vapply(parts, function(x) x[2] %||% "", "")))
}
setup_change_problems <- function(new, df) {
  u <- codes_in_use(df, new)
  c(if (length(setdiff(u$raw, new$raw$code)))
      sprintf("Raw material %s has counts in the data, so it can't be removed or renamed (you can change its label).",
              setdiff(u$raw, new$raw$code)),
    if (length(setdiff(u$cats, new$cats$code)))
      sprintf("Category %s has counts in the data, so it can't be removed or renamed (you can change its label).",
              setdiff(u$cats, new$cats$code)))
}

# ---------- the counts file ----------
# Every column in `cols` present (missing ones added as empty); columns not in
# `cols` are kept at the end, never dropped.
read_bags <- function(path, cols) {
  df <- if (is.null(path) || !nzchar(path) || !file.exists(path))
          as.data.frame(stats::setNames(replicate(length(cols), character(0), simplify = FALSE), cols),
                        stringsAsFactors = FALSE, check.names = FALSE)
        else read_csv_strict(path)
  for (c in cols) if (!c %in% names(df)) df[[c]] <- rep(NA_character_, nrow(df))
  df[, c(cols, setdiff(names(df), cols)), drop = FALSE]
}
# For display: never stops. On a read error, an empty table with the reason
# in attr(, "load_error").
load_bags <- function(path, cols) {
  tryCatch(read_bags(path, cols), error = function(e) {
    df <- read_bags(NULL, cols); attr(df, "load_error") <- conditionMessage(e); df
  })
}

# The one way to change the counts file. `change(current)` gets the file as it
# is on disk now (read under the lock) and returns the new table, or calls
# stop("message") to refuse. Returns list(ok, data, msg).
modify_bags <- function(path, cols, change) {
  if (is.null(path) || !nzchar(path))
    return(list(ok = FALSE, data = NULL, msg = "No counts file is set (Settings, Bag counts)."))
  d <- dirname(path); if (d != "" && !dir.exists(d)) dir.create(d, recursive = TRUE)
  lk <- acquire_lock(path)
  if (!lk$ok) return(list(ok = FALSE, data = NULL, msg = paste("Not saved:", lk$msg)))
  on.exit(release_lock(path), add = TRUE)
  current <- tryCatch(read_bags(path, cols), error = function(e) e)
  if (inherits(current, "error"))
    return(list(ok = FALSE, data = NULL,
                msg = paste("Not saved: the counts file can't be read, so nothing was changed:", conditionMessage(current))))
  new <- tryCatch(change(current), error = function(e) e)
  if (inherits(new, "error")) return(list(ok = FALSE, data = current, msg = conditionMessage(new)))
  rotate_backups(path)
  err <- tryCatch({ atomic_write_csv(new, path); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(err)) { log_error(err); return(list(ok = FALSE, data = current, msg = paste("Not saved:", err))) }
  log_info(sprintf("Saved %d bags to %s", nrow(new), path))
  list(ok = TRUE, data = new, msg = "")
}

# A bag's stored values (non-empty only) as compact JSON, kept in the audit
# note when a bag is replaced or deleted so it can be recovered.
row_json <- function(row) {
  tryCatch({
    l <- lapply(as.list(row), function(v) if (length(v) == 0 || is.na(v[1])) "" else as.character(v[1]))
    l <- l[nzchar(unlist(l))]
    as.character(jsonlite::toJSON(l, auto_unbox = TRUE))
  }, error = function(e) "")
}

# ---------- numbers ----------
as_count <- function(x) { v <- suppressWarnings(as.integer(x)); v[is.na(v)] <- 0L; v }
as_weight <- function(x) suppressWarnings(as.numeric(sub(",", ".", trimws(as.character(x)), fixed = TRUE)))
fmt_weight <- function(x) ifelse(is.na(x), "", format(round(x, 3), trim = TRUE, drop0trailing = TRUE, scientific = FALSE))
blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

# Sum of the count columns cc, one value per row (works for 0, 1 or many rows).
sum_cols <- function(df, cc) Reduce(`+`, lapply(cc, function(c) as_count(df[[c]])), integer(nrow(df)))
bag_pieces <- function(df, s) sum_cols(df, intersect(count_cols(s), names(df)))
raw_totals <- function(df, s) {
  out <- lapply(s$raw$code, function(r) sum_cols(df, intersect(count_col(r, s$cats$code), names(df))))
  stats::setNames(as.data.frame(out, check.names = FALSE), s$raw$code)
}

# Suggest the next bag number: the trailing number + 1, keeping zero padding.
next_bag <- function(x) {
  x <- trimws(as.character(x %||% ""))
  m <- regmatches(x, regexec("^(.*?)([0-9]+)$", x))[[1]]
  if (length(m) < 3) return("")
  n <- as.numeric(m[3]) + 1
  paste0(m[2], formatC(n, width = nchar(m[3]), flag = "0", format = "d"))
}

# ---------- long tables ----------
# One row per bag x raw material x category with its count.
bags_counts_long <- function(df, s, zeros = FALSE) {
  if (!nrow(df)) return(data.frame())
  ctx <- df[, s$context$field, drop = FALSE]
  parts <- list()
  for (r in s$raw$code) for (ci in seq_len(nrow(s$cats))) {
    cc <- count_col(r, s$cats$code[ci])
    n <- if (cc %in% names(df)) as_count(df[[cc]]) else integer(nrow(df))
    keep <- if (zeros) rep(TRUE, nrow(df)) else n > 0
    if (!any(keep)) next
    d <- ctx[keep, , drop = FALSE]
    d$RAWMATERIAL <- r; d$CATEGORY <- s$cats$code[ci]
    for (a in s$attrs) d[[a]] <- s$cats[[a]][ci]
    d$COUNT <- n[keep]; d$.row <- which(keep); d$.r <- match(r, s$raw$code); d$.c <- ci
    parts[[length(parts) + 1]] <- d
  }
  if (!length(parts)) return(data.frame())
  out <- do.call(rbind, parts)
  out <- out[order(out$.row, out$.r, out$.c), , drop = FALSE]
  out$.row <- NULL; out$.r <- NULL; out$.c <- NULL; rownames(out) <- NULL
  out
}

# One row per bag x raw material: count, and the raw material's weight if weighed.
bags_by_raw <- function(df, s) {
  if (!nrow(df)) return(data.frame())
  tot <- raw_totals(df, s); parts <- list()
  for (r in s$raw$code) {
    w <- if (weight_col(r) %in% names(df)) as_weight(df[[weight_col(r)]]) else rep(NA_real_, nrow(df))
    keep <- tot[[r]] > 0 | !is.na(w)
    if (!any(keep)) next
    d <- df[keep, s$context$field, drop = FALSE]
    d$RAWMATERIAL <- r; d$COUNT <- tot[[r]][keep]; d$WEIGHT <- w[keep]
    d$.row <- which(keep); d$.r <- match(r, s$raw$code)
    parts[[length(parts) + 1]] <- d
  }
  if (!length(parts)) return(data.frame())
  out <- do.call(rbind, parts); out <- out[order(out$.row, out$.r), , drop = FALSE]
  out$.row <- NULL; out$.r <- NULL; rownames(out) <- NULL; out
}

# One row per piece, for merging with the records: ID, bag fields,
# RAWMATERIAL, the category's attributes, CATEGORY. IDs follow the piece_id
# pattern, numbered within each bag in grid order (raw material, then category).
bags_pieces <- function(df, s, id_pattern = s$project$piece_id %||% "{BAG}_count_{N}") {
  lc <- bags_counts_long(df, s)
  if (!nrow(lc)) return(data.frame())
  idx <- rep(seq_len(nrow(lc)), lc$COUNT)
  out <- lc[idx, setdiff(names(lc), "COUNT"), drop = FALSE]
  key <- key_field(s)
  n <- stats::ave(seq_along(idx), out[[key]], FUN = seq_along)
  id <- gsub("{BAG}", "\001", id_pattern, fixed = TRUE)
  out$ID <- mapply(function(b, k) gsub("{N}", k, gsub("\001", b, id, fixed = TRUE), fixed = TRUE), out[[key]], n, USE.NAMES = FALSE)
  out <- out[, c("ID", s$context$field, "RAWMATERIAL", s$attrs, "CATEGORY"), drop = FALSE]
  rownames(out) <- NULL; out
}

# Totals grouped by any of: bag fields, RAWMATERIAL, CATEGORY, attributes.
# Weight is added where it can be summed honestly: per bag (WEIGHT) when the
# grouping uses bag fields only, per raw material (W__) when it adds RAWMATERIAL.
summarise_counts <- function(df, s, by) {
  lc <- bags_counts_long(df, s)
  if (!nrow(lc)) return(data.frame())
  by <- intersect(by, c(s$context$field, "RAWMATERIAL", "CATEGORY", s$attrs))
  out <- if (!length(by)) data.frame(COUNT = sum(lc$COUNT))
         else stats::aggregate(lc["COUNT"], by = lc[by], FUN = sum)
  out$PERCENT <- round(100 * out$COUNT / sum(out$COUNT), 1)
  if (all(by %in% s$context$field)) {
    w <- data.frame(df[, by, drop = FALSE], WEIGHT = as_weight(df$WEIGHT))
    if (any(!is.na(w$WEIGHT))) {
      ww <- if (length(by)) stats::aggregate(w["WEIGHT"], by = w[by], FUN = function(x) sum(x, na.rm = TRUE))
            else data.frame(WEIGHT = sum(w$WEIGHT, na.rm = TRUE))
      out <- if (length(by)) merge(out, ww, by = by, all.x = TRUE, sort = FALSE) else cbind(out, ww)
    }
  } else if (setequal(setdiff(by, s$context$field), "RAWMATERIAL")) {
    br <- bags_by_raw(df, s)
    if (nrow(br) && any(!is.na(br$WEIGHT))) {
      ww <- stats::aggregate(br["WEIGHT"], by = br[by], FUN = function(x) if (all(is.na(x))) NA else sum(x, na.rm = TRUE))
      out <- merge(out, ww, by = by, all.x = TRUE, sort = FALSE)
    }
  }
  if (length(by)) out <- out[do.call(order, unname(as.list(out[by]))), , drop = FALSE]
  rownames(out) <- NULL; out
}

# ---------- counts and records together ----------
# Columns a bag count and a record can share: the bag fields, the raw material
# and the category attributes that are also questions of the schema.
shared_columns <- function(s, record_cols) {
  intersect(c(s$context$field, "RAWMATERIAL", s$attrs), record_cols)
}

# Every piece, counted or recorded, one row each: the shared columns and
# RECORDING ("Counted" or "Recorded").
pieces_with_records <- function(bags, s, records) {
  cols <- shared_columns(s, names(records))
  pc <- bags_pieces(bags, s)
  a <- if (nrow(pc)) data.frame(pc[, cols, drop = FALSE], check.names = FALSE, stringsAsFactors = FALSE)
       else as.data.frame(stats::setNames(replicate(length(cols), character(0), simplify = FALSE), cols), check.names = FALSE)
  b <- data.frame(lapply(stats::setNames(cols, cols), function(c) as.character(records[[c]])),
                  check.names = FALSE, stringsAsFactors = FALSE)
  if (!nrow(records)) b <- b[0, , drop = FALSE]
  a$RECORDING <- rep("Counted", nrow(a)); b$RECORDING <- rep("Recorded", nrow(b))
  out <- rbind(a, b); rownames(out) <- NULL
  out
}

summarise_pieces <- function(pieces, by) {
  if (!nrow(pieces)) return(data.frame())
  by <- intersect(by, names(pieces))
  for (b in by) pieces[[b]][blank(pieces[[b]])] <- "(blank)"
  pieces$COUNT <- 1L
  out <- if (!length(by)) data.frame(COUNT = nrow(pieces))
         else stats::aggregate(pieces["COUNT"], by = pieces[by], FUN = sum)
  out$PERCENT <- round(100 * out$COUNT / sum(out$COUNT), 1)
  if (length(by)) out <- out[do.call(order, unname(as.list(out[by]))), , drop = FALSE]
  rownames(out) <- NULL; out
}

# The values a list bag field offers: its own list, then the options of the
# schema question with the same name and the values already in the records,
# so the counts and the records are spelled the same way.
counts_choices <- function(s, field, schema_options = character(), record_values = character()) {
  own <- list_options(s, field)
  more <- c(schema_options, record_values)
  more <- sort(unique(more[!blank(more)]))
  unique(c(own, setdiff(more, own)))
}

# Values of a bag field that are used only in the counts or only in the
# records, and look like the same value spelled differently: SU-I and SU-1,
# C4 and c-4. Short values (II, III) are only paired when they differ in case
# or punctuation, as they are usually different on purpose.
counts_spelling_pairs <- function(bags, s, records) {
  out <- list()
  norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  for (f in intersect(setdiff(s$context$field, key_field(s)), names(records))) {
    cv <- as.character(bags[[f]]); rvv <- as.character(records[[f]])
    cv <- cv[!blank(cv)]; rvv <- rvv[!blank(rvv)]
    only_c <- setdiff(unique(cv), rvv); only_r <- setdiff(unique(rvv), cv)
    for (a in only_c) for (b in only_r) {
      alike <- identical(norm(a), norm(b)) ||
               (min(nchar(a), nchar(b)) >= 4 && utils::adist(tolower(a), tolower(b))[1, 1] <= 1)
      if (alike) out[[length(out) + 1]] <- data.frame(
        FIELD = f, COUNTS = a, RECORDS = b, BAGS = sum(cv == a), N_RECORDS = sum(rvv == b), stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(FIELD = character(), COUNTS = character(), RECORDS = character(),
                                      BAGS = integer(), N_RECORDS = integer()))
  do.call(rbind, out)
}

# ---------- changing bags (pure functions used inside modify_bags) ----------
find_bag <- function(df, key, value) which(!is.na(df[[key]]) & df[[key]] == value)

# rec: a named list of column values for one bag.
op_save_bag <- function(df, rec, s, mode = c("new", "replace", "add", "edit"), original = NULL) {
  mode <- match.arg(mode); key <- key_field(s); v <- rec[[key]]
  hit <- find_bag(df, key, v)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  rec$UPDATED <- now
  as_row <- function(r) { x <- as.data.frame(lapply(r, function(z) if (is.null(z) || length(z) == 0) NA_character_ else as.character(z)),
                                             stringsAsFactors = FALSE, check.names = FALSE)
                          for (c in setdiff(names(df), names(x))) x[[c]] <- NA_character_
                          for (c in setdiff(names(x), names(df))) df[[c]] <<- rep(NA_character_, nrow(df))
                          x[, names(df), drop = FALSE] }
  if (mode == "new") {
    if (length(hit)) stop(sprintf("Bag %s is already saved.", v), call. = FALSE)
    rec$ENTERED <- now
    return(rbind(df, as_row(rec)))
  }
  if (mode == "edit") {
    orig <- find_bag(df, key, original)
    if (!length(orig)) stop(sprintf("Bag %s is no longer in the counts file (deleted in another window?). Save it as a new bag instead.", original), call. = FALSE)
    if (!identical(v, original) && length(hit)) stop(sprintf("Bag %s already exists, so this bag can't be renamed to it.", v), call. = FALSE)
    rec$ENTERED <- df$ENTERED[orig[1]]
    new <- as_row(rec); df[orig[1], ] <- new[1, names(df)]
    return(df)
  }
  if (!length(hit)) stop(sprintf("Bag %s is no longer in the counts file.", v), call. = FALSE)
  i <- hit[1]
  if (mode == "replace") {
    rec$ENTERED <- df$ENTERED[i]; new <- as_row(rec); df[i, ] <- new[1, names(df)]; return(df)
  }
  # add: counts and weights are added to the saved bag; other fields kept unless empty there
  for (c in count_cols(s)) df[[c]][i] <- as.character(as_count(df[[c]][i]) + as_count(rec[[c]] %||% 0))
  for (c in c(if (weights_on(s)) weight_col(s$raw$code), "WEIGHT")) {
    a <- as_weight(df[[c]][i]); b <- as_weight(rec[[c]] %||% NA)
    df[[c]][i] <- if (is.na(a) && is.na(b)) NA_character_ else fmt_weight(sum(c(a, b), na.rm = TRUE))
  }
  if (!blank(rec$NOTES %||% NA)) df$NOTES[i] <- if (blank(df$NOTES[i])) rec$NOTES else paste(df$NOTES[i], rec$NOTES, sep = "; ")
  for (f in setdiff(s$context$field, key)) if (blank(df[[f]][i]) && !blank(rec[[f]] %||% NA)) df[[f]][i] <- rec[[f]]
  df$UPDATED[i] <- now; df$ANALYST[i] <- rec$ANALYST %||% df$ANALYST[i]
  df
}
op_delete_bag <- function(df, s, value) {
  hit <- find_bag(df, key_field(s), value)
  if (!length(hit)) stop(sprintf("Bag %s is no longer in the counts file.", value), call. = FALSE)
  df[-hit, , drop = FALSE]
}
op_replace_value <- function(df, field, from, to) {
  hit <- which(!is.na(df[[field]]) & df[[field]] == from)
  if (!length(hit)) stop(sprintf("No bag has %s = %s.", field, from), call. = FALSE)
  df[[field]][hit] <- to; df$UPDATED[hit] <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); df
}

# ---------- bringing in existing counts ----------
guess_col <- function(names, candidates) {
  n <- tolower(gsub("[^a-z0-9]", "", tolower(names)))
  for (c in candidates) { h <- which(n == c); if (length(h)) return(names[h[1]]) }
  ""
}

# pieces: a table with one row per piece. map: target -> column name in pieces
# (for each bag field, plus RAWMATERIAL and CATEGORY). Returns the bags and a
# report of anything to check.
import_pieces <- function(pieces, map, s) {
  key <- key_field(s); get <- function(t) if (nzchar(map[[t]] %||% "")) trimws(as.character(pieces[[map[[t]]]])) else rep("", nrow(pieces))
  if (!nzchar(map[[key]] %||% "")) stop("Choose the column with the bag number.", call. = FALSE)
  if (!nzchar(map$RAWMATERIAL %||% "") || !nzchar(map$CATEGORY %||% "")) stop("Choose the raw material and category columns.", call. = FALSE)
  bag <- get(key); raw <- get("RAWMATERIAL"); cat <- get("CATEGORY")
  bag[is.na(bag)] <- ""; raw[is.na(raw)] <- ""; cat[is.na(cat)] <- ""
  ok <- nzchar(bag) & nzchar(raw) & nzchar(cat)
  rep <- list(pieces = nrow(pieces), skipped_blank = sum(!ok))
  bag <- bag[ok]; raw <- raw[ok]; cat <- cat[ok]
  ctxv <- lapply(stats::setNames(s$context$field, s$context$field), function(f) { v <- get(f)[ok]; v[is.na(v)] <- ""; v })
  rep$unknown_raw <- sort(setdiff(unique(raw), s$raw$code))
  rep$unknown_cat <- sort(setdiff(unique(cat), s$cats$code))
  bags <- unique(bag)
  conflicts <- list()
  out <- data.frame(stats::setNames(list(bags), key), stringsAsFactors = FALSE, check.names = FALSE)
  for (f in setdiff(s$context$field, key)) {
    vals <- tapply(ctxv[[f]], bag, function(v) unique(v[nzchar(v)]))
    out[[f]] <- vapply(bags, function(b) (vals[[b]] %||% "")[1] %||% "", "")
    multi <- names(vals)[vapply(vals, length, 1L) > 1]
    for (b in multi) conflicts[[length(conflicts) + 1]] <- data.frame(bag = b, field = f, values = paste(vals[[b]], collapse = " / "), stringsAsFactors = FALSE)
  }
  rep$conflicts <- if (length(conflicts)) do.call(rbind, conflicts) else data.frame(bag = character(), field = character(), values = character())
  tab <- table(factor(bag, levels = bags), paste0(raw, "\001", cat))
  for (cn in colnames(tab)) {
    p <- strsplit(cn, "\001", fixed = TRUE)[[1]]
    out[[count_col(p[1], p[2])]] <- as.character(as.integer(tab[, cn]))
  }
  rep$bags <- length(bags); rep$imported_pieces <- sum(ok)
  rep$new_values <- list()
  for (f in setdiff(s$context$field, key)) if (identical(s$context$type[s$context$field == f], "list"))
    rep$new_values[[f]] <- sort(setdiff(unique(out[[f]][nzchar(out[[f]])]), list_options(s, f)))
  list(bags = out, report = rep)
}

# Put imported bags into the current table. mode for bags already there:
# "skip", "replace" or "add".
merge_imported <- function(df, imp, s, mode = c("skip", "replace", "add"), user = "") {
  mode <- match.arg(mode); key <- key_field(s); n <- c(added = 0, replaced = 0, added_to = 0, skipped = 0)
  for (i in seq_len(nrow(imp))) {
    rec <- as.list(imp[i, , drop = FALSE]); rec$ANALYST <- user
    exists <- length(find_bag(df, key, rec[[key]])) > 0
    if (!exists) { df <- op_save_bag(df, rec, s, "new"); n["added"] <- n["added"] + 1 }
    else if (mode == "skip") n["skipped"] <- n["skipped"] + 1
    else if (mode == "replace") { df <- op_save_bag(df, rec, s, "replace"); n["replaced"] <- n["replaced"] + 1 }
    else { df <- op_save_bag(df, rec, s, "add"); n["added_to"] <- n["added_to"] + 1 }
  }
  attr(df, "merge_counts") <- n
  df
}

# Bag weights and notes from a table (CSV or a spreadsheet sheet).
import_weights <- function(df, tbl, s, bagcol, weightcol = "", notescol = "", overwrite = FALSE) {
  key <- key_field(s); b <- trimws(as.character(tbl[[bagcol]])); b[is.na(b)] <- ""
  w <- if (nzchar(weightcol)) as_weight(tbl[[weightcol]]) else rep(NA_real_, nrow(tbl))
  nt <- if (nzchar(notescol)) trimws(ifelse(is.na(tbl[[notescol]]), "", as.character(tbl[[notescol]]))) else rep("", nrow(tbl))
  bad_w <- if (nzchar(weightcol)) !blank(tbl[[weightcol]]) & is.na(w) else rep(FALSE, nrow(tbl))
  matched <- 0; unmatched <- character(); set_w <- 0; set_n <- 0; dups <- unique(b[duplicated(b) & nzchar(b)])
  for (i in seq_along(b)) {
    if (!nzchar(b[i])) next
    h <- find_bag(df, key, b[i])
    if (!length(h)) { unmatched <- c(unmatched, b[i]); next }
    matched <- matched + 1
    if (!is.na(w[i]) && (overwrite || blank(df$WEIGHT[h]))) { df$WEIGHT[h] <- fmt_weight(w[i]); set_w <- set_w + 1 }
    if (nzchar(nt[i]) && (overwrite || blank(df$NOTES[h]))) { df$NOTES[h] <- nt[i]; set_n <- set_n + 1 }
  }
  attr(df, "weights_report") <- list(rows = nrow(tbl), matched = matched, unmatched = unique(unmatched),
                                     weights_set = set_w, notes_set = set_n,
                                     bad_weights = unique(b[bad_w]), duplicate_bags = dups)
  df
}

# A table to bring in: a CSV, or a sheet of an Excel workbook.
read_table_file <- function(name, path, sheet = NULL) {
  if (startsWith(basename(name), "~$"))
    stop(sprintf("this is Excel's temporary lock file (it exists while the workbook is open in Excel). Choose %s instead", sub("^~\\$", "", basename(name))), call. = FALSE)
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading Excel files needs the readxl package: install.packages(\"readxl\")", call. = FALSE)
    # The sheet picked for an earlier file may not exist in this one: use the first sheet then.
    sh <- readxl::excel_sheets(path)
    if (is.null(sheet) || !isTRUE(sheet %in% sh)) sheet <- sh[1]
    as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text"), stringsAsFactors = FALSE)
  } else read_csv_strict(path)
}
excel_sheets_of <- function(name, path) {
  if (tolower(tools::file_ext(name)) %in% c("xlsx", "xls") && requireNamespace("readxl", quietly = TRUE))
    readxl::excel_sheets(path) else NULL
}

# ---- matching the schema ----------------------------------------------------
# Counts and records add up together where they use the same names and codes:
# bag fields and category attributes named like questions of the schema, raw
# materials and attribute values with the schema's codes. schema_match() says
# what matches; the functions after it change a name or code everywhere it's
# used, in the setup and, where needed, in the counts file.

schema_match <- function(s, sch) {
  qs <- sch$fields %||% character(); opts <- sch$OPTS %||% list()
  used <- c(s$context$field, s$attrs)
  fields <- data.frame(name = s$context$field, label = s$context$label, ok = s$context$field %in% qs,
                       key = yes(s$context$key), stringsAsFactors = FALSE)
  raw_opts <- if ("RAWMATERIAL" %in% qs) opts$RAWMATERIAL %||% character() else character()
  raws <- data.frame(code = s$raw$code, label = s$raw$label, ok = s$raw$code %in% raw_opts, stringsAsFactors = FALSE)
  attrs <- lapply(s$attrs, function(a) {
    vals <- unique(s$cats[[a]][nzchar(s$cats[[a]])])
    o <- if (a %in% qs) opts[[a]] %||% character() else character()
    list(name = a, ok = a %in% qs, has_options = length(o) > 0,
         values = data.frame(value = vals, ok = if (length(o)) vals %in% o else rep(TRUE, length(vals)), stringsAsFactors = FALSE))
  })
  list(fields = fields, raws = raws, has_raw = length(raw_opts) > 0, raw_options = raw_opts,
       raw_missing = setdiff(raw_opts, s$raw$code), attrs = attrs,
       free = setdiff(qs, c(used, "RAWMATERIAL", "DATEOFDATAENTRY", "SCHEMAVERSION")),
       n_fields = sum(!fields$ok & !fields$key), n_raw = if (length(raw_opts)) sum(!raws$ok) else 0L,
       n_attrs = sum(vapply(attrs, function(x) !x$ok, logical(1))),
       n_values = sum(vapply(attrs, function(x) if (x$ok) sum(!x$values$ok) else 0L, integer(1))))
}

# The counts file with a bag field renamed. A column of that name that already
# has values is never written over.
rename_bag_field_data <- function(df, from, to) {
  if (identical(from, to)) return(df)
  if (to %in% names(df) && any(!blank(df[[to]]))) stop(sprintf("The counts file already has values in a column called %s.", to), call. = FALSE)
  df[[to]] <- NULL
  names(df)[names(df) == from] <- to
  df
}
rename_bag_field_setup <- function(s, from, to) {
  if (to %in% c(s$context$field, s$attrs, COUNTS_RESERVED)) stop(sprintf("%s is already used in the setup.", to), call. = FALSE)
  s$context$field[s$context$field == from] <- to
  s
}

# The counts file with raw material `from` called `to`: its count and weight
# columns are renamed, or added to those of `to` when that's a row already.
rename_raw_data <- function(df, s, from, to) {
  if (identical(from, to)) return(df)
  num_add <- function(a, b, weight = FALSE) {
    if (weight) { x <- as_weight(a); y <- as_weight(b)
      ifelse(is.na(x) & is.na(y), NA_character_, fmt_weight(ifelse(is.na(x), 0, x) + ifelse(is.na(y), 0, y))) }
    else { n <- as_count(a) + as_count(b); ifelse(n > 0, as.character(n), NA_character_) }
  }
  pairs <- c(stats::setNames(count_col(to, s$cats$code), count_col(from, s$cats$code)),
             stats::setNames(weight_col(to), weight_col(from)))
  for (old in names(pairs)) {
    new <- pairs[[old]]
    if (!old %in% names(df)) next
    if (new %in% names(df)) df[[new]] <- num_add(df[[new]], df[[old]], weight = startsWith(old, "W__"))
    else df[[new]] <- df[[old]]
    df[[old]] <- NULL
  }
  df
}
rename_raw_setup <- function(s, from, to, label = to) {
  if (to %in% s$raw$code) s$raw <- s$raw[s$raw$code != from, , drop = FALSE]
  else { i <- which(s$raw$code == from); s$raw$code[i] <- to; s$raw$label[i] <- label }
  rownames(s$raw) <- NULL
  s
}
rename_attr_setup <- function(s, from, to) {
  if (to %in% c(names(s$cats), s$context$field, COUNTS_RESERVED)) stop(sprintf("%s is already used in the setup.", to), call. = FALSE)
  names(s$cats)[names(s$cats) == from] <- to
  s$attrs[s$attrs == from] <- to
  s
}
change_attr_value_setup <- function(s, attr, from, to) {
  hit <- s$cats[[attr]] == from
  s$cats[[attr]][hit] <- to
  s
}
add_raws_setup <- function(s, codes, labels = codes) {
  new <- setdiff(codes, s$raw$code)
  if (!length(new)) return(s)
  s$raw <- rbind(s$raw, data.frame(code = new, label = unname(labels[match(new, codes)]), stringsAsFactors = FALSE)[, names(s$raw), drop = FALSE])
  s
}

# The likely match for a name or code among the schema's: the same apart from
# capitals and punctuation, or the only one that contains it or is contained
# in it (Indet and Indeterminate). "" when there's no single likely match.
suggest_match <- function(x, choices) {
  if (!length(choices)) return("")
  n <- function(v) gsub("[^a-z0-9]", "", tolower(v))
  hit <- choices[n(choices) == n(x)]
  if (length(hit) == 1) return(hit)
  if (nchar(n(x)) < 3) return("")
  hit <- choices[nchar(n(choices)) >= 3 & (startsWith(n(choices), n(x)) | startsWith(n(x), n(choices)))]
  if (length(hit) == 1) return(hit)
  hit <- choices[nchar(n(choices)) >= 3 & (grepl(n(x), n(choices), fixed = TRUE) | vapply(n(choices), function(cc) grepl(cc, n(x), fixed = TRUE), TRUE))]
  if (length(hit) == 1) hit else ""
}
