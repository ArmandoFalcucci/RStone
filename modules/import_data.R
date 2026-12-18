# modules/import_data.R
# Bringing an existing dataset into RStone: from E5 (its JSON database), E4
# (.dbf), or a spreadsheet (.csv, .xlsx). The columns are matched to the
# questions of the active schema, problems are listed before anything is
# written, and the records go into a NEW data file, so nothing existing is
# changed.

IMPORT_TYPES <- c(".csv", ".txt", ".tsv", ".xlsx", ".xls", ".json", ".dbf")

# Text that isn't valid UTF-8 (older Windows files) is read as Windows-1252.
.to_utf8 <- function(x) {
  x <- as.character(x)
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], from = "windows-1252", to = "UTF-8", sub = "?")
  x
}
.chr_frame <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  for (n in names(df)) {
    v <- df[[n]]
    v <- if (inherits(v, "Date")) format(v, "%Y-%m-%d")
         else if (inherits(v, "POSIXt")) format(v, "%Y-%m-%d %H:%M:%S")
         else if (is.numeric(v)) format_import_number(v)
         else as.character(v)
    v <- trimws(.to_utf8(v)); v[is.na(v)] <- ""
    df[[n]] <- v
  }
  names(df) <- trimws(.to_utf8(names(df)))
  df
}
# Numbers read as numbers (from .dbf or .xlsx) are written without trailing
# zeros or scientific notation: 12.5, not 12.50 or 1.25e+01.
format_import_number <- function(v) {
  out <- ifelse(is.na(v), "", formatC(v, digits = 15, format = "fg", flag = "#"))
  out <- sub("\\.?0+$", "", sub("^\\s+", "", out))
  out[out == "-0"] <- "0"
  out
}

# E5 keeps its records in a TinyDB JSON file: {"<table>": {"1": {...}, "2": {...}}}.
# The table named in the schema (TABLE=) is used if it's there, else the largest.
# A plain JSON array of records (such as RStone's own .json copy) also works.
read_e5_json <- function(path, table = NULL) {
  j <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  rec_list <- NULL; used <- NULL
  if (is.list(j) && is.null(names(j))) {
    rec_list <- j; used <- "records"
  } else if (is.list(j)) {
    tables <- Filter(function(t) is.list(t) && length(t) && all(vapply(t, is.list, logical(1))), j)
    if (!length(tables)) stop("No table of records was found in this JSON file.")
    used <- if (!is.null(table) && table %in% names(tables)) table
            else names(tables)[which.max(vapply(tables, length, integer(1)))]
    rec_list <- unname(tables[[used]])
  }
  if (!length(rec_list)) stop("The JSON file has no records.")
  cols <- unique(unlist(lapply(rec_list, names)))
  df <- as.data.frame(lapply(stats::setNames(cols, cols), function(cn)
    vapply(rec_list, function(r) { v <- r[[cn]]; if (is.null(v) || !length(v)) "" else paste(as.character(unlist(v)), collapse = ";") },
           character(1))), stringsAsFactors = FALSE, check.names = FALSE)
  attr(df, "source") <- if (identical(used, "records")) "JSON records" else sprintf("E5 database, table '%s'", used)
  df
}

# A delimited text file: comma, semicolon (European Excel) or tab, guessed from
# the first line; UTF-8, or Windows-1252 for files saved by older programs.
read_import_csv <- function(path) {
  raw <- readBin(path, "raw", n = min(file.size(path), 2e6))
  enc <- if (validUTF8(rawToChar(raw[raw != as.raw(0)]))) "UTF-8" else "windows-1252"
  first <- readLines(path, n = 1, warn = FALSE, encoding = if (enc == "UTF-8") "UTF-8" else "latin1")
  delim <- c(",", ";", "\t")[which.max(c(lengths(regmatches(first, gregexpr(",", first))),
                                         lengths(regmatches(first, gregexpr(";", first))),
                                         lengths(regmatches(first, gregexpr("\t", first)))))]
  df <- readr::read_delim(path, delim = delim, col_types = readr::cols(.default = readr::col_character()),
                          locale = readr::locale(encoding = enc), na = character(), trim_ws = TRUE,
                          show_col_types = FALSE, progress = FALSE)
  attr(df, "source") <- sprintf("text file, separated by %s",
                                c(","= "commas", ";" = "semicolons", "\t" = "tabs")[[delim]])
  df
}

# Reads any supported file into a data frame of text columns.
read_import_file <- function(path, name = basename(path), table = NULL) {
  ext <- tolower(paste0(".", tools::file_ext(name)))
  df <- switch(ext,
    ".csv" = , ".txt" = , ".tsv" = read_import_csv(path),
    ".xlsx" = , ".xls" = {
      if (!requireNamespace("readxl", quietly = TRUE))
        stop("Reading Excel files needs the readxl package: run install.packages(\"readxl\").")
      d <- readxl::read_excel(path, sheet = 1, col_types = "text")
      attr(d, "source") <- "spreadsheet, first sheet"; d },
    ".json" = read_e5_json(path, table),
    ".dbf" = {
      if (!requireNamespace("foreign", quietly = TRUE))
        stop("Reading .dbf files needs the foreign package, which comes with R: reinstall R or run install.packages(\"foreign\").")
      d <- foreign::read.dbf(path, as.is = TRUE)
      attr(d, "source") <- "dBase file (E4)"; d },
    stop(sprintf("RStone can't read %s files. Save the data as .csv or .xlsx, or use E5's JSON database.", ext)))
  src <- attr(df, "source")
  df <- .chr_frame(df)
  keep <- nzchar(names(df)) & !grepl("^\\.\\.\\.[0-9]+$", names(df))     # unnamed spreadsheet columns
  df <- df[, keep, drop = FALSE]
  empty_row <- if (ncol(df)) rowSums(df != "") == 0 else logical(0)
  df <- df[!empty_row, , drop = FALSE]
  attr(df, "source") <- src
  df
}

# Matches columns to the schema's fields, ignoring case and spaces.
match_import <- function(sch, df) {
  key <- function(x) toupper(gsub("[^A-Za-z0-9_]", "", x))
  cols <- names(df); map <- list()
  for (f in sch$fields) {
    hit <- which(key(cols) == key(f))
    if (length(hit)) map[[f]] <- cols[hit[1]]
  }
  date_col <- cols[key(cols) == "DATEOFDATAENTRY"][1]
  list(map = map, date_col = if (is.na(date_col)) NULL else date_col,
       unmatched = setdiff(cols, c(unlist(map), date_col)),
       missing = setdiff(sch$fields, names(map)))
}

# The records as RStone stores them: DATEOFDATAENTRY, the fields in schema
# order, SCHEMAVERSION (the active schema's version, as for new records).
build_import <- function(sch, df, m = match_import(sch, df)) {
  n <- nrow(df)
  out <- data.frame(DATEOFDATAENTRY = if (!is.null(m$date_col)) df[[m$date_col]] else rep("", n),
                    stringsAsFactors = FALSE)
  for (f in sch$fields) out[[f]] <- if (!is.null(m$map[[f]])) df[[m$map[[f]]]] else rep("", n)
  out$SCHEMAVERSION <- rep(sch$version_tag %||% schema_version_tag(sch), n)
  out
}

# What to look at before importing: values that aren't menu options, numbers
# that aren't numbers, missing and duplicate IDs. Nothing is changed: these
# records go in as they are, and Data quality lists them afterwards.
import_problems <- function(sch, out) {
  probs <- list()
  add <- function(field, what, n, examples) probs[[length(probs) + 1]] <<-
    data.frame(Question = field, Problem = what, Records = n, Examples = examples, stringsAsFactors = FALSE)
  show <- function(x) { t <- sort(table(x), decreasing = TRUE)
    paste(sprintf("%s (%d)", names(t)[seq_len(min(4, length(t)))], t[seq_len(min(4, length(t)))]), collapse = ", ") }
  idf <- sch$UNIQUE[1] %||% sch$fields[1]
  if (idf %in% names(out)) {
    ids <- out[[idf]]
    if (any(!nzchar(ids))) add(idf, "No ID", sum(!nzchar(ids)), "")
    dup <- ids[nzchar(ids) & duplicated(ids)]
    if (length(dup)) add(idf, "Same ID on more than one record", sum(ids %in% dup), show(dup))
  }
  for (f in sch$fields) {
    v <- out[[f]]; v <- v[nzchar(v)]; if (!length(v)) next
    type_ <- toupper(sch$TYPES[[f]] %||% "TEXT")
    if (type_ == "MENU" && length(sch$OPTS[[f]])) {
      bad <- v[!v %in% sch$OPTS[[f]]]
      if (length(bad)) add(f, "Not one of the menu's options", length(bad), show(bad))
    } else if (type_ %in% c("NUMERIC", "INSTRUMENT")) {
      bad <- v[is.na(.num_vec(v))]
      if (length(bad)) add(f, "Not a number", length(bad), show(bad))
    }
  }
  if (!length(probs)) return(data.frame(Question = character(0), Problem = character(0),
                                        Records = integer(0), Examples = character(0)))
  do.call(rbind, probs)
}

# A free name for the new data file, next to the others.
import_target_path <- function(name, dir = "data") {
  base <- gsub("[^A-Za-z0-9_-]+", "-", tools::file_path_sans_ext(basename(name)))
  base <- sub("^-+|-+$", "", base); if (!nzchar(base)) base <- "imported"
  p <- file.path(dir, paste0(base, ".csv")); k <- 2
  while (file.exists(p)) { p <- file.path(dir, sprintf("%s-%d.csv", base, k)); k <- k + 1 }
  p
}

# Writes the records to a new file, under the lock, with the JSON copy.
write_import <- function(out, path) {
  if (file.exists(path)) stop(sprintf("%s already exists. Choose another name: an import never writes over a file.", path))
  d <- dirname(path); if (d != "" && !dir.exists(d)) dir.create(d, recursive = TRUE)
  lk <- acquire_lock(path)
  if (!lk$ok) stop(lk$msg)
  on.exit(release_lock(path), add = TRUE)
  res <- write_data_file(tibble::as_tibble(out), path)
  if (!isTRUE(res$ok)) stop(res$msg)
  invisible(res)
}
