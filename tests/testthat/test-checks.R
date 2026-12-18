# tests/testthat/test-checks.R
# Schema problems are found before they break data entry, damaged data
# files are refused, and Data quality's whole-table checks match the
# record-by-record rules.
library(testthat)
source("../../helpers.R")

BASE <- paste("[ID]", "TYPE=TEXT", "REQUIRED=True", "",
              "[BLANK]", "TYPE=MENU", "MENU=Flake,Blade,Core", "", sep = "\n")
probs <- function(extra) build_schema(paste0(BASE, "\n", extra))$problems

test_that("schema mistakes are reported as errors", {
  expect_match(probs("[BLANK]\nTYPE=TEXT")$errors, "defined more than once")
  expect_match(probs("[X]\nTYPE=TEXT\nCONDITION1=BLNK Flake")$errors, "refers to BLNK")
  expect_match(probs("[X]\nTYPE=TEXT\nREQUIRED_IF=BLNK Flake")$errors, "REQUIRED_IF refers to BLNK")
  expect_match(probs("[X]\nTYPE=TEXT\nCONDITION1=BLANK")$errors, "should be a field name then its values")
  expect_match(probs("[X]\nTYPE=NUMERIC\nMIN=abc")$errors, "MIN=abc isn't a number")
  expect_match(probs("[X]\nTYPE=NUMERIC\nMIN=10\nMAX=1")$errors, "larger than MAX")
  expect_match(probs("[X]\nTYPE=TEXT\nPATTERN=^[A-Z(+$")$errors, "isn't a valid regular expression")
  expect_match(probs("[X]\nTYPE=MENU")$errors, "MENU with no options")
  expect_match(probs("[X]\nTYPE=MENU\nMENU_FILE=menus/none.csv")$errors, "menu file menus/none.csv wasn't found")
  expect_match(probs("[MY FIELD]\nTYPE=TEXT")$errors, "can't contain spaces")
  expect_match(probs("[SCHEMAVERSION]\nTYPE=TEXT")$errors, "filled in by RStone")
})

test_that("probable typos are warnings, and a clean schema has none", {
  expect_match(probs("[X]\nTYPE=NUMBERIC")$warnings, "isn't a known type")
  w <- probs("[X]\nTYPE=TEXT\nCONDITION1=BLANK Flakes,Blade")$warnings
  expect_match(w, "uses Flakes, which is not an option of BLANK")
  expect_length(probs("[B]\nTYPE=BOOLEAN\n\n[X]\nTYPE=TEXT\nCONDITION1=B True\nCONDITION2=BLANK NOT Core")$warnings, 0)
  expect_length(probs("[X]\nTYPE=TEXT\nCONDITION1=BLANK Flake")$errors, 0)
})

test_that("the shipped schemas have no problems", {
  for (f in c("../../schemas/default.cfg")) {
    sch <- build_schema(f, dirname(f))
    expect_length(sch$problems$errors, 0)
    expect_length(sch$problems$warnings, 0)
  }
})

test_that("check_schema refuses errors and lists every one", {
  bad <- paste0(BASE, "\n[X]\nTYPE=TEXT\nCONDITION1=BLNK Flake\n\n[Y]\nTYPE=NUMERIC\nMIN=a")
  err <- tryCatch(check_schema(bad), error = conditionMessage)
  expect_match(err, "2 problems")
  expect_match(err, "BLNK"); expect_match(err, "MIN=a")
  expect_equal(check_schema(BASE)$fields, c("ID", "BLANK"))
})

test_that("a semicolon can't cut a field definition short", {
  b <- build_field_block("X", "TEXT", "Prompt; two", help = "a; b", figure = "f.png", figure_caption = "c;d")
  sch <- build_schema(b)
  expect_equal(sch$PROMPTS$X, "Prompt, two")
  expect_equal(sch$HELP$X, "a, b")
  expect_equal(sch$FIGURES$X$caption, "c, d")
  expect_error(build_field_block("X", "MENU", "x", options = c("A;B", "C")), "semicolon")
  expect_error(build_field_block("Edge angle", "TEXT", "x"), "can't contain spaces")
})

# ----- damaged data files -----
write_bytes <- function(b) { p <- tempfile(fileext = ".csv"); writeBin(b, p); p }
good <- charToRaw("ID,X\nA1,1\nA2,\"two, with comma\"\nA3,\"say \"\"hi\"\"\"\n")

test_that("a file RStone wrote reads cleanly", {
  df <- read_data_file(write_bytes(good), c("ID", "X"))
  expect_equal(nrow(df), 3)
  expect_equal(df$X[3], 'say "hi"')
  bom <- c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("ID,X\nA1,Café\n"))
  expect_equal(read_data_file(write_bytes(bom), c("ID", "X"))$X, "Café")
})

test_that("damaged files are refused with a reason", {
  expect_error(read_data_file(write_bytes(c(good, as.raw(0), charToRaw("x\n"))), c("ID", "X")), "NUL")
  expect_error(read_data_file(write_bytes(charToRaw("ID,X\nA1,1\nA2,\"open\nA3,3\n")), c("ID", "X")), "never closed")
  expect_error(read_data_file(write_bytes(charToRaw("ID,X\nA1,1\nA2,2,3\n")), c("ID", "X")), "line 3 can't be read")
  expect_error(read_data_file(write_bytes(c(charToRaw("ID,X\nA1,Caf"), as.raw(0xe9), charToRaw("\n"))), c("ID", "X")), "UTF-8")
})

test_that("a damaged file is never written over", {
  d <- tempfile("dmg"); dir.create(d); owd <- setwd(d); on.exit(setwd(owd))
  dir.create("data"); p <- "data/d.csv"
  writeBin(charToRaw("ID,X\nA1,1\nA2,2,3\n"), p)
  before <- readBin(p, "raw", 100)
  res <- modify_data_file(p, c("ID", "X"), function(df) rbind(df, data.frame(ID = "A9", X = "9")))
  expect_false(res$ok)
  expect_match(res$msg, "nothing was changed")
  expect_identical(readBin(p, "raw", 100), before)
})

# ----- Data quality: whole-table checks equal the record-by-record rules -----
DQ <- paste(
  "[ID]", "TYPE=TEXT", "REQUIRED=True", "",
  "[MAT]", "TYPE=MENU", "MENU=FLT,OTH", "",
  "[MATOTHER]", "TYPE=TEXT", "CONDITION1=MAT OTH", "REQUIRED_IF=MAT OTH", "",
  "[KIND]", "TYPE=MENU", "MENU=Flake,Core,Chunk", "",
  "[NOTE]", "TYPE=TEXT", "REQUIRED=True", "CONDITION1=KIND NOT Core OR", "CONDITION2=MAT OTH", "",
  "[L]", "TYPE=NUMERIC", "", "[W]", "TYPE=NUMERIC", "CHECK1=W <= L | wide", "CHECK2=W != 0", "",
  "[T]", "TYPE=TEXT", "CHECK1=T = 'ok' | text check", sep = "\n")

test_that("whole-table soft checks match eval_check record by record", {
  sch <- build_schema(DQ); set.seed(1); n <- 400
  pick <- function(x) sample(x, n, TRUE)
  df <- data.frame(ID = paste0("A", 1:n), MAT = pick(c("FLT", "OTH", "")), MATOTHER = pick(c("", "x", NA)),
                   KIND = pick(c("Flake", "Core", "Chunk", "")), NOTE = pick(c("", "n")),
                   L = pick(c("10", "5,5", "", "abc", " 7 ")), W = pick(c("6", "8,0", "0", "", "x")),
                   T = pick(c("ok", " ok ", "no", "")), stringsAsFactors = FALSE)
  slow <- do.call(rbind, lapply(seq_len(n), function(i) {
    f <- failed_checks_all(sch, as.list(df[i, , drop = FALSE]))
    if (length(f)) do.call(rbind, lapply(f, function(r) data.frame(row = i, owner = r$owner, left = r$left, right = r$right)))
  }))
  fast <- failed_checks_frame(sch, df)
  expect_gt(nrow(fast), 50)
  expect_equal(unname(as.matrix(fast[, c("row", "owner", "left", "right")])),
               unname(as.matrix(slow)))
})

test_that("required_missing matches the record-by-record rule, including old schema versions", {
  sch <- build_schema(DQ); set.seed(2); n <- 300
  df <- data.frame(ID = paste0("A", 1:n), MAT = sample(c("FLT", "OTH", ""), n, TRUE), MATOTHER = "",
                   KIND = sample(c("Flake", "Core", ""), n, TRUE), NOTE = "",
                   SCHEMAVERSION = sample(c("", "1@old", "1@new"), n, TRUE), stringsAsFactors = FALSE)
  hist <- tempfile("hist"); dir.create(hist)
  jsonlite::write_json(list(fields = c("ID", "MAT", "KIND")), file.path(hist, "s@old.json"))
  jsonlite::write_json(list(fields = sch$fields), file.path(hist, "s@new.json"))
  SCHEMA_HISTORY_DIR <<- hist
  rm(list = ls(.schema_fields_cache), envir = .schema_fields_cache)
  for (f in c("MATOTHER", "NOTE", "ID")) {
    miss <- which(!nzchar(df[[f]]))
    slow <- miss[vapply(miss, function(i) {
      vals <- as.list(df[i, , drop = FALSE])
      old <- schema_fields_for_tag(vals$SCHEMAVERSION)
      if (!is.null(old) && !(f %in% old)) return(FALSE)
      (!length(sch$CONDS[[f]]) || eval_conds(sch$CONDS[[f]], vals)) && field_is_required(f, vals, sch)
    }, logical(1))]
    expect_identical(required_missing(sch, df, f, miss), slow)
  }
  # records entered before NOTE existed are never flagged for it
  flagged <- required_missing(sch, df, "NOTE", seq_len(n))
  expect_false(any(df$SCHEMAVERSION[flagged] == "1@old"))
})

test_that("questions left blank are counted only where the question applied", {
  sch <- build_schema(paste0(DQ, "\n\n[REMARK]\nTYPE=NOTE")); set.seed(3); n <- 300
  df <- data.frame(ID = paste0("A", 1:n), MAT = sample(c("FLT", "OTH", ""), n, TRUE),
                   MATOTHER = sample(c("", "x", NA), n, TRUE), KIND = sample(c("Flake", "Core", ""), n, TRUE),
                   NOTE = sample(c("", "n"), n, TRUE), L = "", W = "", T = "", REMARK = "",
                   SCHEMAVERSION = sample(c("", "1@old", "1@new"), n, TRUE), stringsAsFactors = FALSE)
  hist <- tempfile("hist"); dir.create(hist)
  jsonlite::write_json(list(fields = c("ID", "MAT", "KIND")), file.path(hist, "s@old.json"))
  jsonlite::write_json(list(fields = sch$fields), file.path(hist, "s@new.json"))
  SCHEMA_HISTORY_DIR <<- hist
  rm(list = ls(.schema_fields_cache), envir = .schema_fields_cache)
  b <- dq_blank_summary(sch, df, df$ID)
  expect_false("REMARK" %in% b$field)              # notes are never counted
  for (f in c("MATOTHER", "NOTE", "MAT")) {
    asked <- vapply(seq_len(n), function(i) {
      vals <- as.list(df[i, , drop = FALSE]); v <- df[[f]][i]
      if (!is.na(v) && nzchar(v)) return(TRUE)      # answered counts as asked
      old <- schema_fields_for_tag(vals$SCHEMAVERSION)
      if (!is.null(old) && !(f %in% old)) return(FALSE)
      !length(sch$CONDS[[f]]) || eval_conds(sch$CONDS[[f]], vals)
    }, logical(1))
    filled <- !is.na(df[[f]]) & nzchar(df[[f]])
    r <- b[b$field == f, ]
    expect_equal(r$asked, sum(asked))
    expect_equal(r$answered, sum(asked & filled))
    expect_identical(r$blank_ids[[1]], df$ID[asked & !filled])
  }
  # a question added after a record was entered is not counted as blank there
  expect_false(any(df$SCHEMAVERSION[match(b$blank_ids[[which(b$field == "NOTE")]], df$ID)] == "1@old"))
  # an empty table gives no blanks
  e <- dq_blank_summary(sch, df[0, ], character(0))
  expect_true(all(e$asked == 0))
})

test_that("measurement summary gives the range and the records far from the rest", {
  sch <- build_schema(DQ)
  df <- data.frame(ID = paste0("A", 1:8), L = c("10", "11", "12", "12,5", "13", "", "abc", "95"),
                   W = "", stringsAsFactors = FALSE)
  m <- dq_measure_summary(sch, df, df$ID)
  L <- m[m$field == "L", ]
  expect_equal(L$n, 6); expect_equal(L$min, 10); expect_equal(L$max, 95); expect_equal(L$median, 12.25)
  expect_identical(L$out_ids[[1]], "A8"); expect_equal(L$out_vals[[1]], 95)
  expect_equal(m$n[m$field == "W"], 0)
  # fewer than 4 values: no outliers at all
  m3 <- dq_measure_summary(sch, df[c(1, 2, 8), ], df$ID[c(1, 2, 8)])
  expect_length(m3$out_ids[[which(m3$field == "L")]], 0)
  # furthest first
  df2 <- data.frame(ID = paste0("B", 1:10), L = c(1, 10:16, 40, 90), W = "", stringsAsFactors = FALSE)
  o <- dq_measure_summary(sch, df2, df2$ID)$out_ids[[1]]
  expect_identical(o, c("B10", "B9", "B1"))
})

test_that("a check with IF runs only on records where the IF holds", {
  sch <- build_schema(paste("[RStone]", "VERSION=1", "",
    "[CLASS]", "TYPE=MENU", "MENU=CompFlake,FlakeFrag,Core", "",
    "[PORTION]", "TYPE=MENU", "MENU=Complete,Proximal,Distal",
    "CHECK1=PORTION = 'Complete' IF CLASS = 'CompFlake' | A complete flake should have Portion = Complete",
    "", "[LENGTH]", "TYPE=NUMERIC", "CHECK1=LENGTH <= 100 IF CLASS != 'Core'", sep = "\n"))
  ck <- sch$CHECKS$PORTION[[1]]
  expect_equal(ck$when$left, "CLASS")
  expect_equal(ck$message, "A complete flake should have Portion = Complete")
  expect_equal(sch$CHECKS$LENGTH[[1]]$message, "LENGTH <= 100 is expected when CLASS != 'Core'")
  # the IF holds and the check fails: warned, whichever question is answered second
  bad <- list(CLASS = "CompFlake", PORTION = "Proximal")
  expect_length(failed_checks_for(sch, "PORTION", bad), 1)
  expect_length(failed_checks_for(sch, "CLASS", bad), 1)
  expect_equal(check_warning_text(failed_checks_for(sch, "PORTION", bad)[[1]]),
               "A complete flake should have Portion = Complete (Proximal vs Complete).")
  # the IF doesn't hold, or can't be known yet: nothing to warn about
  expect_length(failed_checks_for(sch, "PORTION", list(CLASS = "FlakeFrag", PORTION = "Proximal")), 0)
  expect_length(failed_checks_for(sch, "PORTION", list(CLASS = "", PORTION = "Proximal")), 0)
  expect_length(failed_checks_for(sch, "PORTION", list(CLASS = "CompFlake", PORTION = "Complete")), 0)
  expect_length(failed_checks_for(sch, "LENGTH", list(CLASS = "Core", LENGTH = "150")), 0)
  expect_length(failed_checks_for(sch, "LENGTH", list(CLASS = "FlakeFrag", LENGTH = "150")), 1)
  # the whole-table version gives the same answer record by record
  df <- data.frame(CLASS = c("CompFlake", "CompFlake", "FlakeFrag", "", "Core", "FlakeFrag"),
                   PORTION = c("Proximal", "Complete", "Distal", "Distal", "", ""),
                   LENGTH = c("50", "120", "150", "150", "150", ""), stringsAsFactors = FALSE)
  slow <- do.call(rbind, lapply(seq_len(nrow(df)), function(i) {
    f <- failed_checks_all(sch, as.list(df[i, , drop = FALSE]))
    if (length(f)) data.frame(row = i, owner = vapply(f, `[[`, "", "owner")) else NULL }))
  fast <- failed_checks_frame(sch, df)
  expect_equal(fast$row, slow$row); expect_equal(fast$owner, slow$owner)
  expect_equal(fast$row, c(1, 2, 3))
  # a misspelled field in the IF is caught when the schema is read
  expect_error(build_schema(paste("[RStone]", "VERSION=1", "", "[A]", "TYPE=TEXT",
                                  "CHECK1=A = 'x' IF NOPE = 'y'", sep = "\n")), "unknown field 'NOPE'")
  expect_error(build_schema(paste("[RStone]", "VERSION=1", "", "[A]", "TYPE=TEXT",
                                  "CHECK1=A = 'x' IF what", sep = "\n")), "can't read the check")
})

test_that("a required core question isn't missing on a flake (flakes and cores in one schema)", {
  sch <- build_schema(paste("[RStone]", "VERSION=1", "",
    "[ID]", "TYPE=TEXT", "", "[LITHICARTIFACTCLASS]", "TYPE=MENU", "MENU=Flake,Core", "REQUIRED=True", "",
    "[CORECLASS]", "TYPE=MENU", "MENU=Complete,Fragment", "REQUIRED=True", "CONDITION1=LITHICARTIFACTCLASS Core", "",
    "[PLATFORM]", "TYPE=MENU", "MENU=Plain,Faceted", "REQUIRED=True", "CONDITION1=LITHICARTIFACTCLASS Flake", sep = "\n"))
  df <- data.frame(ID = c("F1", "C1", "F2", "C2"), LITHICARTIFACTCLASS = c("Flake", "Core", "Flake", "Core"),
                   CORECLASS = c("", "Complete", "", ""), PLATFORM = c("Plain", "", "", ""), stringsAsFactors = FALSE)
  expect_identical(required_missing(sch, df, "CORECLASS", which(!nzchar(df$CORECLASS))), 4L)   # only core C2
  expect_identical(required_missing(sch, df, "PLATFORM", which(!nzchar(df$PLATFORM))), 3L)     # only flake F2
})

test_that("a pattern refuses .3 and says why in words", {
  sch <- build_schema(paste0(BASE, "\n[MASS]\nTYPE=NUMERIC\nPATTERN=^[0-9]+([.][0-9]+)?$\n",
                             "PATTERN_MESSAGE=Write the number in full: 0.3, not .3\n",
                             "[CODE]\nTYPE=TEXT\nPATTERN=^[A-Z]+$\n"))
  expect_length(sch$problems$errors, 0)
  for (ok in c("0.3", "12", "12.5")) expect_null(validate_value("MASS", ok, sch))
  for (bad in c(".3", "3."))
    expect_equal(validate_value("MASS", bad, sch), "Write the number in full: 0.3, not .3")
  # a decimal comma is turned into a point before the check
  expect_null(validate_value("MASS", normalise_number("0,3"), sch))
  expect_match(validate_value("MASS", normalise_number(",3"), sch), "not .3")
  # without a message, the pattern itself
  expect_match(validate_value("CODE", "ab", sch), "Doesn't match pattern: \\^\\[A-Z\\]")
  # the message doesn't start a new schema version; the pattern does
  plain <- build_schema(paste0(BASE, "\n[MASS]\nTYPE=NUMERIC\nPATTERN=^[0-9]+([.][0-9]+)?$\n[CODE]\nTYPE=TEXT\nPATTERN=^[A-Z]+$\n"))
  expect_equal(schema_fingerprint(plain), schema_fingerprint(sch))
  # a message with no pattern is a mistake
  expect_match(probs("[X]\nTYPE=TEXT\nPATTERN_MESSAGE=Write it in capitals")$errors, "no PATTERN= here")
  expect_null(build_schema(paste0(BASE, "\n[X]\nTYPE=TEXT\nPATTERN_MESSAGE=Write it in capitals"))$PATTERN$X)
  # a caption without a figure isn't read as the figure's file
  expect_null(build_schema(paste0(BASE, "\n[X]\nTYPE=TEXT\nFIGURE_CAPTION=After Smith 2001"))$FIGURES$X)
})

test_that("the field editor writes and keeps a pattern message", {
  b <- build_field_block("MASS", "NUMERIC", "Mass (g)", pattern = "^[0-9]+([.][0-9]+)?$",
                         pattern_message = "Write 0.3,\nnot .3; please")
  expect_match(b, "PATTERN_MESSAGE=Write 0.3, not .3, please", fixed = TRUE)
  expect_false(grepl("PATTERN_MESSAGE", build_field_block("M", "NUMERIC", "M", pattern_message = "x")))
  expect_false(any(grepl("PATTERN_MESSAGE", unmanaged_block_lines(b))))
})

test_that("the example data follow the example schema", {
  sch <- build_schema("../../schemas/default.cfg", "../../schemas")
  expect_length(sch$problems$errors, 0)
  d <- read.csv("../../examples/example-data.csv", colClasses = "character", na.strings = "")
  expect_true(all(d$SCHEMAVERSION == schema_version_tag(sch)))
  bad <- unlist(lapply(sch$fields, function(f) if (f %in% names(d))
    Filter(Negate(is.null), lapply(d[[f]], function(v) validate_value(f, v, sch)))))
  expect_length(bad, 0)
})
