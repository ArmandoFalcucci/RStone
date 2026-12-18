# tests/testthat/test-schema-format.R
# Schema format extensions (codes/labels/definitions, HELP, quoted menus,
# version), provenance, codebook / data package, and XLSForm import.
library(testthat)
library(readr)
library(jsonlite)
source("../../helpers.R")
source("../../modules/codebook.R")
source("../../modules/xlsform.R")

tmp_schema_dir <- function() { d <- tempfile("sch_"); dir.create(file.path(d, "menus"), recursive = TRUE); d }

test_that("plain MENU lists work exactly as before", {
  sch <- build_schema("[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU=Chert, Quartz ,Flint")
  expect_equal(sch$OPTS$RM, c("Chert", "Quartz", "Flint"))
  expect_null(sch$LABELS$RM)
  expect_equal(opt_label(sch, "RM", "Quartz"), "Quartz")
})

test_that("quoted menu options can contain commas", {
  sch <- build_schema('[ID]\nTYPE=TEXT\n[C]\nTYPE=MENU\nMENU=Complete,"Proximal, nearly complete",Distal')
  expect_equal(sch$OPTS$C, c("Complete", "Proximal, nearly complete", "Distal"))
})

test_that("a duplicated menu option is reported", {
  expect_error(build_schema("[ID]\nTYPE=TEXT\n[C]\nTYPE=MENU\nMENU=A,B,A"), "listed twice")
})

test_that("menu files with code,label,definition give labels and definitions", {
  d <- tmp_schema_dir()
  writeLines(c("code,label,definition", 'CHT,Chert,"Fine-grained, siliceous rock"', "QZ,Quartz,"),
             file.path(d, "menus", "RM.csv"))
  sch <- build_schema("[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU_FILE=menus/RM.csv\nHELP=Dominant material",
                      schema_dir = d)
  expect_equal(sch$OPTS$RM, c("CHT", "QZ"))                 # codes are what's stored
  expect_equal(opt_label(sch, "RM", c("QZ", "CHT", "XX")), c("Quartz", "Chert", "XX"))
  expect_equal(opt_def(sch, "RM", "CHT"), "Fine-grained, siliceous rock")
  expect_equal(opt_def(sch, "RM", "QZ"), "")
  expect_equal(unname(opt_choices(sch, "RM")), c("CHT", "QZ"))
  expect_equal(names(opt_choices(sch, "RM")), c("Chert", "Quartz"))
  expect_equal(sch$HELP$RM, "Dominant material")
  expect_equal(validate_value("RM", "CHT", sch), NULL)
  expect_match(validate_value("RM", "Chert", sch), "Not a valid option")
  df <- data.frame(ID = c("a", "b"), RM = c("QZ", NA))
  expect_equal(apply_labels(df, sch)$RM, c("Quartz", NA))
})

test_that("old one-per-line menu files still work", {
  d <- tmp_schema_dir()
  writeLines(c("Chert", "", "Quartz, white"), file.path(d, "menus", "old.txt"))
  sch <- build_schema("[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU_FILE=menus/old.txt", schema_dir = d)
  expect_equal(sch$OPTS$RM, c("Chert", "Quartz, white"))
})

test_that("the editor's code | label | definition lines round-trip", {
  d <- tmp_schema_dir()
  od <- parse_option_lines("CHT | Chert | Fine-grained\nQZ | Quartz\nFLT")
  expect_equal(od$code, c("CHT", "QZ", "FLT"))
  expect_equal(od$label, c("Chert", "Quartz", "FLT"))
  mf <- write_menu_file("RM", od, schema_dir = d)
  sch <- build_schema(sprintf("[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU_FILE=%s", mf), schema_dir = d)
  expect_equal(format_option_lines(sch, "RM"), "CHT | Chert | Fine-grained\nQZ | Quartz\nFLT | FLT")
})

test_that("editing a field keeps keys the editor doesn't show", {
  blk <- "[RM]\nTYPE=MENU\nMENU=A,B\nREQUIRED_IF=ID x\nUNIQUE=True\nCONDITION1=ID y\n; keep this note"
  expect_equal(unmanaged_block_lines(blk), c("REQUIRED_IF=ID x", "UNIQUE=True", "; keep this note"))
  out <- build_field_block("RM", "MENU", "Raw", options = c("A", "B, c"), help = "Use; the lens",
                           extra_lines = unmanaged_block_lines(blk))
  expect_match(out, 'MENU=A,"B, c"', fixed = TRUE)
  expect_match(out, "HELP=Use, the lens", fixed = TRUE)   # ; becomes a comma
  expect_match(out, "REQUIRED_IF=ID x", fixed = TRUE)
})

test_that("schema version tag changes with meaning, not with comments", {
  a <- build_schema("[RStone]\nVERSION=2\n[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU=A,B")
  b <- build_schema("; a comment\n[RStone]\nVERSION=2\n\n[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU=A, B")
  c <- build_schema("[RStone]\nVERSION=2\n[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU=A,B,C")
  expect_equal(schema_version_tag(a), schema_version_tag(b))
  expect_false(identical(schema_version_tag(a), schema_version_tag(c)))
  expect_match(schema_version_tag(a), "^2@[0-9a-f]{8}$")
})

test_that("each schema version is archived once", {
  old <- setwd(tempdir()); on.exit(setwd(old))
  unlink("schemas/history", recursive = TRUE)
  sch <- build_schema("[ID]\nTYPE=TEXT\n[RM]\nTYPE=MENU\nMENU=A,B")
  tag <- archive_schema(sch); archive_schema(sch)
  expect_equal(length(list.files("schemas/history", pattern = "\\.json$")), 1)
  snap <- fromJSON(list.files("schemas/history", full.names = TRUE, pattern = "json$")[1])
  expect_equal(snap$schema_version, tag)
})

test_that("conditions are described in plain language", {
  sch <- build_schema(paste0("[ID]\nTYPE=TEXT\n[A]\nTYPE=MENU\nMENU=x,y\n[B]\nTYPE=MENU\nMENU=p,q\n",
                             "[C]\nTYPE=TEXT\nCONDITION1=A x OR\nCONDITION2=A y\nCONDITION3=B NOT q"))
  expect_equal(condition_text(sch$CONDS$C, sch), "(A is x or A is y) and B is not q")
})

test_that("codebook and data package describe the data", {
  d <- tmp_schema_dir()
  writeLines(c("code,label,definition", "flk,Flake,Removal with a bulb", "cor,Core,"),
             file.path(d, "menus", "B.csv"))
  sch <- build_schema(paste0("[RStone]\nVERSION=1\n[ID]\nTYPE=TEXT\nUNIQUE=True\n",
                             "[B]\nTYPE=MENU\nMENU_FILE=menus/B.csv\n[L]\nTYPE=NUMERIC\nMIN=0\nMAX=100"),
                      schema_dir = d)
  df <- data.frame(DATEOFDATAENTRY = "2026-12-02 10:00:00", ID = c("a", "b", "c"),
                   B = c("flk", "flk", "cor"), L = c("12.5", "40", NA), stringsAsFactors = FALSE)
  html <- codebook_html(sch, df, site = "Test")
  expect_match(html, "Removal with a bulb", fixed = TRUE)
  expect_match(html, "<td class='n'>2</td>", fixed = TRUE)      # two flakes counted
  dp <- datapackage_descriptor(sch, df, site = "Test")
  f <- setNames(dp$resources[[1]]$schema$fields, vapply(dp$resources[[1]]$schema$fields, `[[`, "", "name"))
  expect_equal(f$B$constraints$enum, list("flk", "cor"))
  expect_equal(f$B$categories[[1]]$label, "Flake")
  expect_equal(f$L$type, "number")
  expect_equal(f$L$constraints$maximum, 100)
  expect_equal(f$DATEOFDATAENTRY$type, "datetime")
  expect_equal(dp$resources[[1]]$schema$primaryKey, "ID")
  # data that breaks the schema relaxes the constraint instead of producing an invalid package
  df$B[3] <- "legacy"; df$L[2] <- "n/a"
  dp2 <- datapackage_descriptor(sch, df, site = "Test")
  f2 <- setNames(dp2$resources[[1]]$schema$fields, vapply(dp2$resources[[1]]$schema$fields, `[[`, "", "name"))
  expect_null(f2$B$constraints$enum)
  expect_equal(f2$L$type, "string")
  zp <- tempfile(fileext = ".zip")
  write_data_package(zp, sch, df, site = "Test", data_file = "data/test.csv")
  expect_setequal(zip::zip_list(zp)$filename, c("codebook.html", "datapackage.json", "data/test.csv"))
})

test_that("XLSForm relevant expressions become RStone conditions", {
  nm <- list(a = "A", b = "B", c = "C")
  expect_equal(relevant_to_conditions("${a} = 'x'", nm)$lines, "CONDITION1=A x")
  expect_equal(relevant_to_conditions("${a}='x' or ${a}='y'", nm)$lines, "CONDITION1=A x,y")
  expect_equal(relevant_to_conditions("(${a} = 'x' or ${b} = 'y') and ${c} != 'z'", nm)$lines,
               c("CONDITION1=A x OR", "CONDITION2=B y", "CONDITION3=C NOT z"))
  expect_equal(relevant_to_conditions("selected(${a}, 'x') and not(selected(${b}, 'y'))", nm)$lines,
               c("CONDITION1=A x", "CONDITION2=B NOT y"))
  expect_false(relevant_to_conditions("${a} = 'x' and ${b} = 'y' or ${c} = 'z'", nm)$ok)
  expect_false(relevant_to_conditions("${a} > 3", nm)$ok)
  expect_false(relevant_to_conditions("${zz} = 'x'", nm)$ok)
  expect_equal(constraint_to_keys(". >= 0 and . <= 500")$lines, c("MIN=0", "MAX=500"))
  expect_equal(constraint_to_keys("regex(., '^[A-Z]+$')")$lines, "PATTERN=^[A-Z]+$")
})

test_that("the example XLSForm imports into a working schema", {
  skip_if_not_installed("readxl")
  res <- xlsform_to_cfg("../../examples/lithic-form-xlsform-example.xlsx")
  d <- tmp_schema_dir()
  sch <- build_schema(save_imported_schema(res, d), schema_dir = d)
  expect_equal(sch$fields[1], "SPECIMEN_ID")
  expect_equal(sch$UNIQUE, "SPECIMEN_ID")
  expect_equal(sch$version, "2026120201")
  expect_equal(sch$SECTION_ORDER, c("Context", "Artefact"))
  expect_equal(opt_label(sch, "BLANK", "bld"), "Blade")
  expect_match(opt_def(sch, "BLANK", "bld"), "twice as long")
  expect_equal(sch$HELP$LENGTH, "Along the axis of percussion")
  expect_true(eval_conds(sch$CONDS$PLATFORM, list(BLANK = "flk", CORTEX = "no")))
  expect_false(eval_conds(sch$CONDS$PLATFORM, list(BLANK = "cor", CORTEX = "no")))
  expect_true(any(grepl("select_multiple", res$report)))
  expect_true(any(grepl("'photo': condition", res$report)))
  expect_length(sch$CONDS$PHOTO, 0)                     # unsupported condition dropped, reported
})

# ---- soft checks ----
CK_SCHEMA <- paste0("[ID]\nTYPE=TEXT\n[MaxLength]\nTYPE=NUMERIC\n[MaxWidth]\nTYPE=NUMERIC\n",
                    "CHECK=MaxWidth <= MaxLength | Width is larger than length\n",
                    "CHECK2=MaxWidth > 0\n[Kind]\nTYPE=MENU\nMENU=A,B\nCHECK=Kind != 'B' | B is rare here")

test_that("checks are parsed and validated", {
  sch <- build_schema(CK_SCHEMA)
  expect_length(sch$CHECKS$MAXWIDTH, 2)
  expect_equal(sch$CHECKS$MAXWIDTH[[1]]$right, "MAXLENGTH")
  expect_equal(sch$CHECKS$MAXWIDTH[[2]]$message, "MaxWidth > 0 is expected")
  expect_error(build_schema("[ID]\nTYPE=TEXT\n[W]\nTYPE=NUMERIC\nCHECK=W <= NOPE"), "unknown field 'NOPE'")
  expect_error(build_schema("[ID]\nTYPE=TEXT\n[W]\nTYPE=NUMERIC\nCHECK=W is big"), "can't read the check")
})

test_that("a check fires whichever of its two fields is entered second", {
  sch <- build_schema(CK_SCHEMA)
  vals <- list(MAXLENGTH = "23.4", MAXWIDTH = "52,1")
  expect_length(failed_checks_for(sch, "MAXWIDTH", vals), 1)
  expect_length(failed_checks_for(sch, "MAXLENGTH", vals), 1)
  expect_equal(check_warning_text(failed_checks_for(sch, "MAXWIDTH", vals)[[1]]),
               "Width is larger than length (52,1 vs 23.4).")
  expect_length(failed_checks_for(sch, "MAXWIDTH", list(MAXLENGTH = "", MAXWIDTH = "52")), 0)  # other side empty
  expect_length(failed_checks_for(sch, "MAXWIDTH", list(MAXLENGTH = "60", MAXWIDTH = "52")), 0)
  expect_length(failed_checks_for(sch, "KIND", list(KIND = "B")), 1)                           # text with !=
  expect_length(failed_checks_all(sch, list(MAXLENGTH = "10", MAXWIDTH = "0", KIND = "B")), 2)   # W > 0 and Kind != B
})

test_that("checks don't change the schema version, but are archived and documented", {
  a <- build_schema("[ID]\nTYPE=TEXT\n[L]\nTYPE=NUMERIC\n[W]\nTYPE=NUMERIC")
  b <- build_schema("[ID]\nTYPE=TEXT\n[L]\nTYPE=NUMERIC\n[W]\nTYPE=NUMERIC\nCHECK=W <= L | wide")
  expect_equal(schema_fingerprint(a), schema_fingerprint(b))
  html <- codebook_html(b, data.frame())
  expect_match(html, "Soft check", fixed = TRUE)
})

test_that("the field editor writes and keeps checks", {
  blk <- build_field_block("MaxWidth", "NUMERIC", "Width", checks = c("MaxWidth <= MaxLength | Too wide", ""))
  expect_match(blk, "CHECK1=MaxWidth <= MaxLength | Too wide", fixed = TRUE)
  expect_error(build_field_block("W", "NUMERIC", "W", checks = "W bigger than L"), "can't read the check")
  expect_false(any(grepl("^CHECK", unmanaged_block_lines(blk))))     # managed by the editor box
})

test_that("XLSForm comparisons with another question become soft checks", {
  ck <- constraint_to_keys(". <= ${len} and . > 0", list(len = "LENGTH"), "WIDTH", "Too wide")
  expect_equal(ck$lines, c("CHECK1=WIDTH <= LENGTH | Too wide", "MIN=0"))
  skip_if_not_installed("readxl")
  res <- xlsform_to_cfg("../../examples/lithic-form-xlsform-example.xlsx")
  d <- tmp_schema_dir(); sch <- build_schema(save_imported_schema(res, d), schema_dir = d)
  expect_equal(sch$CHECKS$WIDTH[[1]]$message, "Width is larger than length")
})

test_that("records entered before a question existed aren't reported as missing it", {
  old <- setwd(tempdir()); on.exit(setwd(old))
  unlink("schemas/history", recursive = TRUE)
  v1 <- build_schema("[ID]\nTYPE=TEXT\n[L]\nTYPE=NUMERIC")
  tag1 <- archive_schema(v1)
  expect_equal(schema_fields_for_tag(tag1), c("ID", "L"))
  expect_null(schema_fields_for_tag(""))
  expect_null(schema_fields_for_tag("1@ffffffff"))
})

test_that("the default schema loads and behaves as documented", {
  sch <- build_schema("../../schemas/default.cfg", schema_dir = "../../schemas")
  expect_length(sch$problems$errors, 0)
  expect_length(sch$problems$warnings, 0)
  expect_equal(sch$version, "1.0")
  expect_equal(sch$UNIQUE, "ID")
  expect_length(sch$fields, 32)
  expect_equal(sch$SECTION_ORDER, c("Context", "Raw material", "Class", "Completeness and cortex", "Dorsal face",
                                    "Platform and termination", "Retouch", "Core", "Measurements", "Documentation"))
  expect_equal(opt_label(sch, "ARTIFACTCLASS", "Retouched"), "Retouched tool")
  expect_equal(opt_label(sch, "RAWMATERIAL", "Volcanic"), "Fine-grained volcanic")
  # OR: completeness for flakes, blades, bladelets and tools made on one
  expect_true(eval_conds(sch$CONDS$COMPLETENESS, list(ARTIFACTCLASS = "Bladelet")))
  expect_true(eval_conds(sch$CONDS$COMPLETENESS, list(ARTIFACTCLASS = "Retouched", TOOLBLANK = "Blade")))
  expect_false(eval_conds(sch$CONDS$COMPLETENESS, list(ARTIFACTCLASS = "Retouched", TOOLBLANK = "Core")))
  expect_false(eval_conds(sch$CONDS$COMPLETENESS, list(ARTIFACTCLASS = "Debris")))
  # an OR chain and a NOT condition together
  expect_true(eval_conds(sch$CONDS$DORSALSCARS, list(ARTIFACTCLASS = "Flake", CORTEX = "0%")))
  expect_false(eval_conds(sch$CONDS$DORSALSCARS, list(ARTIFACTCLASS = "Flake", CORTEX = "100%")))
  expect_true(field_is_required("RAWOTHER", list(RAWMATERIAL = "Other"), sch))
  expect_true(field_is_required("MAXLENGTH", list(COMPLETENESS = "Complete"), sch))
  expect_false(field_is_required("MAXLENGTH", list(COMPLETENESS = "Distal"), sch))
  expect_null(validate_value("ID", "EX-0001", sch))
  expect_match(validate_value("ID", "EX 12", sch), "no spaces")
  expect_match(validate_value("MASS", ".3", sch), "0.3, not .3")
  expect_length(failed_checks_for(sch, "MAXTHICKNESS", list(MAXWIDTH = "5.8", MAXTHICKNESS = "6.1")), 1)
  expect_length(failed_checks_for(sch, "MASS", list(MASS = "512")), 1)
  expect_true(file.exists(figure_file(sch, "TERMINATION")))
})

test_that("the example data follow the default schema", {
  sch <- build_schema("../../schemas/default.cfg", schema_dir = "../../schemas")
  path <- "../../examples/example-data.csv"
  df <- read.csv(path, colClasses = "character", check.names = FALSE, na.strings = "")
  expect_equal(nrow(df), 60)
  expect_equal(names(df), c("DATEOFDATAENTRY", sch$fields, "SCHEMAVERSION"))
  expect_equal(nrow(read_data_file(path, c("DATEOFDATAENTRY", sch$fields))), 60)
  expect_equal(anyDuplicated(df$ID), 0)
  # If this fails, default.cfg was changed: make the example data again to match it.
  expect_true(all(df$SCHEMAVERSION == schema_version_tag(sch)))
  problems <- character()
  for (i in seq_len(nrow(df))) {
    e <- as.list(df[i, ]); e <- e[!is.na(e)]
    for (f in sch$fields) {
      v <- df[[f]][i]
      asked <- !length(sch$CONDS[[f]]) || eval_conds(sch$CONDS[[f]], e)
      if (!asked && !is.na(v)) problems <- c(problems, paste(df$ID[i], f, "answered but not asked"))
      if (!is.na(v) && !is.null(validate_value(f, v, sch))) problems <- c(problems, paste(df$ID[i], f, "invalid"))
      if (asked && is.na(v) && field_is_required(f, e, sch)) problems <- c(problems, paste(df$ID[i], f, "required"))
    }
  }
  expect_identical(problems, character())
  # the slips planted for Data quality
  fc <- failed_checks_frame(sch, df)
  expect_setequal(paste(df$ID[fc$row], fc$owner), c("EX-0013 MASS", "EX-0023 MAXTHICKNESS"))
  b <- dq_blank_summary(sch, df, df$ID)
  expect_identical(b$blank_ids[[which(b$field == "PLATFORMTHICKNESS")]], c("EX-0005", "EX-0054"))
  m <- dq_measure_summary(sch, df, df$ID)
  expect_true("EX-0037" %in% m$out_ids[[which(m$field == "MASS")]])
})
