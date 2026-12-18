# tests/testthat/test-schema-editing.R
# Editing a schema in the app keeps its sections and option files.
library(testthat)
source("../../helpers.R")

SEC_CFG <- paste(
  "; header comment", "", "[RStone]", "VERSION=1", "",
  "[*Context*]", "; about context", "", "[ID]", "TYPE=TEXT", "", "[UNIT]", "TYPE=TEXT", "",
  "[*Lithic*]", "", "[CLASS]", "TYPE=MENU", "MENU=Flake,Core", "; a comment kept with CLASS", "",
  "[MASS]", "TYPE=NUMERIC", sep = "\n")

test_that("editing a field keeps every section and changes nothing else", {
  out <- replace_cfg_field(SEC_CFG, "UNIT", get_cfg_field_block(SEC_CFG, "UNIT"))
  expect_equal(sub("\\s+$", "", out), sub("\\s+$", "", SEC_CFG))
  # editing twice doesn't add blank lines
  expect_equal(replace_cfg_field(out, "UNIT", get_cfg_field_block(out, "UNIT")), out)
  sch <- build_schema(out)
  expect_equal(unlist(sch$SECTIONS[c("ID", "UNIT", "CLASS", "MASS")]), c(ID = "Context", UNIT = "Context", CLASS = "Lithic", MASS = "Lithic"))
  expect_match(out, "; about context", fixed = TRUE)
  expect_match(out, "; a comment kept with CLASS", fixed = TRUE)
})

test_that("deleting the first field of a section keeps the section", {
  sch <- build_schema(delete_cfg_field(SEC_CFG, "CLASS"))
  expect_equal(sch$SECTIONS$MASS, "Lithic")
  expect_false("CLASS" %in% sch$fields)
})

test_that("reordering keeps each field in its own section", {
  out <- reorder_cfg(SEC_CFG, c("MASS", "ID", "UNIT", "CLASS"))
  sch <- build_schema(out)
  expect_equal(sch$fields, c("MASS", "ID", "UNIT", "CLASS"))
  expect_equal(unlist(sch$SECTIONS[sch$fields]), c(MASS = "Lithic", ID = "Context", UNIT = "Context", CLASS = "Lithic"))
  expect_true(startsWith(out, "; header comment"))
  expect_lt(regexpr("[RStone]", out, fixed = TRUE), regexpr("[MASS]", out, fixed = TRUE))
})

test_that("editing options rewrites the question's own option file", {
  d <- tempfile("sch_"); dir.create(d)
  od <- data.frame(code = c("A", "B"), label = c("Alpha", "Beta"), definition = c("first", ""))
  expect_equal(write_menu_file("CLASS", od, d, rel = "menus/default/CLASS.csv"), "menus/default/CLASS.csv")
  expect_true(file.exists(file.path(d, "menus/default/CLASS.csv")))
  # a new list, or a path outside the schema folder, goes to menus/<FIELD>.csv
  expect_equal(write_menu_file("class", od, d), file.path("menus", "CLASS.csv"))
  expect_equal(write_menu_file("CLASS", od, d, rel = "../elsewhere.csv"), file.path("menus", "CLASS.csv"))
  m <- read_menu_file("menus/default/CLASS.csv", d)
  expect_equal(unname(m$labels), c("Alpha", "Beta"))
})

test_that("the default schema shows both ways of listing options", {
  sch <- build_schema("../../schemas/default.cfg", schema_dir = "../../schemas")
  expect_setequal(names(sch$MENU_FILES),
                  c("RAWMATERIAL", "ARTIFACTCLASS", "PLATFORM", "TERMINATION", "TOOLTYPE", "CORETYPE"))
  expect_equal(sch$MENU_FILES$ARTIFACTCLASS, "menus/default/ARTIFACTCLASS.csv")
  expect_equal(opt_label(sch, "ARTIFACTCLASS", "Debris"), "Debris (chunk or shatter)")
  expect_equal(opt_label(sch, "TERMINATION", "Plunging"), "Plunging (overshot)")
  expect_match(opt_def(sch, "TERMINATION", "Hinge"), "rounded")
  expect_null(sch$MENU_FILES$COMPLETENESS)                     # a plain MENU= list
  expect_equal(sch$OPTS$COMPLETENESS, c("Complete", "Proximal", "Medial", "Distal", "Split"))
})

test_that("conditions are put in words the way they are evaluated", {
  sch <- build_schema("../../schemas/default.cfg", schema_dir = "../../schemas")
  cn <- function(field, values, not = FALSE, op = "AND") list(field = field, values = values, not = not, op = op)
  expect_equal(condition_words(sch, list())$lead, "Asked for every piece.")
  w <- condition_words(sch, list(cn("ARTIFACTCLASS", c("Flake", "Blade", "Bladelet"))))
  expect_equal(w$lead, "Asked only when Artifact class is Flake, Blade or Bladelet.")
  expect_length(w$items, 0)
  w <- condition_words(sch, list(cn("CORTEX", "100%", not = TRUE)))
  expect_match(w$lead, "has an answer other than 100%", fixed = TRUE)
  # OR binds first, groups joined by AND: (A or B) and C
  w <- condition_words(sch, list(cn("ARTIFACTCLASS", "Flake", op = "OR"), cn("TOOLBLANK", "Flake"),
                                 cn("CORTEX", "100%", not = TRUE)))
  expect_equal(w$lead, "Asked only when both of these hold:")
  expect_length(w$items, 2)
  expect_match(w$items[1], "^either Artifact class is Flake, or ")
  # and it agrees with eval_conds on the same rule
  conds <- list(list(f = "ARTIFACTCLASS", v = "Flake", not = FALSE, or = TRUE),
                list(f = "TOOLBLANK", v = "Flake", not = FALSE, or = FALSE),
                list(f = "CORTEX", v = "100%", not = TRUE, or = FALSE))
  expect_true(eval_conds(conds, list(ARTIFACTCLASS = "Retouched", TOOLBLANK = "Flake", CORTEX = "0%")))
  expect_false(eval_conds(conds, list(ARTIFACTCLASS = "Flake", CORTEX = "100%")))
  expect_false(eval_conds(conds, list(ARTIFACTCLASS = "Core", TOOLBLANK = "Blade", CORTEX = "0%")))
})

test_that("blocks that mean the same give the same definition", {
  a <- build_schema(paste("[RStone]", "VERSION=1", "", "[CLASS]", "TYPE=MENU", "MENU=Flake,Core,Chunk", "",
                          "[N]", "TYPE=NUMERIC", "PATTERN=^[0-9]+$", "CARRY=False",
                          "CONDITION1=CLASS NOT Core,Chunk", sep = "\n"))
  b <- build_schema(paste("[RStone]", "VERSION=1", "", "[CLASS]", "TYPE=MENU", "MENU=Flake,Core,Chunk", "",
                          "[N]", "TYPE=NUMERIC", "PATTERN=^[0-9]+$",
                          "CONDITION1=CLASS NOT Chunk,Core", sep = "\n"))
  expect_identical(field_definition(a, "N"), field_definition(b, "N"))
  c <- build_schema(paste("[RStone]", "VERSION=1", "", "[CLASS]", "TYPE=MENU", "MENU=Flake,Core,Chunk", "",
                          "[N]", "TYPE=NUMERIC", "CONDITION1=CLASS NOT Chunk,Core", sep = "\n"))
  expect_false(identical(field_definition(a, "N"), field_definition(c, "N")))   # the pattern counts
})

test_that("a saved file keeps its own line endings", {
  f <- tempfile(fileext = ".cfg")
  writeBin(charToRaw("[RStone]\r\nVERSION=1\r\n"), f)
  write_text_keep_eol("[RStone]\nVERSION=2\n[A]\nTYPE=TEXT", f)
  r <- readBin(f, "raw", 1000)
  expect_equal(sum(r == as.raw(13)), sum(r == as.raw(10)))   # every line ends in CRLF
  writeBin(charToRaw("[RStone]\nVERSION=1\n"), f)
  write_text_keep_eol("[RStone]\nVERSION=2", f)
  expect_false(any(readBin(f, "raw", 1000) == as.raw(13)))
  expect_identical(readLines(f), c("[RStone]", "VERSION=2"))
})

test_that("writing a schema back changes only the question that was edited", {
  t <- paste0(paste(readLines("../../schemas/default.cfg", encoding = "UTF-8"), collapse = "\n"), "\n")
  expect_identical(assemble_cfg(extract_blocks_text(t)), t)
  # a changed message: one line differs, the comments and blank lines stay put
  blk <- sub("PATTERN_MESSAGE=[^\n]*", "PATTERN_MESSAGE=Write 0.3, not .3", get_cfg_field_block(t, "MASS"))
  a <- strsplit(t, "\n")[[1]]; b <- strsplit(replace_cfg_field(t, "MASS", blk), "\n")[[1]]
  expect_equal(length(a), length(b)); expect_equal(sum(a != b), 1)
  # a comment directly above a question moves and goes with it
  note <- "; required only for complete pieces, optional for fragments\n[MAXLENGTH]"
  expect_true(grepl(note, reorder_cfg(t, c("ID", "MAXLENGTH")), fixed = TRUE))
  expect_false(grepl("optional for fragments", delete_cfg_field(t, "MAXLENGTH"), fixed = TRUE))
  # a section divider comment stays directly above its section
  expect_true(grepl("─\n[*Measurements*]", replace_cfg_field(t, "MASS", blk), fixed = TRUE))
})

test_that("a schema written back keeps its line endings and gains no blank line", {
  for (eol in c("\n", "\r\n")) {
    f <- tempfile(fileext = ".cfg"); txt <- "[ID]\nTYPE=TEXT\n\n[X]\nTYPE=TEXT\n"
    writeBin(charToRaw(gsub("\n", eol, txt, fixed = TRUE)), f)
    write_text_keep_eol(txt, f)
    expect_identical(readBin(f, "raw", file.size(f)), charToRaw(gsub("\n", eol, txt, fixed = TRUE)))
  }
})
