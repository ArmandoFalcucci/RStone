# tests/testthat/test-data-safety.R
# Saving, deleting and editing records must never lose or resurrect data.
# Run with: testthat::test_dir("tests/testthat")
library(testthat)
library(readr)
library(jsonlite)
source("../../helpers.R")

COLS <- c("DATEOFDATAENTRY", "ID", "RAWMATERIAL", "NOTES")

with_tmp_project <- function(code) {
  tdir <- tempfile("rstone_"); dir.create(tdir)
  old_wd <- setwd(tdir); on.exit({ setwd(old_wd); unlink(tdir, recursive = TRUE) }, add = TRUE)
  dir.create("data")
  force(code)
}

seed <- function(path = "data/data.csv") {
  df <- data.frame(DATEOFDATAENTRY = "2026-11-01 10:00:00",
                   ID = c("A-1", "A-2", "A-3"),
                   RAWMATERIAL = c("Chert", "Quartz", "Chert"),
                   NOTES = c("", "NA", ""), stringsAsFactors = FALSE)
  readr::write_csv(df, path, na = "")
  path
}

ids_on_disk <- function(path = "data/data.csv")
  read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE)$ID

test_that("read_data_file keeps typed 'NA', extra columns, and maps header case", {
  with_tmp_project({
    writeLines(c("DATEOFDATAENTRY,id,RawMaterial,NOTES,OLDFIELD",
                 "2026-11-01,A-1,Chert,NA,keep me"), "data/data.csv")
    df <- read_data_file("data/data.csv", COLS)
    expect_equal(names(df)[1:4], COLS)
    expect_equal(df$ID, "A-1")
    expect_equal(df$RAWMATERIAL, "Chert")
    expect_equal(df$NOTES, "NA")                 # text "NA" is not turned into missing
    expect_equal(df$OLDFIELD, "keep me")         # column not in the schema is kept
  })
})

test_that("delete removes exactly one record and survives a stale second tab", {
  with_tmp_project({
    p <- seed()
    tab_b <- read_data_file(p, COLS)             # second tab loaded before the delete
    rec <- tab_b[tab_b$ID == "A-2", ]
    res <- modify_data_file(p, COLS, function(df) op_delete_record(df, rec, "ID"))
    expect_true(res$ok)
    expect_equal(ids_on_disk(p), c("A-1", "A-3"))
    # Tab B (still showing A-2) now saves a new record - A-2 must NOT come back.
    new_row <- data.frame(DATEOFDATAENTRY = "x", ID = "A-4", RAWMATERIAL = "Agate",
                          NOTES = NA, stringsAsFactors = FALSE)
    res2 <- modify_data_file(p, COLS, function(df) op_add_record(df, new_row, "ID"))
    expect_true(res2$ok)
    expect_equal(ids_on_disk(p), c("A-1", "A-3", "A-4"))
  })
})

test_that("two tabs adding records never overwrite each other", {
  with_tmp_project({
    p <- seed()
    mk <- function(id) data.frame(DATEOFDATAENTRY = "x", ID = id, RAWMATERIAL = "Chert",
                                  NOTES = NA, stringsAsFactors = FALSE)
    expect_true(modify_data_file(p, COLS, function(df) op_add_record(df, mk("A-10"), "ID"))$ok)
    expect_true(modify_data_file(p, COLS, function(df) op_add_record(df, mk("A-11"), "ID"))$ok)
    expect_equal(ids_on_disk(p), c("A-1", "A-2", "A-3", "A-10", "A-11"))
    # duplicate refused, nothing written
    res <- modify_data_file(p, COLS, function(df) op_add_record(df, mk("A-10"), "ID"))
    expect_false(res$ok)
    expect_match(res$msg, "already exists")
    expect_equal(length(ids_on_disk(p)), 5)
  })
})

test_that("deleting one of two records that share an ID only removes that one", {
  with_tmp_project({
    df <- data.frame(DATEOFDATAENTRY = "d", ID = c("A-1", "A-1", "A-2"),
                     RAWMATERIAL = c("Chert", "Quartz", "Chert"), NOTES = NA,
                     stringsAsFactors = FALSE)
    write_csv(df, "data/data.csv", na = "")
    cur <- read_data_file("data/data.csv", COLS)
    res <- modify_data_file("data/data.csv", COLS,
                            function(d) op_delete_record(d, cur[2, ], "ID"))
    expect_true(res$ok)
    left <- read_data_file("data/data.csv", COLS)
    expect_equal(left$ID, c("A-1", "A-2"))
    expect_equal(left$RAWMATERIAL, c("Chert", "Chert"))
  })
})

test_that("deleting a record with an empty ID works and never blanks the file", {
  with_tmp_project({
    df <- data.frame(DATEOFDATAENTRY = "d", ID = c("A-1", NA, "A-3"),
                     RAWMATERIAL = c("Chert", "Quartz", "Agate"), NOTES = NA,
                     stringsAsFactors = FALSE)
    write_csv(df, "data/data.csv", na = "")
    cur <- read_data_file("data/data.csv", COLS)
    res <- modify_data_file("data/data.csv", COLS,
                            function(d) op_delete_record(d, cur[2, ], "ID"))
    expect_true(res$ok)
    left <- read_data_file("data/data.csv", COLS)
    expect_equal(left$ID, c("A-1", "A-3"))
    expect_false(any(is.na(left$RAWMATERIAL)))
  })
})

test_that("deleting a record already deleted elsewhere is refused, file untouched", {
  with_tmp_project({
    p <- seed()
    rec <- read_data_file(p, COLS)[2, ]
    expect_true(modify_data_file(p, COLS, function(d) op_delete_record(d, rec, "ID"))$ok)
    res <- modify_data_file(p, COLS, function(d) op_delete_record(d, rec, "ID"))
    expect_false(res$ok)
    expect_match(res$msg, "no longer in the data file")
    expect_equal(ids_on_disk(p), c("A-1", "A-3"))
  })
})

test_that("update edits only the target record and refuses a duplicate ID", {
  with_tmp_project({
    p <- seed()
    rec <- read_data_file(p, COLS)[1, ]
    res <- modify_data_file(p, COLS, function(d)
      op_update_record(d, rec, list(ID = "A-1", RAWMATERIAL = "Agate"), "ID"))
    expect_true(res$ok)
    df <- read_data_file(p, COLS)
    expect_equal(df$RAWMATERIAL, c("Agate", "Quartz", "Chert"))
    res2 <- modify_data_file(p, COLS, function(d)
      op_update_record(d, df[1, ], list(ID = "A-2"), "ID"))
    expect_false(res2$ok)
    expect_match(res2$msg, "already used")
    expect_equal(read_data_file(p, COLS)$ID, c("A-1", "A-2", "A-3"))
  })
})

test_that("mass update only touches the listed IDs", {
  with_tmp_project({
    p <- seed()
    res <- modify_data_file(p, COLS, function(d)
      op_mass_update(d, c("A-1", "A-3"), "NOTES", "checked", "ID"))
    expect_true(res$ok)
    expect_equal(read_data_file(p, COLS)$NOTES, c("checked", "NA", "checked"))
  })
})

test_that("an unwritable data file is reported as a failure, not success", {
  with_tmp_project({
    p <- seed()
    # Make the CSV path un-replaceable: turn it into a directory-blocked path.
    blocked <- file.path("data", "blocked.csv")
    dir.create(blocked)                                  # a folder where the CSV should be
    res <- suppressWarnings(modify_data_file(blocked, COLS, function(d) d))
    expect_false(res$ok)
    expect_false(isTRUE(suppressWarnings(save_data_to(read_data_file(p, COLS), blocked))))
  })
})

test_that("an unreadable data file is never overwritten", {
  with_tmp_project({
    dir.create("data/data.csv")                          # exists but can't be read as a CSV
    res <- suppressWarnings(modify_data_file("data/data.csv", COLS, function(d) d))
    expect_false(res$ok)
    expect_match(res$msg, "Could not read")
  })
})

test_that("each save leaves a rolling backup and a daily snapshot", {
  with_tmp_project({
    p <- seed()
    for (i in 1:3)
      modify_data_file(p, COLS, function(d)
        op_mass_update(d, "A-1", "NOTES", paste("n", i), "ID"))
    expect_equal(length(list.files("backups", pattern = "\\.bak$")), 3)
    expect_equal(length(list.files("backups/daily", pattern = "\\.bak$")), 1)
  })
})

test_that("next_id never uses scientific notation", {
  expect_equal(next_id("FlakE-12345"), "FlakE-12346")
  expect_equal(next_id("BPA-099999"), "BPA-100000")
  expect_equal(next_id("X-1234567890"), "X-1234567891")
})

test_that("decimal commas are read as decimal points", {
  expect_equal(normalise_number("12,5"), "12.5")
  expect_equal(normalise_number(" 3.2 "), "3.2")
  expect_equal(normalise_number(",5"), ".5")
  expect_equal(normalise_number("1,234,5"), "1,234,5")   # ambiguous: left for validation to reject
})

test_that("the example project keeps its own audit log", {
  expect_equal(audit_file_for("data/example-data.csv"), "data/example-audit.log")
  expect_equal(audit_file_for("./data/example-data.csv"), "data/example-audit.log")
  expect_equal(audit_file_for("data\\example-data.csv"), "data/example-audit.log")
  expect_equal(audit_file_for("data/data.csv"), "audit.log")
  expect_equal(audit_file_for("data/my-example-data.csv"), "audit.log")
  expect_equal(audit_file_for(NULL), "audit.log")
  expect_equal(audit_file(), "audit.log")        # outside the app
})
