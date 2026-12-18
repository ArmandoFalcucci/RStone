# tests/testthat/test-import.R
# Existing datasets (E5, E4, spreadsheets) come into RStone as they are, with
# their problems listed first, and go into a new data file.
library(testthat)
source("../../helpers.R")
source("../../modules/import_data.R")

SCH <- build_schema(paste("[RStone]", "VERSION=1.2", "TABLE=lithics", "",
  "[ID]", "TYPE=TEXT", "UNIQUE=True", "", "[Unit]", "TYPE=TEXT", "",
  "[RAWMATERIAL]", "TYPE=MENU", "MENU=Flint,Quartzite,Chert", "",
  "[LENGTH]", "TYPE=NUMERIC", "", "[NOTES]", "TYPE=NOTE", sep = "\n"))

rows <- data.frame(id = c("A1", "A2", "A3", "A3"), UNIT = c("12", "12", "13", "13"),
                   RawMaterial = c("Flint", "quartzite", "Chert", "Flint"),
                   Length = c("12.5", "8", "abc", ""), Notes = c("burnt", "", "café", ""),
                   EXCAVATOR = c("SM", "SM", "HD", "HD"), stringsAsFactors = FALSE)

test_that("columns are matched to questions, whatever their case", {
  m <- match_import(SCH, rows)
  expect_equal(unname(unlist(m$map)), c("id", "UNIT", "RawMaterial", "Length", "Notes"))
  expect_equal(m$unmatched, "EXCAVATOR")
  expect_length(m$missing, 0)
  out <- build_import(SCH, rows, m)
  expect_equal(names(out), c("DATEOFDATAENTRY", SCH$fields, "SCHEMAVERSION"))
  expect_equal(out$UNIT, rows$UNIT)
  expect_true(all(out$SCHEMAVERSION == schema_version_tag(SCH)))
})

test_that("problems are listed, and nothing is changed", {
  out <- build_import(SCH, rows)
  p <- import_problems(SCH, out)
  expect_true(any(p$Problem == "Same ID on more than one record" & p$Records == 2))
  expect_true(any(p$Question == "RAWMATERIAL" & p$Problem == "Not one of the menu's options" & grepl("quartzite", p$Examples)))
  expect_true(any(p$Question == "LENGTH" & p$Problem == "Not a number" & p$Records == 1))
  expect_equal(out$RAWMATERIAL[2], "quartzite")          # as it was
})

test_that("CSV with commas, and CSV with semicolons in Windows-1252", {
  f1 <- tempfile(fileext = ".csv"); readr::write_csv(rows, f1)
  d1 <- read_import_file(f1)
  expect_equal(d1$Notes[3], "café"); expect_equal(nrow(d1), 4)
  f2 <- tempfile(fileext = ".csv")
  txt <- paste(c("id;UNIT;RawMaterial;Length", "A1;12;Flint;12,5", "A2;12;Chert;8", "A3;13;Flint;"), collapse = "\r\n")
  writeBin(iconv(paste0(txt, ";\r\n"), "UTF-8", "windows-1252", toRaw = TRUE)[[1]], f2)
  writeBin(iconv(paste0(gsub("Flint;12,5", "Flint;12,5", txt), "\r\nA4;13;Quartzite;9 \u00e9t\u00e9\r\n"),
                 "UTF-8", "windows-1252", toRaw = TRUE)[[1]], f2)
  d2 <- read_import_file(f2)
  expect_equal(names(d2), c("id", "UNIT", "RawMaterial", "Length"))
  expect_equal(d2$Length[1], "12,5")
  expect_equal(d2$Length[4], "9 \u00e9t\u00e9")
  expect_match(attr(d2, "source"), "semicolons")
})

test_that("E5's JSON database: the schema's table, or the largest", {
  f <- tempfile(fileext = ".json")
  writeLines('{"lithics": {"1": {"ID": "A1", "UNIT": "12", "LENGTH": 12.5}, "2": {"ID": "A2", "UNIT": "12", "NOTES": "x"}},
               "E5_misc": {"1": {"setting": "x"}}}', f)
  d <- read_import_file(f, table = "lithics")
  expect_equal(nrow(d), 2); expect_equal(d$LENGTH, c("12.5", "")); expect_match(attr(d, "source"), "table 'lithics'")
  d <- read_import_file(f, table = "nope")
  expect_match(attr(d, "source"), "table 'lithics'")      # the largest
  f2 <- tempfile(fileext = ".json"); jsonlite::write_json(rows, f2, dataframe = "rows")
  expect_equal(nrow(read_import_file(f2)), 4)
})

test_that("E4's dBase files and Excel files", {
  skip_if_not_installed("foreign")
  f <- tempfile(fileext = ".dbf")
  foreign::write.dbf(data.frame(ID = c("A1", "A2"), LENGTH = c(12.5, 8), stringsAsFactors = FALSE), f)
  d <- read_import_file(f)
  expect_equal(d$LENGTH, c("12.5", "8")); expect_equal(d$ID, c("A1", "A2"))
  skip_if_not_installed("writexl")
  x <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(rows, x)
  d <- read_import_file(x)
  expect_equal(nrow(d), 4); expect_equal(d$Length[1], "12.5")
})

test_that("the import goes into a new file and never writes over one", {
  dir <- tempfile(); dir.create(dir)
  p <- import_target_path("BPA flakes.json", dir)
  expect_equal(basename(p), "BPA-flakes.csv")
  out <- build_import(SCH, rows)
  write_import(out, p)
  back <- read_data_file(p, c("DATEOFDATAENTRY", SCH$fields))
  expect_equal(nrow(back), 4); expect_equal(back$NOTES[3], "café")
  expect_true(file.exists(json_path_for(p)))
  expect_error(write_import(out, p), "never writes over a file")
  expect_equal(basename(import_target_path("BPA flakes.json", dir)), "BPA-flakes-2.csv")
})
