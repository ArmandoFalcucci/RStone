# tests/testthat/test-counts.R
# Bag counts: the setup, saving bags, the long tables, bringing in counts, and
# counts next to records. Run with: testthat::test_dir("tests/testthat")
library(testthat)
library(readr)
library(jsonlite)
source("../../helpers.R")
source("../../modules/counts.R")

TEMPLATE <- normalizePath("../../examples/counts-setup")
S <- read_setup(TEMPLATE)
cols <- bag_cols(S)
bag <- function(id, ..., sq = "C4", ly = "II", w = NA) {
  r <- as.list(stats::setNames(rep(NA_character_, length(cols)), cols)); r$BAGNUMBER <- id; r$SQUARE <- sq; r$LAYER <- ly
  v <- list(...); for (k in names(v)) r[[paste0("N__", k)]] <- as.character(v[[k]])
  r$WEIGHT <- if (is.na(w)) NA_character_ else as.character(w); r
}
empty <- read_bags(NULL, cols)
in_tmp <- function(code) {
  d <- tempfile("cnt"); dir.create(d); owd <- setwd(d); on.exit({ setwd(owd); unlink(d, recursive = TRUE) }, add = TRUE)
  force(code)
}

test_that("the shipped setup is valid and matches the default schema", {
  expect_length(S$problems, 0)
  expect_equal(key_field(S), "BAGNUMBER")
  expect_equal(length(count_cols(S)), nrow(S$raw) * nrow(S$cats))
  sch <- build_schema("../../schemas/default.cfg", "../../schemas")
  expect_true(all(c("SQUARE", "LAYER") %in% sch$fields))
  expect_setequal(S$raw$code, sch$OPTS$RAWMATERIAL)            # the grid rows are the schema's raw materials
  expect_true(all(c("Debris", "Flake") %in% sch$OPTS$ARTIFACTCLASS))
})

test_that("the example project's counts are readable and match its records", {
  ex <- normalizePath("../../examples/example-counts")
  s <- read_setup(file.path(ex, "setup")); expect_length(s$problems, 0)
  d <- read_bags(file.path(ex, "example-bags.csv"), bag_cols(s))
  expect_equal(nrow(d), 16); expect_false(anyDuplicated(d$BAGNUMBER) > 0)
  rec <- read_data_file("../../examples/example-data.csv", c("SQUARE", "LAYER"))
  expect_setequal(unique(d$SQUARE), unique(rec$SQUARE)); expect_setequal(unique(d$LAYER), unique(rec$LAYER))
  expect_equal(nrow(counts_spelling_pairs(d, s, rec)), 0)
})

test_that("a new counts folder gets the template setup, and an existing one is left alone", {
  in_tmp({
    expect_equal(ensure_counts_setup("counts/bags.csv", TEMPLATE), "")
    expect_true(file.exists("counts/setup/categories.csv"))
    writeLines(c("code,label", "Flint,My flint"), "counts/setup/rawmaterials.csv")
    expect_equal(ensure_counts_setup("counts/bags.csv", TEMPLATE), "")
    expect_equal(read_setup("counts/setup")$raw$label, "My flint")
    expect_match(ensure_counts_setup("other/bags.csv", "no-such-template"), "missing")
    expect_equal(counts_setup_dir("data/example-counts/example-bags.csv"), "data/example-counts/setup")
  })
})

test_that("setup mistakes are reported", {
  s <- S; s$raw <- rbind(s$raw, data.frame(code = "Flint", label = "again")); expect_match(setup_problems(s), "listed twice", all = FALSE)
  s <- S; s$cats$code[1] <- " chip"; expect_match(setup_problems(s), "start or end with a space", all = FALSE)
  s <- S; s$cats$code[1] <- "a__b"; expect_match(setup_problems(s), "two underscores", all = FALSE)
  s <- S; s$raw$code[1] <- "Fine chert (grey)"; expect_length(setup_problems(s), 0)   # codes as the schema has them
  s <- S; s$context$key[] <- "no"; expect_match(setup_problems(s), "key", all = FALSE)
  s <- S; s$context$field[2] <- "WEIGHT"; expect_match(setup_problems(s), "RStone adds", all = FALSE)
  s <- S; s$context$pattern[1] <- "^B-[0-9"; expect_match(setup_problems(s), "regular expression", all = FALSE)
  in_tmp(expect_error(write_setup(s, "setup"), "regular expression"))
})

test_that("a code with counts can't leave the setup", {
  d <- op_save_bag(empty, bag("b1", Quartz__chip = 3), S, "new")
  s <- S; s$raw <- s$raw[s$raw$code != "Quartz", ]
  expect_match(setup_change_problems(s, d), "Quartz has counts")
  s <- S; s$raw <- s$raw[s$raw$code != "Obsidian", ]
  expect_length(setup_change_problems(s, d), 0)
})

test_that("saving, adding to, replacing, editing and deleting a bag", {
  d <- op_save_bag(empty, bag("b1", Quartz__chip = 3, Chert__flake_frag = 1, w = 2.5), S, "new")
  expect_equal(bag_pieces(d, S), 4)
  expect_error(op_save_bag(d, bag("b1", Quartz__chip = 1), S, "new"), "already saved")
  d2 <- op_save_bag(d, bag("b1", Quartz__chip = 2, w = 1), S, "add")
  expect_equal(d2$N__Quartz__chip, "5"); expect_equal(d2$WEIGHT, "3.5"); expect_equal(d2$N__Chert__flake_frag, "1")
  d3 <- op_save_bag(d2, bag("b1", Quartz__debris = 7), S, "replace")
  expect_equal(bag_pieces(d3, S), 7); expect_equal(d3$ENTERED, d$ENTERED)
  d4 <- op_save_bag(op_save_bag(d3, bag("b2", Quartz__chip = 1), S, "new"), bag("b3", Quartz__chip = 1), S, "edit", original = "b2")
  expect_equal(sort(d4$BAGNUMBER), c("b1", "b3"))
  expect_error(op_save_bag(d4, bag("b1", Quartz__chip = 1), S, "edit", original = "b3"), "already exists")
  expect_equal(nrow(op_delete_bag(d4, S, "b3")), 1)
  expect_error(op_delete_bag(d4, S, "nope"), "no longer")
  r <- op_replace_value(d4, "LAYER", "II", "IIa"); expect_equal(unique(r$LAYER), "IIa")
  expect_error(op_replace_value(d4, "LAYER", "IX", "X"), "No bag")
})

test_that("one-row-per-piece export: IDs numbered within each bag in grid order", {
  d <- op_save_bag(empty, bag("b1", Quartz__flake_frag = 1, Chert__chip = 2), S, "new")
  d <- op_save_bag(d, bag("b2", Flint__debris = 1), S, "new")
  p <- bags_pieces(d, S)
  expect_equal(p$ID, c("b1_count_1", "b1_count_2", "b1_count_3", "b2_count_1"))
  expect_equal(p$RAWMATERIAL, c("Chert", "Chert", "Quartz", "Flint"))
  expect_equal(p$ARTIFACTCLASS, c("Chip", "Chip", "Flake", "Debris"))
  expect_equal(bags_pieces(d, S, "{BAG}-{N}")$ID[4], "b2-1")
  expect_equal(nrow(bags_pieces(empty, S)), 0)
})

test_that("summaries add up, and weights are only summed where they mean something", {
  d <- op_save_bag(empty, bag("b1", Quartz__chip = 2, Chert__flake_frag = 1, ly = "A", w = 3), S, "new")
  d <- op_save_bag(d, bag("b2", Quartz__chip = 5, ly = "B", w = 4), S, "new")
  t <- summarise_counts(d, S, "LAYER"); expect_equal(t$COUNT, c(3, 5)); expect_equal(t$WEIGHT, c(3, 4))
  t <- summarise_counts(d, S, "RAWMATERIAL"); expect_equal(sum(t$COUNT), 8); expect_false("WEIGHT" %in% names(t))
  t <- summarise_counts(d, S, character()); expect_equal(t$COUNT, 8)
  expect_equal(sum(bags_by_raw(d, S)$COUNT), 8)
  expect_equal(sum(bags_counts_long(d, S)$COUNT), 8)
})

test_that("counted and recorded pieces together", {
  d <- op_save_bag(empty, bag("b1", Quartz__chip = 2, Flint__flake_frag = 1, ly = "II"), S, "new")
  rec <- data.frame(ID = c("A-1", "A-2"), LAYER = c("II", "III"), RAWMATERIAL = c("Flint", "Flint"),
                    ARTIFACTCLASS = c("Flake", "Core"), MAXLENGTH = c("20", "40"), stringsAsFactors = FALSE)
  expect_equal(shared_columns(S, names(rec)), c("LAYER", "RAWMATERIAL", "ARTIFACTCLASS"))
  pw <- pieces_with_records(d, S, rec)
  expect_equal(nrow(pw), 5); expect_equal(sum(pw$RECORDING == "Recorded"), 2)
  t <- summarise_pieces(pw, c("ARTIFACTCLASS", "RECORDING"))
  expect_equal(t$COUNT[t$ARTIFACTCLASS == "Flake" & t$RECORDING == "Counted"], 1)
  expect_equal(t$COUNT[t$ARTIFACTCLASS == "Flake" & t$RECORDING == "Recorded"], 1)
  expect_equal(sum(t$PERCENT), 100)
  expect_equal(nrow(pieces_with_records(empty, S, rec)), 2)
  expect_equal(nrow(pieces_with_records(d, S, rec[0, ])), 3)
})

test_that("list fields offer the schema's options and the values in the records, own list first", {
  s <- S; s$context$options[s$context$field == "LAYER"] <- "III|II"
  expect_equal(counts_choices(s, "LAYER", record_values = c("IV", "II", NA, "")), c("III", "II", "IV"))
  expect_equal(counts_choices(s, "SQUARE", schema_options = c("D4", "C4")), c("C4", "D4"))
})

test_that("values spelled two ways in the counts and the records are found", {
  s <- S; s$context <- rbind(s$context, data.frame(field = "UNIT", label = "Unit", type = "list", options = "",
                                                 required = "no", carry = "yes", key = "no", pattern = ""))
  d <- op_save_bag(empty, bag("b1", Quartz__chip = 1, sq = "C4", ly = "II"), s, "new")
  d$UNIT <- "SU-I"
  rec <- data.frame(SQUARE = c("c-4", "D4"), LAYER = c("III", "III"), UNIT = c("SU-1", "SU-1"), stringsAsFactors = FALSE)
  pr <- counts_spelling_pairs(d, s, rec)
  expect_equal(pr$FIELD, c("SQUARE", "UNIT"))          # II and III are left alone: short values differ on purpose
  expect_equal(pr$COUNTS, c("C4", "SU-I")); expect_equal(pr$RECORDS, c("c-4", "SU-1"))
  expect_equal(nrow(counts_spelling_pairs(d, s, rec[0, ])), 0)
})

test_that("bringing in a one-row-per-piece file and exporting it again gives the same pieces", {
  p <- read_csv_strict(test_path("counts-sample-long.csv"))
  ok <- !is.na(p$bagnumber)
  imp <- import_pieces(p, list(BAGNUMBER = "bagnumber", SQUARE = "square", LAYER = "layer", RAWMATERIAL = "rawmaterial", CATEGORY = "category"), S)
  expect_equal(imp$report$bags, 12); expect_equal(imp$report$imported_pieces, sum(ok)); expect_equal(imp$report$skipped_blank, 1)
  expect_equal(unique(imp$report$conflicts$bag), "t1")     # t1 is written with two squares and layers
  expect_equal(imp$bags$SQUARE[imp$bags$BAGNUMBER == "t1"], "C4")
  d <- merge_imported(empty, imp$bags, S, "skip")
  out <- bags_pieces(d, S); names(out) <- tolower(names(out))
  key <- function(x) paste(x$bagnumber, x$rawmaterial, x$artifactclass, x$cortexpresence, x$category)
  expect_equal(sort(key(out)), sort(key(p[ok, ])))
  real <- ok & p$id != "t1_count_999"                     # IDs match, apart from the odd extra piece
  expect_setequal(out$id[out$bagnumber != "t1"], p$id[real & p$bagnumber != "t1"])
  d2 <- merge_imported(d, imp$bags[1:3, ], S, "add"); expect_equal(sum(bag_pieces(d2, S)), sum(ok) + sum(bag_pieces(imp$bags[1:3, ], S)))
  expect_equal(attr(merge_imported(d, imp$bags, S, "skip"), "merge_counts")[["skipped"]], 12)
  expect_error(import_pieces(p, list(BAGNUMBER = "", RAWMATERIAL = "rawmaterial", CATEGORY = "category"), S), "bag number")
})

test_that("weights and notes are brought in, with a report", {
  d <- op_save_bag(op_save_bag(empty, bag("b1", Quartz__chip = 1), S, "new"), bag("b2", Quartz__chip = 1, w = 9), S, "new")
  tbl <- data.frame(bag = c("b1", "b2", "zz", "b1"), weight = c("1,5", "2", "3", "x"), notes = c("a", "", "", ""))
  r <- import_weights(d, tbl, S, "bag", "weight", "notes")
  expect_equal(r$WEIGHT, c("1.5", "9")); expect_equal(r$NOTES[1], "a")
  rep <- attr(r, "weights_report"); expect_equal(rep$unmatched, "zz"); expect_equal(rep$bad_weights, "b1"); expect_equal(rep$duplicate_bags, "b1")
  expect_equal(import_weights(d, tbl[2, ], S, "bag", "weight", overwrite = TRUE)$WEIGHT[2], "2")
  expect_equal(attr(import_weights(d, tbl, S, "bag", notescol = "notes"), "weights_report")$weights_set, 0)
})

test_that("next bag number", {
  expect_equal(next_bag("b350"), "b351"); expect_equal(next_bag("S-2_9"), "S-2_10")
  expect_equal(next_bag("B009"), "B010"); expect_equal(next_bag("abc"), "")
})

test_that("damaged counts files are refused, never rewritten", {
  in_tmp({
    p <- "bags.csv"
    for (bad in list(c(charToRaw("BAGNUMBER\nb1\n"), as.raw(0)), charToRaw("BAGNUMBER,SQUARE\nb1,\"C4\nb2,D4\n"),
                     charToRaw("BAGNUMBER,SQUARE\nb1,C4,x\n"), c(charToRaw("BAGNUMBER\nCb"), as.raw(0xe9), charToRaw("\n")))) {
      writeBin(bad, p); before <- readBin(p, "raw", 1000)
      res <- modify_bags(p, cols, function(cur) op_save_bag(cur, bag("b9", Quartz__chip = 1), S, "new"))
      expect_false(res$ok); expect_match(res$msg, "can't be read"); expect_identical(readBin(p, "raw", 1000), before)
      expect_false(is.null(attr(load_bags(p, cols), "load_error")))
    }
  })
})

test_that("saving locks, backs up and keeps unknown columns; a refused change writes nothing", {
  in_tmp({
    for (i in 1:3) expect_true(modify_bags("counts/bags.csv", cols, function(cur) op_save_bag(cur, bag(paste0("b", i), Quartz__chip = i), S, "new"))$ok)
    x <- read_bags("counts/bags.csv", cols); x$EXTRA <- "keep"; atomic_write_csv(x, "counts/bags.csv")
    expect_true(modify_bags("counts/bags.csv", cols, function(cur) op_delete_bag(cur, S, "b1"))$ok)
    y <- read_bags("counts/bags.csv", cols); expect_equal(y$EXTRA, c("keep", "keep")); expect_equal(nrow(y), 2)
    expect_gte(length(list.files("backups", pattern = "^bags\\.csv\\..*\\.bak$")), 3)
    before <- readBin("counts/bags.csv", "raw", 1e5)
    res <- modify_bags("counts/bags.csv", cols, function(cur) op_save_bag(cur, bag("b2", Quartz__chip = 1), S, "new"))
    expect_false(res$ok); expect_match(res$msg, "already saved"); expect_identical(readBin("counts/bags.csv", "raw", 1e5), before)
    writeLines("1", "counts/bags.csv.lock")
    res <- modify_bags("counts/bags.csv", cols, function(cur) cur)
    expect_false(res$ok); expect_match(res$msg, "Not saved"); expect_true(file.exists("counts/bags.csv.lock"))
    expect_false(modify_bags("", cols, identity)$ok)
  })
})

test_that("the setup is written and read back unchanged", {
  in_tmp({
    s <- S; s$attrs <- c(s$attrs, "CORTEXAREA"); s$cats$CORTEXAREA <- c("0", "1-25%", "0", "1-25%", "0", "1-25%")
    s$context$options[s$context$field == "LAYER"] <- "II|III"
    write_setup(s, "counts/setup")
    r <- read_setup("counts/setup")
    expect_equal(r$attrs, c("ARTIFACTCLASS", "CORTEXPRESENCE", "CORTEXAREA"))
    expect_equal(list_options(r, "LAYER"), c("II", "III"))
    expect_equal(r$raw, S$raw); expect_length(r$problems, 0)
  })
})
