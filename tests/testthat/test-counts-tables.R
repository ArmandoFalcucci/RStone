# tests/testthat/test-counts-tables.R
# Bag counts tables (what Summary shows, and what the report and scripts make
# from the same code), and matching a Bag counts setup to the schema.
library(testthat)
suppressMessages({ library(ggplot2); library(dplyr) })
source("../../helpers.R")
source("../../modules/analysis_code.R")
source("../../modules/counts.R")
source("../../modules/server_builder.R")
H <- RS_COUNTS_ENV
TEMPLATE <- normalizePath("../../examples/counts-setup")

EX <- normalizePath("../../examples/example-counts")
S <- read_setup(file.path(EX, "setup"))
BAGS <- read_bags(file.path(EX, "example-bags.csv"), bag_cols(S))
SCH <- build_schema("../../schemas/default.cfg", schema_dir = "../../schemas")
REC <- as.data.frame(read_data_file(normalizePath("../../examples/example-data.csv"), c("DATEOFDATAENTRY", SCH$fields)))
CN <- H$counts_data(BAGS, S$context, S$raw, S$cats, S$project$weight_by_rawmaterial)
in_tmp <- function(code) {
  d <- tempfile("cnt"); dir.create(d); owd <- setwd(d); on.exit({ setwd(owd); unlink(d, recursive = TRUE) }, add = TRUE)
  force(code)
}
body_rows <- function(t) t[t[[1]] != "Total", , drop = FALSE]

test_that("the counts file read from disk gives the same tables as the setup in the app", {
  cn2 <- H$read_counts(file.path(EX, "example-bags.csv"))
  expect_equal(cn2$raw, CN$raw); expect_equal(cn2$fields, CN$fields); expect_equal(cn2$attrs, CN$attrs)
  expect_equal(H$counts_table(cn2, c("LAYER", "RAWMATERIAL")), H$counts_table(CN, c("LAYER", "RAWMATERIAL")))
  expect_equal(sum(H$counts_long(cn2)$COUNT), sum(bag_pieces(BAGS, S)))
  expect_error(H$read_counts("nowhere/bags.csv"), "Can't find")
})

test_that("long tables: the same totals as Summary had, labels, order, a total row and weights", {
  t <- H$counts_table(CN, "RAWMATERIAL")
  old <- summarise_counts(BAGS, S, "RAWMATERIAL")
  b <- body_rows(t)
  expect_equal(sort(b$Pieces), sort(old$COUNT))
  expect_equal(b$`Raw material`, S$raw$label[S$raw$code %in% old$RAWMATERIAL])     # grid order, with labels
  expect_equal(t$`Raw material`[nrow(t)], "Total"); expect_equal(t$Pieces[nrow(t)], sum(bag_pieces(BAGS, S)))
  expect_equal(sum(b$Percent), 100, tolerance = 0.2)
  t2 <- H$counts_table(CN, c("SQUARE", "LAYER"))                                   # bag fields: bag weights add up
  o2 <- summarise_counts(BAGS, S, c("SQUARE", "LAYER"))
  expect_equal(body_rows(t2)$Pieces, o2$COUNT); expect_equal(body_rows(t2)$`Weight (g)`, o2$WEIGHT)
  expect_equal(t2$`Weight (g)`[nrow(t2)], sum(as_weight(BAGS$WEIGHT)))
  expect_false("Weight (g)" %in% names(H$counts_table(CN, "CATEGORY")))           # no honest weight by category
  expect_match(body_rows(H$counts_table(CN, "CATEGORY"))$Category[1], "^Chip \\(under 1 cm\\), No cortex$")
  expect_equal(H$counts_table(CN, character())$Pieces, sum(bag_pieces(BAGS, S)))
  expect_false("Total" %in% H$counts_table(CN, "LAYER", total = FALSE)$Layer)
})

test_that("raw-material weights are added up only when raw materials are weighed", {
  s <- S; s$project$weight_by_rawmaterial <- "yes"
  d <- read_bags(NULL, bag_cols(s))
  d <- op_save_bag(d, list(BAGNUMBER = "b1", LAYER = "II", N__Flint__chip = "3", W__Flint = "2.5", N__Chert__chip = "1", W__Chert = "1", WEIGHT = "3.5"), s, "new")
  cn <- H$counts_data(d, s$context, s$raw, s$cats, "yes")
  t <- H$counts_table(cn, "RAWMATERIAL")
  expect_equal(body_rows(t)$`Weight (g)`, c(2.5, 1))
  cn$weigh_raw <- FALSE
  expect_false("Weight (g)" %in% names(H$counts_table(cn, "RAWMATERIAL")))
})

test_that("cross tables put the last column across, with totals both ways", {
  t <- H$counts_table(CN, c("RAWMATERIAL", "LAYER"), layout = "cross")
  expect_equal(names(t), c("Raw material", "II", "III", "Total"))
  expect_equal(t$Total[nrow(t)], sum(bag_pieces(BAGS, S)))
  b <- body_rows(t); expect_equal(b$Total, b$II + b$III)
  long <- body_rows(H$counts_table(CN, c("RAWMATERIAL", "LAYER")))
  expect_equal(sum(long$Pieces[long$Layer == "II"]), t$II[nrow(t)])
  expect_equal(names(H$counts_table(CN, "LAYER", layout = "cross")), c("Layer", "Pieces", "Percent", "Weight (g)"))   # one column: long
})

test_that("counted and recorded pieces together, with filters", {
  t <- H$counts_table(CN, c("ARTIFACTCLASS", "RECORDING"), records = REC, layout = "cross",
                      labels = c(ARTIFACTCLASS = "Artifact class"), value_labels = list(ARTIFACTCLASS = c(Debris = "Debris (chunk or shatter)")))
  expect_equal(names(t), c("Artifact class", "Counted", "Recorded", "Total"))
  expect_equal(t$Recorded[nrow(t)], nrow(REC)); expect_equal(t$Counted[nrow(t)], sum(bag_pieces(BAGS, S)))
  expect_true("Debris (chunk or shatter)" %in% t$`Artifact class`)
  expect_equal(t$Recorded[t$`Artifact class` == "Debris (chunk or shatter)"], sum(REC$ARTIFACTCLASS == "Debris", na.rm = TRUE))
  f <- H$counts_table(CN, "RECORDING", records = REC, filters = list(LAYER = "II"))
  expect_equal(body_rows(f)$Pieces, c(sum(bag_pieces(BAGS[BAGS$LAYER == "II", ], S)), sum(REC$LAYER == "II")))
  expect_error(H$counts_table(CN, "CATEGORY", records = REC), "isn't a column of the records")
  expect_error(H$counts_table(CN, "NOPE"), "isn't a bag field")
  e <- H$counts_table(H$counts_data(BAGS[0, ], S$context, S$raw, S$cats), "LAYER")
  expect_equal(nrow(e), 0)
})

test_that("the report's code makes exactly the table the app shows", {
  spec <- counts_table_spec(c("LAYER", "ARTIFACTCLASS"), records = TRUE, filters = list(SQUARE = c("C4")), layout = "cross",
                            labels = c(ARTIFACTCLASS = "Artifact class"), value_labels = list(ARTIFACTCLASS = c(Debris = "Debris (chunk or shatter)")),
                            counts_file = file.path(EX, "example-bags.csv"))
  direct <- H$counts_table(CN, spec$by, records = REC, filters = spec$filters, layout = spec$layout, labels = spec$labels, value_labels = spec$value_labels)
  expect_equal(run_counts_table(spec, REC, CN)$table, direct)          # as in the app, with the counts in memory
  expect_equal(run_counts_table(spec, REC)$table, direct)              # as in the report, reading the file
  expect_match(run_counts_table(modifyList(spec, list(counts_file = "nowhere.csv")), REC)$error, "Can't find")
  expect_equal(counts_table_spec("LAYER", layout = "cross")$layout, "long")
  expect_equal(counts_table_title(spec, function(x) c(LAYER = "Layer", ARTIFACTCLASS = "Artifact class")[[x]]),
               "Pieces by layer and artifact class, counted and recorded")
})

test_that("the R script for a table runs on its own and prints the table", {
  in_tmp({
    dir.create("counts"); file.copy(file.path(EX, "setup"), "counts", recursive = TRUE)
    file.copy(file.path(EX, "example-bags.csv"), "counts/bags.csv"); dir.create("data")
    file.copy(normalizePath(file.path(EX, "../example-data.csv")), "data/data.csv")
    meta <- list(version = "2.1", site = "Test", data_file = "data/data.csv", schema = "default.cfg")
    for (rec in c(FALSE, TRUE)) {
      spec <- counts_table_spec(c("RAWMATERIAL", "RECORDING")[seq_len(1 + rec)], records = rec, layout = "cross", counts_file = "counts/bags.csv")
      writeLines(counts_script(spec, "Test table", meta), "t.R")
      out <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "t.R"), stdout = TRUE, stderr = TRUE)
      expect_null(attr(out, "status")); expect_true(any(grepl("Total", out)))
      if (rec) expect_true(any(grepl("Recorded", out)))
    }
  })
})

test_that("the Quarto report has the table with its code, and the PDF handout draws it", {
  spec <- counts_table_spec(c("LAYER", "RAWMATERIAL"), counts_file = "counts/bags.csv")
  items <- list(normalize_captured_entry(list(id = "a", label = "Bags by layer", type = "counts", cspec = spec, text = "Counted pieces.")))
  expect_equal(items[[1]]$type, "counts"); expect_false(is.null(items[[1]]$cspec))
  q <- quarto_report(items, list(version = "2.1", title = "T", data_file = "data/data.csv", schema = "x"))
  expect_true(any(q == "read_counts <- function(counts_file, setup_dir = file.path(dirname(counts_file), \"setup\")) {"))
  expect_true(any(grepl("^#\\| label: counts-1$", q))); expect_true(any(q == "report_table(tab)"))
  expect_true(any(grepl("counted per bag", q))); expect_true(any(q == "Counted pieces."))
  in_tmp({
    t <- H$counts_table(CN, c("LAYER", "RAWMATERIAL"))
    rs_pdf_open("t.pdf"); pg <- rs_pdf_table(t, "Bags by layer", list(site = "x"), 3, rows_per_page = 18, note = paste(rep("A note.", 120), collapse = " ")); grDevices::dev.off()
    expect_equal(pg, 3 + ceiling(nrow(t) / 18)); expect_gt(file.size("t.pdf"), 1000)
  })
})

test_that("a new setup fits the schema: its carried questions and raw materials", {
  ctx <- context_from_schema(SCH)
  expect_equal(ctx$field, c("BAGNUMBER", "SQUARE", "LAYER")); expect_equal(ctx$key, c("yes", "no", "no"))
  other <- build_schema(paste(c("[E5]", "VERSION=1", "[ID]", "TYPE=TEXT", "PROMPT=Enter the ID:", "UNIQUE=True", "CARRY=True",
                                "[UNIT]", "TYPE=TEXT", "PROMPT=Enter the unit:", "CARRY=True",
                                "[BAG]", "TYPE=TEXT", "PROMPT=Select the bag:", "CARRY=True",
                                "[RAWMATERIAL]", "TYPE=MENU", "MENU=Fine chert,Quartz", "CARRY=True",
                                "[WIDTH]", "TYPE=NUMERIC", "PROMPT=Width"), collapse = "\n"))
  ctx2 <- context_from_schema(other)
  expect_equal(ctx2$field, c("BAG", "UNIT")); expect_equal(ctx2$label, c("Bag", "Unit")); expect_equal(ctx2$key, c("yes", "no"))
  expect_null(context_from_schema(build_schema("[E5]\nVERSION=1\n[A]\nTYPE=TEXT")))
  in_tmp({
    raw <- data.frame(code = c("Fine chert", "Quartz"), label = c("Fine chert", "Quartz"))
    expect_equal(ensure_counts_setup("counts/bags.csv", TEMPLATE, raw = raw, context = ctx2), "")
    s <- read_setup("counts/setup")
    expect_equal(s$raw$code, c("Fine chert", "Quartz")); expect_equal(s$context$field, c("BAG", "UNIT")); expect_length(s$problems, 0)
  })
})

test_that("schema_match says what matches", {
  m <- schema_match(S, SCH)
  expect_equal(m$fields$ok, c(FALSE, TRUE, TRUE)); expect_equal(m$n_fields, 0)    # the bag number needn't be a question
  expect_true(m$has_raw); expect_equal(m$n_raw, 0); expect_length(m$raw_missing, 0)
  expect_equal(vapply(m$attrs, `[[`, "", "name"), c("ARTIFACTCLASS", "CORTEXPRESENCE"))
  expect_equal(m$n_attrs, 1); expect_equal(m$n_values, 1)                          # CORTEXPRESENCE, and Chip
  expect_false("SQUARE" %in% m$free); expect_true("CORTEX" %in% m$free)
  s <- S; s$raw$code[s$raw$code == "Chert"] <- "Cht"; s$raw <- s$raw[s$raw$code != "Obsidian", ]
  m2 <- schema_match(s, SCH); expect_equal(m2$n_raw, 1); expect_equal(sort(m2$raw_missing), c("Chert", "Obsidian"))
})

test_that("renaming a raw material moves its counts and weights, or adds them to an existing row", {
  s <- S; s$project$weight_by_rawmaterial <- "yes"; cols <- bag_cols(s)
  d <- read_bags(NULL, cols)
  d <- op_save_bag(d, list(BAGNUMBER = "b1", N__Chert__chip = "2", N__Flint__chip = "5", W__Chert = "1.5", W__Flint = "4"), s, "new")
  d <- op_save_bag(d, list(BAGNUMBER = "b2", N__Chert__debris = "1"), s, "new")
  s1 <- s; s1$raw$code[s1$raw$code == "Chert"] <- "Cht"
  d1 <- rename_raw_data(d, s, "Chert", "Cht")
  expect_false(any(startsWith(names(d1), "N__Chert__"))); expect_equal(d1$N__Cht__chip, c("2", NA)); expect_equal(d1$W__Cht, c("1.5", NA))
  expect_equal(sum(bag_pieces(d1, s1)), sum(bag_pieces(d, s)))
  d2 <- rename_raw_data(d, s, "Chert", "Flint")                                    # merge
  s2 <- rename_raw_setup(s, "Chert", "Flint"); expect_false("Chert" %in% s2$raw$code)
  expect_equal(d2$N__Flint__chip, c("7", NA)); expect_equal(d2$N__Flint__debris, c(NA, "1")); expect_equal(d2$W__Flint, c("5.5", NA))
  expect_equal(sum(bag_pieces(d2, s2)), sum(bag_pieces(d, s)))
  expect_equal(rename_raw_setup(s, "Chert", "Cht", "Chert (all)")$raw$label[s$raw$code == "Chert"], "Chert (all)")
  in_tmp({
    readr::write_csv(d, "bags.csv", na = "")
    res <- modify_bags("bags.csv", cols, function(cur) rename_raw_data(cur, s, "Chert", "Cht"))
    expect_true(res$ok); expect_equal(sum(bag_pieces(read_bags("bags.csv", bag_cols(s1)), s1)), 8)
  })
})

test_that("renaming bag fields and attributes, changing attribute values, adding raw materials", {
  d <- op_save_bag(read_bags(NULL, bag_cols(S)), list(BAGNUMBER = "b1", LAYER = "II", N__Flint__chip = "1"), S, "new")
  d1 <- rename_bag_field_data(d, "LAYER", "UNIT"); expect_equal(d1$UNIT, "II"); expect_false("LAYER" %in% names(d1))
  s1 <- rename_bag_field_setup(S, "LAYER", "UNIT"); expect_equal(s1$context$field, c("BAGNUMBER", "SQUARE", "UNIT"))
  expect_equal(read_bags(NULL, bag_cols(s1)) |> names() |> intersect("UNIT"), "UNIT")
  expect_error(rename_bag_field_setup(S, "LAYER", "SQUARE"), "already used")
  dx <- d; dx$UNIT <- "full"; expect_error(rename_bag_field_data(dx, "LAYER", "UNIT"), "already has values")
  s2 <- rename_attr_setup(S, "CORTEXPRESENCE", "CORTEX"); expect_equal(s2$attrs, c("ARTIFACTCLASS", "CORTEX")); expect_true("CORTEX" %in% names(s2$cats))
  expect_error(rename_attr_setup(S, "CORTEXPRESENCE", "ARTIFACTCLASS"), "already used")
  s3 <- change_attr_value_setup(S, "ARTIFACTCLASS", "Chip", "Debris"); expect_false("Chip" %in% s3$cats$ARTIFACTCLASS)
  s4 <- add_raws_setup(S, c("Flint", "Jasper"), c("Flint", "Jasper (red)")); expect_equal(tail(s4$raw$label, 1), "Jasper (red)"); expect_equal(nrow(s4$raw), nrow(S$raw) + 1)
  for (x in list(s1, s2, s3, s4)) expect_length(setup_problems(x), 0)
})

test_that("the likely match is suggested only when there's one", {
  expect_equal(suggest_match("Indet", c("Indeterminate", "Other")), "Indeterminate")
  expect_equal(suggest_match("chert", c("Chert", "FineChert")), "Chert")              # same apart from capitals first
  expect_equal(suggest_match("ARTIFACTCLASS", c("LITHICARTIFACTCLASS", "COREARTIFACTCLASS")), "")   # two candidates: none
  expect_equal(suggest_match("LAYER", c("UNIT", "SQUARE")), "")
  expect_equal(suggest_match("II", c("III", "IV")), "")                                # too short to guess
  expect_equal(suggest_match("x", character()), "")
})

test_that("the counts chart: bars in the table's order, counts or percentages, and the same code in the report", {
  t <- H$counts_table(CN, c("ARTIFACTCLASS", "RECORDING"), records = REC, total = FALSE)
  expect_equal(attr(t, "levels")$Recording, c("Counted", "Recorded"))
  p <- H$counts_chart(t)
  expect_s3_class(p, "ggplot"); expect_equal(levels(p$data$fill), c("Counted", "Recorded"))
  expect_equal(sum(p$data$Pieces), sum(bag_pieces(BAGS, S)) + nrow(REC))
  expect_match(p$labels$caption, "^n = 1,951 pieces")
  pp <- H$counts_chart(t, percent = TRUE); expect_equal(pp$labels$y, "Percent of the bar")
  expect_error(H$counts_chart(H$counts_table(CN, character())), "nothing to chart")
  spec <- counts_table_spec(c("LAYER", "RAWMATERIAL"), chart = TRUE, percent = TRUE, layout = "cross", counts_file = file.path(EX, "example-bags.csv"))
  expect_equal(spec$layout, "long"); expect_true(spec$percent)
  expect_true(any(grepl("total = FALSE", counts_code(spec)))); expect_true(any(grepl("^p <- counts_chart\\(tab, percent = TRUE\\)$", counts_code(spec))))
  r <- run_counts_table(spec, REC); expect_null(r$error); expect_s3_class(r$plot, "ggplot")
  expect_equal(r$plot$data, run_counts_table(spec, REC, CN)$plot$data)
  q <- quarto_report(list(normalize_captured_entry(list(id = "c", label = "Chart", type = "counts", cspec = spec))),
                     list(version = "2.1", title = "T", data_file = "data/data.csv", schema = "x"))
  i <- grep("^p <- counts_chart", q); expect_length(i, 1); expect_equal(q[i + 1], "p")
  expect_false(counts_table_spec(character(), chart = TRUE)$chart)
  in_tmp({
    dir.create("counts"); file.copy(file.path(EX, "setup"), "counts", recursive = TRUE); file.copy(file.path(EX, "example-bags.csv"), "counts/bags.csv")
    writeLines(c(counts_script(modifyList(spec, list(counts_file = "counts/bags.csv")), "Chart", list(version = "2.1")),
                 "ggplot2::ggsave(\"c.png\", p, width = 6, height = 4, dpi = 72)"), "c.R")
    out <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "c.R"), stdout = TRUE, stderr = TRUE)
    expect_null(attr(out, "status")); expect_true(file.exists("c.png"))
  })
})

test_that("the counts chart takes the report's group colours", {
  t <- H$counts_table(CN, c("ARTIFACTCLASS", "RECORDING"), records = REC, total = FALSE)
  e <- new.env(); e$rs_palette <- c("#111111", "#222222")
  f <- H$counts_chart; environment(f) <- e; parent.env(e) <- environment(H$counts_chart)
  b <- ggplot2::ggplot_build(f(t)); expect_true(all(unique(b$data[[1]]$fill) %in% c("#111111", "#222222")))
  b0 <- ggplot2::ggplot_build(H$counts_chart(t)); expect_true(all(unique(b0$data[[1]]$fill) %in% c("#257de0", "#f47230")))
})
