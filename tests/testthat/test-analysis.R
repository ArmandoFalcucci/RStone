# tests/testthat/test-analysis.R
# Charts, tables and tests come from one piece of R code: what the app shows
# and what the exported scripts and Quarto report make must be identical.
library(testthat)
suppressMessages({ library(ggplot2); library(dplyr) })
source("../../helpers.R")
source("../../modules/filter_module.R")
source("../../modules/analysis_code.R")

sch <- build_schema("../../schemas/default.cfg", schema_dir = "../../schemas")
data_path <- normalizePath("../../examples/example-data.csv")
df <- read_data_file(data_path, c("DATEOFDATAENTRY", sch$fields, "SCHEMAVERSION"))
meta <- list(version = "test", site = "Example site", data_file = data_path, schema = "default.cfg")

cases <- list(
  list("bar", "RAWMATERIAL"), list("bar", "ARTIFACTCLASS", flip = TRUE), list("bar", "ARTIFACTCLASS", g = "BURNT"),
  list("stacked", "LAYER", g = "ARTIFACTCLASS"), list("grouped", "ARTIFACTCLASS", g = "BURNT"),
  list("proportional", "LAYER", g = "RAWMATERIAL", facet = "SQUARE"),
  list("box", "ARTIFACTCLASS", y = "MAXLENGTH"), list("box", "LAYER", y = "MASS", g = "BURNT"),
  list("violin", "RAWMATERIAL", y = "MAXWIDTH", flip = TRUE),
  list("density", "MAXLENGTH", g = "ARTIFACTCLASS"), list("hist", "MAXWIDTH"),
  list("scatter", "MAXLENGTH", y = "MAXWIDTH", g = "ARTIFACTCLASS"),
  list("measures", "", fields = c("MAXLENGTH", "MAXWIDTH", "MASS")))
spec_of <- function(cs, ...) chart_spec(sch, cs[[1]], x = cs[[2]], y = cs$y %||% "", g = cs$g %||% "",
                                        facet = cs$facet %||% "", flip = isTRUE(cs$flip),
                                        fields = cs$fields %||% character(), ...)
built <- function(p) { grDevices::pdf(NULL); on.exit(grDevices::dev.off()); ggplot2::ggplot_build(p)$data }

test_that("every chart type runs on the example data, with a title, a table and n", {
  for (cs in cases) {
    r <- run_chart(spec_of(cs), df)
    expect_null(r$error)
    expect_s3_class(r$plot, "ggplot")
    expect_true(nzchar(r$plot$labels$title))
    expect_true(is.data.frame(r$table) && nrow(r$table) > 0)
    expect_equal(r$n, 60)
  }
})

test_that("an exported script reproduces the app's chart, table and test exactly", {
  for (cs in cases) {
    s <- spec_of(cs)
    app <- run_chart(s, df)
    f <- tempfile(fileext = ".R"); writeLines(enc2utf8(chart_script(s, meta)), f, useBytes = TRUE)
    env <- new.env(parent = globalenv())
    grDevices::pdf(NULL); invisible(capture.output(suppressWarnings(sys.source(f, envir = env)))); grDevices::dev.off()
    expect_equal(suppressWarnings(built(env$p)), suppressWarnings(built(app$plot)), ignore_attr = TRUE)
    expect_equal(env$tab, app$table, ignore_attr = TRUE)
    expect_identical(env$test, app$test)
    expect_identical(env$p$labels$title, app$plot$labels$title)
  }
})

test_that("a filter in the code keeps the same records as the app's filter", {
  conds <- list(list(field = "LAYER", values = "III"), list(field = "ARTIFACTCLASS", values = c("Flake", "Blade")))
  keep <- df$LAYER %in% "III" & df$ARTIFACTCLASS %in% c("Flake", "Blade")
  r <- run_chart(spec_of(list("box", "ARTIFACTCLASS", y = "MAXLENGTH"), conds = conds,
                         filter_text = "Layer is III"), df)
  expect_equal(r$n, sum(keep & !is.na(df$MAXLENGTH)))
  expect_match(r$plot$labels$caption, "Filter: Layer is III")
  blanks <- list(list(field = "TOOLBLANK", values = FILTER_BLANK))
  r2 <- run_chart(spec_of(list("bar", "ARTIFACTCLASS"), conds = blanks), df)
  expect_equal(r2$n, sum(is.na(df$TOOLBLANK) | !nzchar(df$TOOLBLANK)))
})

test_that("charts show labels in the schema's order and the tests report an effect size", {
  r <- run_chart(spec_of(list("bar", "ARTIFACTCLASS")), df)
  expect_identical(as.character(r$table[[1]]),
                   c("Flake", "Blade", "Bladelet", "Core", "Retouched tool", "Debris (chunk or shatter)"))
  expect_equal(sum(r$table$Count), 60)
  t1 <- run_chart(spec_of(list("stacked", "LAYER", g = "ARTIFACTCLASS")), df)$test
  expect_match(t1, "Cramér's V = [0-9.]+, n = 60")
  expect_identical(t1, run_chart(spec_of(list("stacked", "LAYER", g = "ARTIFACTCLASS")), df)$test)   # same p each time
  expect_match(run_chart(spec_of(list("box", "ARTIFACTCLASS", y = "MAXLENGTH")), df)$test, "Kruskal-Wallis.*Epsilon-squared")
  expect_match(run_chart(spec_of(list("scatter", "MAXLENGTH", y = "MAXWIDTH")), df)$test, "Spearman's rho.*Pearson's r")
  expect_true(is.na(run_chart(spec_of(list("hist", "MAXWIDTH")), df)$test))
})

test_that("more than eight groups fold into Other, and colours follow the group", {
  x <- factor(c(letters[1:10], "a", "a", "b"), levels = letters[1:10])
  f <- RS_HELPER_ENV$fold_groups(x)
  expect_equal(nlevels(f), 8); expect_equal(levels(f)[8], "Other")
  cols <- RS_HELPER_ENV$group_colours(factor("c", levels = c("a", "b", "c")))
  expect_equal(unname(cols["c"]), RS_HELPER_ENV$rs_palette[3])
})

test_that("a chart that can't be drawn yet says what is missing", {
  expect_match(chart_missing(spec_of(list("box", "ARTIFACTCLASS"))), "measurement for Y")
  expect_match(run_chart(spec_of(list("scatter", "")), df)$error, "X")
})

test_that("the Quarto report has text slots, the code, methods and the citation", {
  items <- list(list(type = "heading", label = "Layer III"),
                list(type = "plot", label = "Length by class", text = "Cores are the longest.",
                     spec = spec_of(list("box", "ARTIFACTCLASS", y = "MAXLENGTH"))))
  q <- quarto_report(items, c(meta, title = "Test report"))
  expect_equal(q[1], "---")
  expect_true(any(q == "title: \"Test report\""))
  expect_true(any(q == "# Layer III") && any(q == "## Length by class"))
  expect_true(any(q == "Cores are the longest."))
  expect_true(any(grepl("^<!-- Write the introduction", q)))
  expect_true(any(grepl("test_groups(d$MAXLENGTH, d$ARTIFACTCLASS)", q, fixed = TRUE)))
  expect_true(any(q == "## Data and methods") && any(q == "## References"))
  expect_true(any(grepl("Falcucci, A. (2026). RStone", q, fixed = TRUE)))
})

test_that("the citation is the same everywhere", {
  expect_match(rstone_citation("2.0"), "^Falcucci, A\\. \\(2026\\)\\. RStone: a Shiny app for recording and analysing lithic assemblages \\(version 2\\.0\\)")
  # each released version is cited with its own DOI; a version not listed yet with the all-versions DOI
  expect_match(rstone_citation("2.0"), "Zenodo. https://doi.org/10.5281/zenodo.25384281$")
  expect_match(rstone_citation("2.1"), "\\(version 2\\.1\\).*Zenodo. https://doi.org/10.5281/zenodo.25489131$")
  expect_equal(rstone_doi("9.9"), RSTONE_DOI_ALL)
  expect_true(any(grepl("doi     = {10.5281/zenodo.25384281}", rstone_bibtex("2.0"), fixed = TRUE)))
  expect_true(any(grepl("version = {2.0}", rstone_bibtex("2.0"), fixed = TRUE)))
  expect_true(any(grepl("please cite", chart_script(spec_of(cases[[1]]), meta))))
})
