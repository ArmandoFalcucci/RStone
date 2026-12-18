# tests/testthat/test-figures.R
# Figures shown with a question: FIGURE= and FIGURE_CAPTION=.
library(testthat)
source("../../helpers.R")
source("../../modules/codebook.R")

# A schema folder with one small PNG in figures/
fig_schema_dir <- function() {
  d <- tempfile("sch_"); dir.create(file.path(d, "figures"), recursive = TRUE)
  # a 1 x 1 pixel PNG
  writeBin(base64enc::base64decode(paste0("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk",
                                          "+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")),
           file.path(d, "figures", "TECH.png"))
  d
}
FIG_CFG <- "[ID]\nTYPE=TEXT\n[TECH]\nTYPE=MENU\nMENU=A1,A2\nFIGURE=figures/TECH.png\nFIGURE_CAPTION=Redrawn after Soriano et al. 2007\n[NOTE]\nTYPE=NOTE"

test_that("FIGURE and FIGURE_CAPTION are read", {
  d <- fig_schema_dir()
  sch <- build_schema(FIG_CFG, schema_dir = d)
  expect_equal(sch$FIGURES$TECH$path, "figures/TECH.png")
  expect_equal(sch$FIGURES$TECH$caption, "Redrawn after Soriano et al. 2007")
  expect_null(sch$FIGURES$NOTE)
  expect_true(file.exists(figure_file(sch, "TECH")))
  expect_null(figure_file(sch, "NOTE"))
})

test_that("a missing figure file is reported as missing, not an error", {
  sch <- build_schema("[ID]\nTYPE=TEXT\n[X]\nTYPE=TEXT\nFIGURE=figures/nothere.png", schema_dir = tempdir())
  expect_equal(sch$FIGURES$X$path, "figures/nothere.png")
  expect_null(figure_file(sch, "X"))
  expect_null(figure_src(sch, "X", tempdir()))
})

test_that("figures inside the schema folder are served by URL, others inline", {
  d <- fig_schema_dir()
  sch <- build_schema(FIG_CFG, schema_dir = d)
  src <- figure_src(sch, "TECH", served_dir = d)
  expect_match(src, "^rstone-schemas/figures/TECH\\.png\\?v=[0-9.]+$")
  other <- tempfile("elsewhere_"); dir.create(other)
  expect_match(figure_src(sch, "TECH", served_dir = other), "^data:image/png;base64,")
})

test_that("figures don't change the schema fingerprint", {
  d <- fig_schema_dir()
  with_fig    <- build_schema(FIG_CFG, schema_dir = d)
  without_fig <- build_schema(sub("FIGURE=[^\n]*\nFIGURE_CAPTION=[^\n]*\n", "", FIG_CFG), schema_dir = d)
  expect_equal(schema_fingerprint(with_fig), schema_fingerprint(without_fig))
})

test_that("the field editor writes, keeps and removes figure lines", {
  b <- build_field_block("TECH", "MENU", "Technical category", options = c("A1", "A2"),
                         figure = "figures/TECH.png", figure_caption = "After X; 2007")
  expect_match(b, "FIGURE=figures/TECH.png", fixed = TRUE)
  expect_match(b, "FIGURE_CAPTION=After X, 2007", fixed = TRUE)   # a ; would start a comment, so it becomes a comma
  # FIGURE lines are managed by the form, so they are not kept as extra lines
  expect_equal(unmanaged_block_lines(b), character(0))
  b2 <- build_field_block("TECH", "MENU", "Technical category", options = c("A1", "A2"),
                          figure = NULL, figure_caption = "ignored without a figure")
  expect_false(grepl("FIGURE", b2))
})

test_that("an uploaded figure is saved as figures/<FIELD>.<ext>", {
  d <- fig_schema_dir()
  up <- tempfile(fileext = ".png"); file.copy(file.path(d, "figures", "TECH.png"), up)
  rel <- save_figure_file("edgeAngle", up, "My drawing.PNG", schema_dir = d)
  expect_equal(rel, file.path("figures", "EDGEANGLE.png"))
  expect_true(file.exists(file.path(d, rel)))
  expect_error(save_figure_file("X", up, "notes.pdf", schema_dir = d), "PNG, JPG")
})

test_that("the codebook shows the figure with its caption", {
  d <- fig_schema_dir()
  sch <- build_schema(FIG_CFG, schema_dir = d)
  html <- codebook_html(sch, data.frame(ID = "1", TECH = "A1", NOTE = ""))
  expect_match(html, "<img src='data:image/png;base64,", fixed = TRUE)
  expect_match(html, "<figcaption>Redrawn after Soriano et al. 2007</figcaption>", fixed = TRUE)
})

test_that("the data package includes the figure file", {
  skip_if_not_installed("zip")
  d <- fig_schema_dir()
  sf <- file.path(d, "fig.cfg"); writeLines(FIG_CFG, sf)
  sch <- build_schema(sf, schema_dir = d)
  zp <- tempfile(fileext = ".zip")
  write_data_package(zp, sch, data.frame(ID = "1", TECH = "A1", NOTE = ""), schema_file = sf)
  expect_true("schema/figures/TECH.png" %in% zip::zip_list(zp)$filename)
})
