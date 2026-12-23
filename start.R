# start.R  -  starts RStone
#
# Double-click "Start RStone" (Windows) or "Start RStone.command" (macOS), which runs this file,
# or run it in RStudio with:  source("start.R")
#
# The first time, it installs the R packages RStone needs, which takes a few minutes.
# Then it opens RStone in your web browser.

local({
  # Work from the RStone folder, wherever this file was started from.
  here <- NULL
  f <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(f)) here <- dirname(normalizePath(sub("^--file=", "", f[1])))
  if (is.null(here)) {
    of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
    if (!is.null(of)) here <- dirname(normalizePath(of))
  }
  if (is.null(here)) here <- getwd()
  if (!file.exists(file.path(here, "app.R"))) {
    stop("This file has to be in the RStone folder, next to app.R. ",
         "If you opened it from inside the zip file, extract the zip first and start RStone from the extracted folder.",
         call. = FALSE)
  }
  setwd(here)

  if (getRversion() < "4.2.0") {
    stop(sprintf("RStone needs R 4.2 or later, and this is R %s. Install the current R from https://cran.r-project.org/ and try again.",
                 getRversion()), call. = FALSE)
  }

  # RStone's files are UTF-8: make sure R reads them that way, even from a terminal set to another locale.
  if (!isTRUE(l10n_info()[["UTF-8"]]) && .Platform$OS.type != "windows") {
    for (loc in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break
  }

  # A personal library the packages can go into, so no administrator rights are needed.
  lib <- Sys.getenv("R_LIBS_USER")
  if (nzchar(lib)) {
    lib <- path.expand(strsplit(lib, .Platform$path.sep, fixed = TRUE)[[1]][1])
    if (!dir.exists(lib)) dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    if (dir.exists(lib)) .libPaths(c(lib, .libPaths()))
  }

  options(rstone.starting = TRUE)
  source("install.R", local = TRUE)
  options(rstone.starting = NULL)
  needed <- c("shiny", "shinydashboard", "shinyjs", "shinyWidgets", "DT", "ggplot2", "dplyr",
              "readr", "tidyr", "jsonlite", "later", "rlang", "scales")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("These R packages couldn't be installed: ", paste(missing, collapse = ", "),
         ". Check the internet connection and start RStone again.", call. = FALSE)
  }

  cat("\nStarting RStone. It opens in your web browser.\n",
      "Keep this window open while you work. To stop RStone, close this window",
      if (interactive()) " or press Esc / the red Stop button." else ".", "\n\n", sep = "")
  shiny::runApp(here, launch.browser = TRUE)
})
