# install.R  -  run once to set up packages
# Usage:  Rscript install.R     (from terminal)
#     or: source("install.R")   (inside R)
# start.R runs it for you each time, so this is only needed on its own to check the packages.

pkgs <- c(
  "shiny", "shinydashboard", "shinyjs", "shinyWidgets",
  "DT",
  "ggplot2", "dplyr", "readr", "tidyr",
  "jsonlite", "later", "rlang", "scales",
  "base64enc",   # for IMAGE field preview
  "readxl",      # for importing XLSForms and Excel data
  "foreign",     # for importing E4 .dbf tables (usually comes with R)
  "shinyAce",    # the Schema file editor: line numbers, colours, find and replace
  "zip",         # for the data-package download
  "rmarkdown",   # to render the Quarto report (Quarto itself comes with RStudio)
  "testthat"     # for unit tests in tests/testthat/
)

to_install <- setdiff(pkgs, rownames(installed.packages()))
if (length(to_install)) {
  message("Installing: ", paste(to_install, collapse = ", "),
          "\nThis takes a few minutes the first time.")
  install.packages(to_install, repos = "https://cloud.r-project.org")
} else if (!isTRUE(getOption("rstone.starting"))) {
  message("All required packages already installed.")
}

invisible(lapply(pkgs, function(p) {
  ok <- requireNamespace(p, quietly = TRUE)
  if (!ok || !isTRUE(getOption("rstone.starting"))) message(if (ok) "[ok] " else "[FAIL] ", p)
}))

if (!isTRUE(getOption("rstone.starting"))) {
  cat("\nStart RStone with the Start RStone file in this folder, or here with:\n  source(\"start.R\")\n",
      "\nRun unit tests:\n  testthat::test_dir('tests/testthat')\n\n", sep = "")
}
