# The feedback links and the notice about new versions.
root <- if (file.exists("helpers.R")) "." else file.path("..", "..")
if (!exists("rstone_problem_url")) source(file.path(root, "helpers.R"), chdir = TRUE)

test_that("reporting a problem opens the form with the versions filled in", {
  u <- rstone_problem_url("2.1", "R 4.5.1 on Windows 11 x64 (build 26100)")
  expect_match(u, "^https://github.com/ArmandoFalcucci/RStone/issues/new\\?template=problem\\.yml&rstone=2\\.1&system=")
  expect_false(grepl("[ ()]", u))
  expect_match(utils::URLdecode(u), "R 4.5.1 on Windows 11 x64 (build 26100)", fixed = TRUE)
  expect_match(rstone_system(), "^R [0-9.]+ on .+")
  # the parameters are fields of the form
  form <- readLines(file.path(root, ".github", "ISSUE_TEMPLATE", "problem.yml"), warn = FALSE)
  ids <- sub("^\\s*id: ", "", grep("^\\s*id: ", form, value = TRUE))
  expect_true(all(c("rstone", "system") %in% ids))
})

test_that("the notice about new versions is on unless switched off", {
  expect_true(appearance_value(list(), "update_check"))
  expect_false(appearance_value(list(update_check = FALSE), "update_check"))
})
