library(testthat)

test_check_dir <- file.path("tests", "testthat")
test_dir(
  if (dir.exists(test_check_dir)) test_check_dir else "testthat",
  reporter = "progress"
)
