test_that("valid autoqmd metadata is read correctly", {
  # Create file and add metadata
  f <- "test-autoqmd_read_metadata-valid.qmd"
  on.exit(unlink(f), add = TRUE)

  writeLines(c(
    "",
    "<!-- autoqmd:",
    "template:",
    "  path: my_path/my_template.qmd",
    "  mtime: 2026-07-05 17:58:31",
    "dependencies: []",
    "freeze: false",
    "-->",
    "",
    "# Heading"
  ), f)

  # Read metadata
  res <- autoqmd_read_metadata(f)

  # Test output
  expect_type(res, "list")
  expect_identical(res$template$path, "my_path/my_template.qmd")
  expect_identical(res$template$mtime, "2026-07-05 17:58:31")
  expect_identical(res$dependencies, list())
  expect_identical(res$freeze, FALSE)

  # Create file and add metadata
  f2 <- "test-autoqmd_read_metadata-valid2.qmd"
  on.exit(unlink(f2), add = TRUE)

  writeLines(c(
    "",
    "<!-- autoqmd:",
    "template:",
    "  path: my_path/my_template.qmd",
    "  mtime: 2026-07-05 17:58:31",
    "dependencies:",
    "  - path: my_path/R/load_data.R",
    "    mtime: 2026-07-28 18:00:31",
    "  - path: my_path/data/my_data.csv",
    "    mtime: 2026-07-28 18:00:31",
    "freeze: true",
    "-->",
    "",
    "# Heading"
  ), f2)

  # Read metadata
  res <- autoqmd_read_metadata(f2)

  # Test output
  expect_type(res, "list")
  expect_identical(res$template$path, "my_path/my_template.qmd")
  expect_identical(res$template$mtime, "2026-07-05 17:58:31")
  expect_identical(res$dependencies[[1]]$path, "my_path/R/load_data.R")
  expect_identical(res$dependencies[[1]]$mtime, "2026-07-28 18:00:31")
  expect_identical(res$dependencies[[2]]$path, "my_path/data/my_data.csv")
  expect_identical(res$dependencies[[2]]$mtime, "2026-07-28 18:00:31")
  expect_identical(res$freeze, TRUE)
})


test_that("missing metadata errors when strict = TRUE", {
  # Create file and do not add metadata
  f <- "test-autoqmd_read_metadata-missing.qmd"
  on.exit(unlink(f), add = TRUE)

  writeLines("# No metadata here", f)

  # Read metadata
  expect_error(
    autoqmd_read_metadata(f),
    "No autoqmd metadata found"
  )
})


test_that("missing metadata returns NULL when strict = FALSE", {
  # Create file and do not add metadata
  f <- "test-autoqmd_read_metadata-missing.qmd"
  on.exit(unlink(f), add = TRUE)

  writeLines("# No metadata here", f)

  # Read metadata
  expect_null(
    autoqmd_read_metadata(f, strict = FALSE)
  )
})


test_that("missing closing marker is detected", {
  # Create file and add metadata without closing characters
  f <- "test-autoqmd_read_metadata-malformed.qmd"
  on.exit(unlink(f), add = TRUE)

  writeLines(c(
    "",
    "<!-- autoqmd:",
    "template:",
    "  path: my_path/my_template.qmd",
    "  mtime: 2026-07-05 17:58:31",
    "dependencies:",
    "  - path: my_path/R/load_data.R",
    "    mtime: 2026-07-28 18:00:31",
    "  - path: my_path/data/my_data.csv",
    "    mtime: 2026-07-28 18:00:31",
    "freeze: true",
    "",
    "# Heading"
  ), f)

  # Read metadata
  expect_error(
    autoqmd_read_metadata(f),
    "Malformed autoqmd metadata"
  )

  expect_null(
    autoqmd_read_metadata(f, strict = FALSE)
  )
})


test_that("invalid metadata structure is rejected", {
  # Create file and add metadata without right information
  f <- "test-autoqmd_read_metadata-invalid.qmd"
  on.exit(unlink(f), add = TRUE)

  writeLines(c(
    "<!-- autoqmd:",
    "foo: bar",
    "-->"
  ), f)

  # Read metadata
  expect_error(
    autoqmd_read_metadata(f),
    "Malformed autoqmd metadata"
  )

  expect_null(
    autoqmd_read_metadata(f, strict = FALSE)
  )
})


test_that("invalid arguments are rejected", {
  expect_error(
    autoqmd_read_metadata(1),
    "`child_file` must be a path to an existing file."
  )

  expect_error(
    autoqmd_read_metadata("this-file-does-not-exist.qmd"),
    "`child_file` must be a path to an existing file."
  )

  # Create file
  f <- "test-autoqmd_read_metadata-invalid.qmd"
  on.exit(unlink(f), add = TRUE)

  writeLines(c(
    "<!-- autoqmd:",
    "foo: bar",
    "-->"
  ), f)

  expect_error(
    autoqmd_read_metadata(
      f,
      strict = "yes"
    ),
    "`strict` must be a scalar logical vector."
  )

  expect_error(
    autoqmd_read_metadata(
      f,
      strict = c(TRUE, FALSE)
    ),
    "`strict` must be a scalar logical vector."
  )
})
