test_that("mergestatistics replaces an existing file atomically", {
  # on Windows, renaming onto a file that another process has open fails
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "runs"))
  overview <- file.path(dir, "overview.rds")
  saveRDS(data.table::data.table(.id = "old", user = "tester"), file = overview, version = 2)
  stats <- list(user = "tester", date = "2026-12-11", modelstat = 1, runtime = 1,
                config = data.frame(title = "first run", stringsAsFactors = FALSE))
  save(stats, file = file.path(dir, "runs", "run1.rda"))

  # a reader holding the old version open must not see the new one half written
  held <- file(overview, open = "rb")
  withr::defer(close(held))
  before <- readBin(overview, what = "raw", n = 1e6)

  mergestatistics(dir = file.path(dir, "runs"), file = overview)

  expect_identical(readBin(held, what = "raw", n = length(before)), before)
  expect_true(inherits(readRDS(overview), "data.table"))
  expect_equal(length(list.files(dir, pattern = "[.]tmp$")), 0)
})
