test_that("source validation preserves manifest order", {
  directory <- withr::local_tempdir()

  files <- file.path(directory, c("a.txt", "b.txt"))
  writeLines("Example", files[1])
  file.create(files[2])

  manifest <- data.frame(
    file = files[c(2, 1, 2)]
  )

  expect_identical(
    validate_warc_sources(manifest),
    normalizePath(
      manifest$file,
      winslash = "/", mustWork = TRUE
    )
  )
})

test_that("missing files and directories are rejected", {
  directory <- withr::local_tempdir()

  expect_error(
    validate_warc_sources(data.frame(
      file = file.path(directory, "missing.txt")
    )),
    "Source files do not exist"
  )

  expect_error(
    validate_warc_sources(data.frame(file = directory)),
    "Source paths must not be directories"
  )
})



# Source accessibility ----------------------------------------------------

test_that("unreadable source files are rejected", {
  directory <- withr::local_tempdir()

  files <- file.path(directory, c("readable.txt", "unreadable.txt"))

  writeLines("Readable resource", files[1L])
  writeLines("Unreadable resource", files[2L])

  testthat::local_mocked_bindings(
    file.access = function(names, mode = 0L) {
      expect_identical(mode, 4L)
      ifelse(names == files[2L], -1L, 0L)
    },
    .package = "base"
  )

  manifest <- data.frame(file = files)

  expect_error(
    validate_warc_sources(manifest),
    "Source files are not readable: .*unreadable.txt"
  )

  expect_true(all(file.exists(files)))
  expect_identical(readLines(files[1L]), "Readable resource")
  expect_identical(readLines(files[2L]), "Unreadable resource")
})
