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
