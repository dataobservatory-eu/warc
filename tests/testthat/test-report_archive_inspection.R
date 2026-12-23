test_that("archive inspection reports basic properties", {
  inspection <- inspect_archive(
    warc_example("delini-minimal.wacz")
  )

  expect_message(
    report_archive_inspection(inspection),
    "Archive: delini-minimal.wacz"
  )

  expect_message(
    report_archive_inspection(inspection),
    "Size: 246.85 KiB"
  )

  expect_message(
    report_archive_inspection(inspection),
    "Basic inspection: passed"
  )
})

test_that("unavailable archival dates are reported", {
  file <- withr::local_tempfile()

  writeBin(
    create_warc_record(charToRaw("Example content")),
    file
  )

  expect_message(
    report_archive_inspection(inspect_archive(file)),
    "Archival date: Not declared"
  )
})
