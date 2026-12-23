test_that("archive information is serialised correctly", {
  block <- create_warcinfo_block(c(
    software = "warc 0.1.2",
    format = "WARC File Format 1.1",
    conformsTo = "ISO 28500:2017"
  ))

  expected <- paste0(
    "software: warc 0.1.2\r\n",
    "format: WARC File Format 1.1\r\n",
    "conformsTo: ISO 28500:2017\r\n"
  )

  expect_identical(block, charToRaw(expected))
})

test_that("invalid archive information is rejected", {
  expect_error(create_warcinfo_block("unnamed"))
  expect_error(create_warcinfo_block(c(software = NA_character_)))
  expect_error(create_warcinfo_block(c(software = "a\r\nb")))
  expect_error(create_warcinfo_block(c("bad:name" = "value")))
})
