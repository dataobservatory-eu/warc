test_that("WARC metadata projections preserve declared information", {

  fixture <- tempfile(fileext = ".warc")
  withr::defer(unlink(fixture))

  writeBin(
    create_warc_record(charToRaw("Example content")),
    fixture
  )

  representation <- extract_warc_representation(fixture)
  provenance <- extract_warc_provenance(fixture)
  context <- extract_warc_context(fixture)
  reference <- extract_warc_reference(fixture)
  fixity <- extract_warc_fixity(fixture)
  rights <- extract_warc_rights(fixture)

  expect_identical(
    representation[[1]][["Content-Type"]],
    "application/octet-stream"
  )

  expect_identical(
    provenance[[1]][["WARC-Type"]],
    "resource"
  )

  expect_identical(
    context[[1]][["WARC-Target-URI"]],
    "https://example.org/resource"
  )

  expect_identical(
    reference[[1]][["WARC-Record-ID"]],
    names(reference)[1]
  )

  expect_length(fixity[[1]], 0L)
  expect_length(rights[[1]], 0L)

  expect_identical(names(representation), names(reference))
  expect_identical(names(provenance), names(reference))
  expect_identical(names(context), names(reference))
  expect_identical(names(fixity), names(reference))
  expect_identical(names(rights), names(reference))
})
