test_that("byte sizes use IEC binary units", {
  expect_identical(
    format_bytes(1024^(0:4)),
    c(
      "1.00 B", "1.00 KiB", "1.00 MiB",
      "1.00 GiB", "1.00 TiB"
    )
  )
})

test_that("byte sizes are rounded to two decimal places", {
  expect_identical(format_bytes(1536), "1.50 KiB")
  expect_identical(format_bytes(252776), "246.85 KiB")
  expect_identical(format_bytes(0), "0.00 B")
})

test_that("missing and empty values are preserved", {
  expect_identical(format_bytes(NA_real_), NA_character_)
  expect_identical(format_bytes(numeric()), character())
})

test_that("invalid byte sizes are rejected", {
  expect_error(format_bytes("1024"), "numeric")
  expect_error(format_bytes(-1), "non-negative")
  expect_error(format_bytes(Inf), "finite")
})
