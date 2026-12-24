test_that("R and warc are described as software agents", {
  result <- software_agent_triples(
    "https://example.org/activity"
  )

  expect_length(result, 10L)
  expect_equal(sum(grepl("prov#SoftwareAgent", result)), 2L)
  expect_equal(sum(grepl("prov#wasAssociatedWith", result)), 2L)
  expect_equal(sum(grepl("schema.org/softwareVersion", result)), 2L)
})

test_that("software versions are observed correctly", {
  result <- software_agent_triples(
    "https://example.org/activity"
  )

  expect_true(any(grepl(
    paste0('"', getRversion(), '"'),
    result,
    fixed = TRUE
  )))

  expect_true(any(grepl(
    paste0('"', utils::packageVersion("warc"), '"'),
    result,
    fixed = TRUE
  )))
})

test_that("software agent descriptions are deterministic", {
  subject <- "https://example.org/activity"

  expect_identical(
    software_agent_triples(subject),
    software_agent_triples(subject)
  )
})
