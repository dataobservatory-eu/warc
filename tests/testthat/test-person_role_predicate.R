test_that("person_role_predicate maps bibliographic roles", {
  expect_identical(
    person_role_predicate(
      c("aut", "cur", "edt", "trl", "pbl", "ctb")
    ),
    paste0(
      "https://schema.org/",
      c(
        "author", "contributor", "editor",
        "translator", "publisher", "contributor"
      )
    )
  )
})
