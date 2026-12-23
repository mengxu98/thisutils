test_that("package scaffolding emits Markdown documentation", {
  content <- generate_content(
    "demo",
    "Example",
    "An example package.",
    "Example User",
    "user@example.org",
    "https://github.com/example/demo",
    "demo",
    "red"
  )
  expect_equal(sum(content == "#' @md"), 3L)
  expect_true(any(
    content == "#' @param ... Additional parameters to other functions."
  ))
  expect_true(any(content == "#' @source <https://github.com/example/demo>"))
  expect_true(any(grepl("<user@example.org>", content, fixed = TRUE)))
  expect_false(any(grepl("\\\\(email|url|href|link|code)\\{", content)))
  expect_silent(parse(text = content))
})
