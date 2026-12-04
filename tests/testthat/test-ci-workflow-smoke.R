# Temporary fork-only fixture for changed-file lint.
test_that("a basic expression evaluates as expected", {
  expect_identical(1L + 1L, 2L)
})
