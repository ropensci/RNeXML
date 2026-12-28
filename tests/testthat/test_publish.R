context("publish")

test_that("publishing functions are defunct", {
  expect_error(nexml_publish(), class = "defunctError")
  expect_error(nexml_figshare(), class = "defunctError")
})
