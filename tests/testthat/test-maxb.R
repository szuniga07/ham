#maxb for the example
test_that("Maximum B1", {
  expect_equal(round(maxb(survey ~ los, hosprog)[["maxBeta"]], 3), 0.414)
})
