#maxb for the example
test_that("Maximum B1", {
  expect_equal(round(maxb(x= hosprog$los, y= hosprog$survey)[["maxBeta"]], 3), 0.414)
})
