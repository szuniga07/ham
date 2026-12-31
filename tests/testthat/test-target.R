#target for the example
test_that("Maximum B1", {
  expect_equal( target(x = 100, y = 50, z = c(51, 52, 53), time = 12)$Projected[1], 50)
})
