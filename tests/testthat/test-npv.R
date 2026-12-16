#NPV for a new project
test_that("Alpha scale score for all 5 items", {
  expect_equal(round(npv(rate=.15, invest=1000000, future=c(500000, 400000, 300000, 200000, 100000),
                          maxrate = 0.25, step = 0.01)$NPV, 2), 98563.27)
})
