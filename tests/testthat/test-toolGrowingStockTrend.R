test_that("toolGrowingStockTrend backcasts the leading unreported years", {
  years <- c(1990, 2000, 2010, 2015, 2020, 2025)
  perHa <- new.magpie(c("AAA", "BBB", "CCC"), years, "Forest", 0)
  reported <- perHa
  # first reported year 2010, leading years hold the mean of the reported years
  perHa["AAA", , ] <- c(115, 115, 100, 110, 120, 130)
  reported["AAA", , ] <- c(0, 0, 1, 1, 1, 1)
  # first reported year 2020: trend to the last year
  perHa["BBB", , ] <- c(105, 105, 105, 105, 100, 110)
  reported["BBB", , ] <- c(0, 0, 0, 0, 1, 1)
  # a trend value below zero keeps the mean
  perHa["CCC", , ] <- c(70, 70, 20, 60, 100, 100)
  reported["CCC", , ] <- c(0, 0, 1, 1, 1, 1)

  trended <- toolGrowingStockTrend(perHa, reported)

  expect_equal(as.vector(trended["AAA", , ]), c(60, 80, 100, 110, 120, 130))
  expect_equal(as.vector(trended["BBB", , ]), c(40, 60, 80, 90, 100, 110))
  expect_equal(as.vector(trended["CCC", , ]), c(70, 70, 20, 60, 100, 100))
  expect_identical(dimnames(trended), dimnames(perHa))
})

test_that("toolGrowingStockTrend interpolates unreported years after the first reported one", {
  years <- c(1990, 2000, 2010, 2015, 2020, 2025)
  perHa <- new.magpie(c("AAA", "BBB"), years, "Forest", 0)
  reported <- perHa
  # interior blank interpolated, trailing blanks hold 2015, trend to the interpolated 2020
  perHa["AAA", , ] <- c(50, 100, 50, 120, 50, 50)
  reported["AAA", , ] <- c(0, 1, 0, 1, 0, 0)
  # a single reported year is held; no change, so the leading years stay
  perHa["BBB", , ] <- c(9, 9, 30, 9, 9, 9)
  reported["BBB", , ] <- c(0, 0, 1, 0, 0, 0)

  trended <- toolGrowingStockTrend(perHa, reported)

  expect_equal(as.vector(trended["AAA", , ]), c(90, 100, 100 + 20 * 10 / 15, 120, 120, 120))
  expect_equal(as.vector(trended["BBB", , ]), c(9, 9, 30, 30, 30, 30))
})
