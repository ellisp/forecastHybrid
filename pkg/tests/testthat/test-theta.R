context("Testing theta method")
test_that("the forecast(thetam(...)) returns the same results as thetaf(...)", {
  # real seasonal data
  fc1 <- thetaf(AirPassengers, h = 12)
  fc2 <- forecast(thetam(AirPassengers), h = 12)
  expect_s3_class(fc2, "forecast")
  expect_identical(sort(names(fc1)), sort(names(fc2)))
  expect_identical(fc1$level, fc2$level)
  expect_equal(fc1$residuals, fc2$residuals) # nolint expect_identical_linter
  expect_equal(fc2$mean, fc1$mean) # nolint: expect_identical_linter
  expect_equal(fc2$upper, fc1$upper) # nolint: expect_identical_linter
  expect_equal(fc2$lower, fc1$lower) # nolint: expect_identical_linter

  # simulated seasonal data
  x <- ts(rnorm(100) + c(0, 1, 2, 3), frequency = 4)
  expect_equal(forecast(thetam(x), h = 4)$mean, thetaf(x, h = 4)$mean) # nolint: expect_identical_linter

  # simulated non-seasonal data
  x <- ts(rnorm(100))
  expect_equal(forecast(thetam(x), h = 4)$mean, thetaf(x, h = 4)$mean) # nolint: expect_identical_linter

  # fan
  fan1 <- forecast(thetam(AirPassengers), fan = TRUE)
  fan2 <- thetaf(AirPassengers, fan = TRUE)
  expect_identical(fc1$level, fc2$level)
  expect_equal(sum(fan1$upper - fan2$upper), 0) # nolint: expect_identical_linter
  expect_equal(sum(fan1$lower - fan2$lower), 0) # nolint: expect_identical_linter

  # arbitrary level
  fan1 <- forecast(thetam(AirPassengers), level = c(75, 90))
  fan2 <- thetaf(AirPassengers, level = c(75, 90))
  expect_equal(sum(fan1$upper - fan2$upper), 0) # nolint: expect_identical_linter
  expect_equal(sum(fan1$lower - fan2$lower), 0) # nolint: expect_identical_linter

  # another example
  fc1 <- thetaf(Nile)
  fc2 <- forecast(thetam(Nile))
  expect_equal(sum(fc2$mean - fc1$mean), 0) # nolint: expect_identical_linter
  expect_equal(sum(fc2$upper - fc1$upper), 0) # nolint: expect_identical_linter
  expect_equal(sum(fc2$lower - fc1$lower), 0) # nolint: expect_identical_linter

  fc3 <- forecast(thetam(Nile), level = c(0.7, 0.9))
  expect_equal(sum(fc3$mean - fc1$mean), 0) # nolint: expect_identical_linter
  expect_lt(sum(fc3$upper - fc1$upper), 0)
  expect_gt(sum(fc3$lower - fc1$lower), 0)

  # series with missing data
  suppressWarnings(fan1 <- forecast(thetam(gold), fan = TRUE))
  suppressWarnings(fan2 <- thetaf(gold, fan = TRUE))
  expect_equal(fan1$mean, fan2$mean) # nolint: expect_identical_linter
  expect_equal(fan1$upper, fan2$upper) # nolint: expect_identical_linter
  expect_equal(fan1$lower, fan2$lower) # nolint: expect_identical_linter
})

test_that("invalid inputs to thetam", {
  expect_error(thetam("hello"), "y should be numeric", fixed = TRUE)
  expect_error(thetam(mtcars), "y should be a univariate time series", fixed = TRUE)
  shortSeries <- ts(rnorm(6), f = 7)
  expect_error(thetam(shortSeries), "there is not enough data to run the theta model", fixed = TRUE)
})

test_that("hybrid models with theta give same results as when done manually", {
  mod1 <- hybridModel(gas, models = "fs")
  fc1 <- forecast(mod1, h = 12)
  fc2a <- forecast(stlm(gas), h = 12)
  fc2b <- thetaf(gas, h = 12)
  expect_identical(sum((fc2a$mean + fc2b$mean) / 2 - fc1$mean), 0)
})

test_that("Generic `forecast` methods work on thetam objects", {
  mod1 <- thetam(wineind)
  mod2 <- thetam(rnorm(100))
  expect_no_error(plot(mod1))
  expect_no_error(plot(mod2))
  expect_no_error(forecast(mod1))
  expect_error(forecast(mod1, level = 101), "Confidence limit out of range", fixed = TRUE)
  expect_no_error(accuracy(mod1))
  expect_no_error(residuals(mod1))
  expect_no_error(fitted(mod1))
})
