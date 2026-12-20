context("Testing levels for prediction intervals")
test_that("forecast nnetar prediction intervals with different levels work", {
  set.seed(23456)
  inputSeries <- ts(rnorm(5), f = 2)
  # prediction intervals are corrected when between 0 and 1 and equivalent to 0 to 100 range
  hm <- hybridModel(inputSeries, models = "fx")
  fcOrig <- forecast(hm, level = c(10, 70))
  fcCorrected <- forecast(hm, level = c(0.1, 0.7))
  expect_identical(fcOrig$level, fcCorrected$level)
  expect_identical(fcOrig, fcCorrected)

  # extra erroneous arguments don't impact the forecast
  fcBogus <- forecast(hm, level = c(10, 70), bogus = "xyz")
  expect_identical(fcOrig, fcBogus)

  # the individual models should have the same components
  expect_identical(sort(names(fcOrig$arfima)), sort(names(fcOrig$thetam)))

  # combination with PI.combination = "mean" should be less extreme than default "extreme"
  fcMean <- forecast(hm, level = c(10, 70), PI.combination = "mean")
  expect_identical(fcMean$mean, fcOrig$mean)
  expect_true(all(fcMean$upper <= fcOrig$upper))
  expect_true(all(fcMean$lower >= fcOrig$lower))

  # level needs to be numeric
  expect_error(suppressWarnings(forecast(hm, level = NULL)))
  expect_error(suppressWarnings(forecast(hm, level = vector())))
  expect_error(forecast(hm, level = list(NA, NULL)))
  expect_error(forecast(hm, level = NA))
  expect_error(forecast(hm, level = c(10, "c")))
  expect_error(forecast(hm, level = c(10, NA)))
  expect_error(forecast(hm, level = list(10, 90)))

  # warnings when prediction intervals are not finite
  series <- ts(seq(10^306, 10^307, length.out = 100), f = 2)
  hm2 <- hybridModel(series, "es")
  expect_warning(forecast(hm2, h = 20), "Prediction intervals are not finite.", fixed = TRUE)

  # forecast with nnetar and PI = TRUE is very slow, so use few npaths
  hm3 <- hybridModel(inputSeries, models = "afn", weights = "equal")
  expect_no_error(forecast(hm3, h = 48, npaths = 10))
  expect_no_error(forecast(hm3, h = 48, level = c(70, 80, 90, 95), npaths = 10))
})
