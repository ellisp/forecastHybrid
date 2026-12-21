# Unit tests on the hybridModel function
context("Testing forecast.hybridModel()")
test_that("Testing invalid inputs", {
  inputSeries <- ts(rnorm(24), f = 2)
  hModel <- hybridModel(inputSeries)
  # time series too short
  expect_error(hybridModel(numeric(), models = "ae"),
               "The time series must have observations",
               fixed = TRUE)
  # h must be positive
  expect_error(forecast(object = hModel, h = -1L),
               "The forecast horizon h must be a positive integer.",
               fixed = TRUE)
  # h must be numeric
  expect_error(forecast(object = hModel, h = "a"),
               "The forecast horizon h must be a positive integer.",
               fixed = TRUE)
  # h should be an integer
  expect_error(forecast(object = hModel, h = 3.2),
               "The forecast horizon h must be a positive integer.",
               fixed = TRUE)
  # xreg should be a matrix
  expect_error(forecast(object = hModel, xreg = "1"),
               "The supplied xreg must be numeric, matrix, or data.frame.",
               fixed = TRUE)
  # matrix should be numeric
  expect_error(forecast(object = hModel, h = 5,
                        xreg = matrix("a", nrow = 5, ncol = 2)),
               "The supplied xreg must be numeric.",
               fixed = TRUE)
  # s3 forecast method should take a hybridModel object only
  expect_error(forecast.hybridModel("a"),
               "The object must be constructed from hybridModel().",
               fixed = TRUE)
})

test_that("Testing prediction intervals", {
  set.seed(5)
  inputSeries <- ts(rgamma(10, 1), f = 2)
  mod <- hybridModel(inputSeries, models = "at")
  h <- 100
  fc <- forecast(mod, h = h, PI.combination = "extreme")
  arimaForecast <- forecast(mod$auto.arima, h = h)
  tbatsForecast <- forecast(mod$tbats, h = h)

  # Default PI.combination = "extreme" should guarantee PI as pessimistic as any component
  expect_true(all(arimaForecast$upper <= fc$upper))
  expect_true(all(tbatsForecast$upper <= fc$upper))
  expect_true(all(arimaForecast$lower >= fc$lower))
  expect_true(all(tbatsForecast$lower >= fc$lower))

  # Test  with PI.combination = "mean"
  fc <- forecast(mod, h = h, PI.combination = "mean")
  expect_true(all(xor(arimaForecast$upper <= fc$upper, tbatsForecast$upper <= fc$upper)))
  expect_true(all(xor(arimaForecast$lower >= fc$lower, tbatsForecast$lower >= fc$lower)))
})

test_that("Test problem scenarios with xreg", {
  set.seed(15)
  inputSeries <- ts(rnorm(5), f = 2)
  mm <- matrix(runif(length(inputSeries)), nrow = length(inputSeries))
  # stlm only works with xreg when method = "arima" is passed in s.args
  expect_error(hybridModel(inputSeries, models = "afns",
                           a.args = list(xreg = mm),
                           s.args = list(xreg = mm)))
  aa <- hybridModel(inputSeries, models = "aefnst",
                    a.args = list(xreg = mm),
                    n.args = list(xreg = mm),
                    s.args = list(xreg = mm, method = "arima"))

  # If xreg is used and no h is provided, overwrite h
  newXreg <- matrix(rnorm(3), nrow = 3)
  tmp <- forecast(aa, xreg = newXreg, npaths = 5)
  expect_true(is.forecast(tmp))
  expect_length(tmp$mean, nrow(newXreg))
  # If nrow(xreg) != h, issue a warning but set h <- nrow(xreg)
  expect_warning(forecast(aa, h = 10, xreg = newXreg, PI = FALSE),
                 "The number of rows in xreg should match h. Setting h to nrow(xreg).",
                 fixed = TRUE)

  # Valid forecast properties
  expect_no_error(forecast(aa, xreg = newXreg, PI = FALSE))
  expect_length(forecast(aa, xreg = newXreg, PI = FALSE)$mean, nrow(newXreg))
  expect_true(is.forecast(forecast(aa, xreg = newXreg, PI = FALSE)))
  # Prediction intervals for nnetar are nondeterministic; moreover, constructing the
  # PI are slow, so we won't run tests for this.
  expect_error(forecast(aa, xreg = mm, level = 110),
               "Prediction interval out of range",
               fixed = TRUE)
  # Fan should generate 17 prediction intervals
  fc <- forecast(aa, xreg = newXreg, h = nrow(newXreg), fan = TRUE, npaths = 20)
  expect_true(is.forecast(fc))
  expect_identical(ncol(fc$upper), 17L)
  expect_identical(ncol(fc$lower), 17L)
  expect_length(fc$mean, nrow(newXreg))
})

test_that("Testing forecasts with xreg", {
  # Test a simple et model
  set.seed(5)
  inputSeries <- ts(rnorm(5), f = 2)
  hm <- hybridModel(inputSeries, models = "et")
  expect_no_error(forecast(hm))

  # Test xregs
  inputSeries <- subset(wineind, end = 48)
  testLength <- 12
  mm <- matrix(runif(length(inputSeries)), nrow = length(inputSeries))
  fm <- matrix(runif(testLength), nrow = testLength)
  hm <- hybridModel(inputSeries, models = "afx",
                    a.args = list(xreg = mm),
                    x.args = list(xreg = mm))
  fc <- forecast(hm, h = testLength, xreg = fm)

  # xreg and h need to match
  expect_warning(forecast(hm, h = NULL, xreg = fm),
                 "The number of rows in xreg should match h. Setting h to nrow(xreg).",
                 fixed = TRUE)
  expect_warning(forecast(hm, h = testLength - 1, xreg = fm),
                 "The number of rows in xreg should match h. Setting h to nrow(xreg).",
                 fixed = TRUE)
  expect_warning(forecast(hm, h = testLength + 1, xreg = fm),
                 "The number of rows in xreg should match h. Setting h to nrow(xreg).",
                 fixed = TRUE)

  # No xreg provided
  expect_error(forecast(hm, h = testLength),
               "`xreg` must have the same number of columns as the regressors in the fitted model.",
               fixed = TRUE)
  fc <- forecast(hm, h = testLength, xreg = fm)
  expect_all_true(as.numeric(fc$mean) > 0)
  expect_length(fc$mean, testLength)
})

test_that("Testing mixed models with and without xreg", {
  set.seed(24)
  inputSeries <- head(wineind, 48)
  mm <- matrix(rnorm(length(inputSeries)), nrow = length(inputSeries))
  newXreg <- matrix(rnorm(3), nrow = 3)
  # Fit the model using xreg for only one individual component
  # Forecast should still work (previous bug). Verify the forecasts differ from models without
  # xreg when using PI.combination = "mean"
  modx <- hybridModel(inputSeries, models = "af", a.args = list(xreg = mm))
  mod <- hybridModel(inputSeries, models = "af")
  fcastx <- forecast(modx, xreg = newXreg, PI.combination = "mean")
  fcast <- forecast(mod, h = nrow(newXreg), PI.combination = "mean")
  expect_length(fcastx$mean, length(fcast$mean))
  expect_identical(tsp(fcastx$mean), tsp(fcast$mean))
  expect_all_false(as.numeric(fcastx$mean) == as.numeric(fcast$mean))
  expect_all_false(as.logical(fcastx$upper == fcast$upper))
  expect_all_false(as.logical(fcastx$lower == fcast$lower))

  modx <- hybridModel(inputSeries, models = "fn", n.args = list(xreg = mm))
  mod <- hybridModel(inputSeries, models = "fn")
  fcastx <- forecast(modx, xreg = newXreg, PI = FALSE)
  fcast <- forecast(mod, h = nrow(newXreg), PI = FALSE)
  expect_length(fcastx$mean, length(fcast$mean))
  expect_identical(tsp(fcastx$mean), tsp(fcast$mean))
  expect_all_false(as.numeric(fcastx$mean) == as.numeric(fcast$mean))

  modx <- hybridModel(inputSeries, models = "sf", s.args = list(xreg = mm, method = "arima"))
  mod <- hybridModel(inputSeries, models = "sf")
  fcastx <- forecast(modx, xreg = newXreg, PI.combination = "mean")
  fcast <- forecast(mod, h = nrow(newXreg), PI.combination = "mean")
  expect_length(fcastx$mean, length(fcast$mean))
  expect_identical(tsp(fcastx$mean), tsp(fcast$mean))
  expect_all_false(as.numeric(fcastx$mean) == as.numeric(fcast$mean))
  expect_all_false(as.logical(fcastx$upper == fcast$upper))
  expect_all_false(as.logical(fcastx$lower == fcast$lower))

  modx <- hybridModel(inputSeries, models = "sx", x.args = list(xreg = mm))
  mod <- hybridModel(inputSeries, models = "sx")
  fcastx <- forecast(modx, xreg = newXreg, PI.combination = "mean")
  fcast <- forecast(mod, h = nrow(newXreg), PI.combination = "mean")
  expect_length(fcastx$mean, length(fcast$mean))
  expect_identical(tsp(fcastx$mean), tsp(fcast$mean))
  expect_all_false(as.numeric(fcastx$mean) == as.numeric(fcast$mean))
  expect_all_false(as.logical(fcastx$upper == fcast$upper))
  expect_all_false(as.logical(fcastx$lower == fcast$lower))
})

test_that("Testing numeric or matrix xreg forms", {
  set.seed(100)
  # single feature xreg should return same results when passed as matrix or numeric
  len <- h <- 24
  dat <- ts(runif(len), f = 2)
  xreg <- rnorm(len)
  xregMat <- matrix(xreg)
  hmMat <- hybridModel(dat, "as", a.args = list(xreg = xregMat),
                       s.args = list(xreg = xregMat, method = "arima"))
  matFc <- forecast(hmMat, h = h, xreg = xregMat)
  fc <- forecast(hmMat, h = h, xreg = xreg)
  # Forecasts where the new xreg is a matrix or numeric should match
  expect_true(all.equal(fc$mean, matFc$mean))

  # a model trained with a vector xreg should produce the same forecasts when using a matrix xreg
  hm <- hybridModel(dat, "as", a.args = list(xreg = xreg),
                    s.args = list(xreg = xreg, method = "arima"))
  fc <- forecast(hm, h = h, xreg = xreg)
  expect_true(all.equal(fc$mean, matFc$mean))
  matFc <- forecast(hm, xreg = xregMat)
  expect_true(all.equal(fc$mean, matFc$mean))
})

test_that("Testing that xreg improves forecasts", {
  # forecast xreg with multiple meaningful xreg
  set.seed(5)
  len <- 240 # should be mod 4 for building the xreg
  expect_identical(len %% 4, 0)
  ts <- ts(arima.sim(n = len, list(ar = c(0.8, -0.2), ma = c(-0.2, 0.8)), sd = 1), f = 3)
  xreg <- as.matrix(data.frame(x1 = rep_len(0:1, len), x2 = rep_len(0:4, len)))
  ts <- ts + xreg[, "x1"] + xreg[, "x2"]
  # Ensure we have enough data to differentiate the benefits of adding xreg
  aa <- auto.arima(ts)
  aaXreg <- auto.arima(ts, xreg = xreg)
  expect_lt(AIC(aaXreg), AIC(aa))
  trainIndices <- seq(len) <= len * 0.9
  trainTestDivide <- len * 0.9
  xregTrain <- xreg[trainIndices, ]
  xregTest <- xreg[!trainIndices, ]
  tsTrain <- subset(ts, end = trainTestDivide)
  tsTest <- subset(ts, start = trainTestDivide + 1)
  aa <- auto.arima(tsTrain)
  aaXreg <- auto.arima(tsTrain, xreg = xregTrain)
  expect_lt(accuracy(forecast(aaXreg, xreg = xregTrain))[1, "MASE"],
            accuracy(forecast(aa))[1, "MASE"])
  # Now that we're confident our xreg is useful, proceed with the hybridModel tests of xreg
  hm <- hybridModel(tsTrain, models = "as", s.args = list(method = "arima"))

  h <- nrow(xregTest)
  hmFc <- forecast(hm, h = h)
  expect_length(hmFc$mean, h)
  # Test with several different xregs
  for (colIndex in list(1, 2, 1:2)) {
    xrTrain <- as.matrix(xregTrain[, colIndex])
    xrTest <- as.matrix(xregTest[, colIndex])
    hmXreg <- hybridModel(tsTrain, models = "as",
                          a.args = list(xreg = xrTrain),
                          s.args = list(xreg = xrTrain, method = "arima"))
    # Base models should work
    expect_no_error(forecast(hmXreg$auto.arima, xreg = xrTest))
    expect_no_error(forecast(hmXreg$stlm, xreg = xrTest))
    hmXregFc <- forecast(hmXreg, xreg = xrTest)
    expect_length(hmFc$mean, length(hmXregFc$mean))
    # Model with xreg should be better than model without
    expect_lt(AIC(hmXreg$auto.arima), AIC(hm$auto.arima))
  }
})

test_that("Testing standalone parity forecasting models", {
  set.seed(99)
  inputSeries <- ts(c(12.1, 15, 14.1, 18.1, 16, 20.1), start = 1970, frequency = 2)
  # nnetar is not deterministic so don't test it
  hm <- hybridModel(inputSeries, models = "aefstxz")
  aa <- auto.arima(inputSeries)
  ee <- ets(inputSeries)
  ff <- thetam(inputSeries)
  ss <- stlm(inputSeries)
  tt <- tbats(inputSeries)
  xx <- arfima(inputSeries)
  zz <- snaive(inputSeries)
  aafc <- forecast(aa)
  hmaafc <- forecast(hm$auto.arima)
  expect_equal(hmaafc$mean, aafc$mean)
  expect_equal(hmaafc$upper, aafc$upper)
  expect_equal(hmaafc$lower, aafc$lower)

  eefc <- forecast(ee)
  hmeefc <- forecast(hm$ets)
  expect_equal(hmeefc$mean, eefc$mean)
  expect_equal(hmeefc$upper, eefc$upper)
  expect_equal(hmeefc$lower, eefc$lower)

  fffc <- forecast(ff)
  hmfffc <- forecast(hm$thetam)
  expect_equal(fffc$mean, hmfffc$mean)
  expect_equal(fffc$upper, hmfffc$upper)
  expect_equal(fffc$lower, hmfffc$lower)

  ssfc <- forecast(ss)
  hmssfc <- forecast(hm$stlm)
  expect_equal(ssfc$mean, hmssfc$mean)
  expect_equal(ssfc$upper, hmssfc$upper)
  expect_equal(ssfc$lower, hmssfc$lower)

  xxfc <- forecast(xx)
  hmxxfc <- forecast(hm$arfima)
  expect_equal(xxfc$mean, hmxxfc$mean)
  expect_equal(xxfc$upper, hmxxfc$upper)
  expect_equal(xxfc$lower, hmxxfc$lower)

  ttfc <- forecast(tt)
  hmttfc <- forecast(hm$tbats)
  expect_equal(ttfc$mean, hmttfc$mean)
  expect_equal(ttfc$upper, hmttfc$upper)
  expect_equal(ttfc$lower, hmttfc$lower)

  zzfc <- zz
  hmzzfc <- forecast(hm$snaive)
  expect_equal(zzfc$mean, hmzzfc$mean)
  expect_equal(zzfc$upper, hmzzfc$upper)
  expect_equal(zzfc$lower, hmzzfc$lower)
})

test_that("Testing standalone parity forecasting models with single lambda", {
  set.seed(99)
  inputSeries <- ts(c(12.1, 15, 14.1, 18.1, 16, 20.1), start = 1969, frequency = 2)
  # nnetar is not deterministic so don't test it
  hm <- hybridModel(inputSeries, models = "aefstxz", lambda = 0.7)
  aa <- auto.arima(inputSeries, lambda = 0.7)
  ee <- ets(inputSeries, lambda = 0.7)
  #ff <- thetam(inputSeries, lambda = 0.7)
  ss <- stlm(inputSeries, lambda = 0.7)
  tt <- tbats(inputSeries, lambda = 0.7)
  xx <- arfima(inputSeries, lambda = 0.7)
  zz <- snaive(inputSeries, lambda = 0.7)
  aafc <- forecast(aa)
  hmaafc <- forecast(hm$auto.arima)
  expect_equal(hmaafc$mean, aafc$mean)
  expect_equal(hmaafc$upper, aafc$upper)
  expect_equal(hmaafc$lower, aafc$lower)

  eefc <- forecast(ee)
  hmeefc <- forecast(hm$ets)
  expect_equal(hmeefc$mean, eefc$mean)
  expect_equal(hmeefc$upper, eefc$upper)
  expect_equal(hmeefc$lower, eefc$lower)
#~ Currently not implemented but will soon be using theta_model() from "forecast" package
#~   fffc <- forecast(ff)
#~   hmfffc <- forecast(hm$thetam)
#~   expect_equal(fffc$mean, hmfffc$mean)
#~   expect_equal(fffc$upper, hmfffc$upper)
#~   expect_equal(fffc$lower, hmfffc$lower)

  ssfc <- forecast(ss)
  hmssfc <- forecast(hm$stlm)
  expect_equal(ssfc$mean, hmssfc$mean)
  expect_equal(ssfc$upper, hmssfc$upper)
  expect_equal(ssfc$lower, hmssfc$lower)

  xxfc <- forecast(xx)
  hmxxfc <- forecast(hm$arfima)
  expect_equal(xxfc$mean, hmxxfc$mean)
  expect_equal(xxfc$upper, hmxxfc$upper)
  expect_equal(xxfc$lower, hmxxfc$lower)

  ttfc <- forecast(tt)
  hmttfc <- forecast(hm$tbats)
  expect_equal(ttfc$mean, hmttfc$mean)
  expect_equal(ttfc$upper, hmttfc$upper)
  expect_equal(ttfc$lower, hmttfc$lower)

  zzfc <- zz
  hmzzfc <- forecast(hm$snaive)
  expect_equal(zzfc$mean, hmzzfc$mean)
  expect_equal(zzfc$upper, hmzzfc$upper)
  expect_equal(zzfc$lower, hmzzfc$lower)
})

test_that("Testing standalone parity forecasting models with xreg", {
  set.seed(99)
  inputSeries <- ts(beaver1$temp[50:68], f = 6)
  xreg <- as.matrix(beaver1[50:68, "activ", drop = FALSE])
  xregTest <- as.matrix(beaver1[69:76, "activ", drop = FALSE])
  # nnetar is not deterministic so don't test it
  hm <- hybridModel(inputSeries, models = "aefstxz", a.args = list(xreg = xreg),
                    s.args = list(method = "arima", xreg = xreg), x.args = list(xreg = xreg))
  aa <- auto.arima(inputSeries, xreg = xreg)
  ee <- ets(inputSeries)
  ff <- thetam(inputSeries)
  ss <- stlm(inputSeries, method = "arima", xreg = xreg)
  tt <- tbats(inputSeries)
  xx <- arfima(inputSeries, xreg = xreg)
  zz <- snaive(inputSeries)
  aafc <- forecast(aa, xreg = xregTest)
  hmaafc <- forecast(hm$auto.arima, xreg = xregTest)
  expect_equal(hmaafc$mean, aafc$mean)
  expect_equal(hmaafc$upper, aafc$upper)
  expect_equal(hmaafc$lower, aafc$lower)

  eefc <- forecast(ee)
  hmeefc <- forecast(hm$ets)
  expect_equal(hmeefc$mean, eefc$mean)
  expect_equal(hmeefc$upper, eefc$upper)
  expect_equal(hmeefc$lower, eefc$lower)

  fffc <- forecast(ff)
  hmfffc <- forecast(hm$thetam)
  expect_equal(fffc$mean, hmfffc$mean)
  expect_equal(fffc$upper, hmfffc$upper)
  expect_equal(fffc$lower, hmfffc$lower)

  ssfc <- forecast(ss, xreg = xregTest)
  hmssfc <- forecast(hm$stlm, xreg = xregTest)
  expect_equal(ssfc$mean, hmssfc$mean)
  expect_equal(ssfc$upper, hmssfc$upper)
  expect_equal(ssfc$lower, hmssfc$lower)

  xxfc <- forecast(xx, xreg = xregTest)
  hmxxfc <- forecast(hm$arfima, xreg = xregTest)
  expect_equal(xxfc$mean, hmxxfc$mean)
  expect_equal(xxfc$upper, hmxxfc$upper)
  expect_equal(xxfc$lower, hmxxfc$lower)

  ttfc <- forecast(tt)
  hmttfc <- forecast(hm$tbats)
  expect_equal(ttfc$mean, hmttfc$mean)
  expect_equal(ttfc$upper, hmttfc$upper)
  expect_equal(ttfc$lower, hmttfc$lower)

  zzfc <- zz
  hmzzfc <- forecast(hm$snaive)
  expect_equal(zzfc$mean, hmzzfc$mean)
  expect_equal(zzfc$upper, hmzzfc$upper)
  expect_equal(zzfc$lower, hmzzfc$lower)
})

test_that("Testing standalone parity forecasting models with xreg and unique lambdas", {
  set.seed(99)
  inputSeries <- ts(beaver1$temp[50:68], f = 6)
  xreg <- as.matrix(beaver1[50:68, "activ", drop = FALSE])
  xregTest <- as.matrix(beaver1[69:76, "activ", drop = FALSE])
  # nnetar is not deterministic so don't test it
  hm <- hybridModel(inputSeries, models = "aefstxz", a.args = list(xreg = xreg, lambda = 0.1),
                    e.args = list(lambda = 0.2),
                    s.args = list(method = "arima", xreg = xreg, lambda = 0.3),
                    t.args = list(lambda = 0.4),
                    x.args = list(xreg = xreg, lambda = 0.5),
                    z.args = list(lambda = 0.6))
  aa <- auto.arima(inputSeries, xreg = xreg, lambda = 0.1)
  ee <- ets(inputSeries, lambda = 0.2)
  ff <- thetam(inputSeries)
  ss <- stlm(inputSeries, method = "arima", xreg = xreg, lambda = 0.3)
  tt <- tbats(inputSeries, lambda = 0.4)
  xx <- arfima(inputSeries, xreg = xreg, lambda = 0.5)
  zz <- snaive(inputSeries, lambda = 0.6)
  aafc <- forecast(aa, xreg = xregTest)
  hmaafc <- forecast(hm$auto.arima, xreg = xregTest)
  expect_equal(hmaafc$mean, aafc$mean)
  expect_equal(hmaafc$upper, aafc$upper)
  expect_equal(hmaafc$lower, aafc$lower)

  eefc <- forecast(ee)
  hmeefc <- forecast(hm$ets)
  expect_equal(hmeefc$mean, eefc$mean)
  expect_equal(hmeefc$upper, eefc$upper)
  expect_equal(hmeefc$lower, eefc$lower)

  fffc <- forecast(ff)
  hmfffc <- forecast(hm$thetam)
  expect_equal(fffc$mean, hmfffc$mean)
  expect_equal(fffc$upper, hmfffc$upper)
  expect_equal(fffc$lower, hmfffc$lower)

  ssfc <- forecast(ss, xreg = xregTest)
  hmssfc <- forecast(hm$stlm, xreg = xregTest)
  expect_equal(ssfc$mean, hmssfc$mean)
  expect_equal(ssfc$upper, hmssfc$upper)
  expect_equal(ssfc$lower, hmssfc$lower)

  xxfc <- forecast(xx, xreg = xregTest)
  hmxxfc <- forecast(hm$arfima, xreg = xregTest)
  expect_equal(xxfc$mean, hmxxfc$mean)
  expect_equal(xxfc$upper, hmxxfc$upper)
  expect_equal(xxfc$lower, hmxxfc$lower)

  ttfc <- forecast(tt)
  hmttfc <- forecast(hm$tbats)
  expect_equal(ttfc$mean, hmttfc$mean)
  expect_equal(ttfc$upper, hmttfc$upper)
  expect_equal(ttfc$lower, hmttfc$lower)

  zzfc <- zz
  hmzzfc <- forecast(hm$snaive)
  expect_equal(zzfc$mean, hmzzfc$mean)
  expect_equal(zzfc$upper, hmzzfc$upper)
  expect_equal(zzfc$lower, hmzzfc$lower)
})

test_that("Testing standalone parity forecasting models with xreg and mixed and unique lambdas", {
  set.seed(99)
  inputSeries <- ts(beaver1$temp[50:68], f = 6)
  xreg <- as.matrix(beaver1[50:68, "activ", drop = FALSE])
  xregTest <- as.matrix(beaver1[69:76, "activ", drop = FALSE])
  # nnetar is not deterministic so don't test it
  hm <- hybridModel(inputSeries, models = "aefstxz", a.args = list(xreg = xreg, lambda = 0.1),
                    s.args = list(method = "arima", xreg = xreg, lambda = 0.3),
                    t.args = list(lambda = 0.4),
                    x.args = list(xreg = xreg),
                    z.args = list(lambda = 0.6),
                    lambda = 0.9)
  aa <- auto.arima(inputSeries, xreg = xreg, lambda = 0.1)
  ee <- ets(inputSeries, lambda = 0.9) # use shared lambda
  ff <- thetam(inputSeries)
  ss <- stlm(inputSeries, method = "arima", xreg = xreg, lambda = 0.3)
  tt <- tbats(inputSeries, lambda = 0.4)
  xx <- arfima(inputSeries, xreg = xreg, lambda = 0.9) # use shared lambda
  zz <- snaive(inputSeries, lambda = 0.6)
  aafc <- forecast(aa, xreg = xregTest)
  hmaafc <- forecast(hm$auto.arima, xreg = xregTest)
  expect_equal(hmaafc$mean, aafc$mean)
  expect_equal(hmaafc$upper, aafc$upper)
  expect_equal(hmaafc$lower, aafc$lower)

  eefc <- forecast(ee)
  hmeefc <- forecast(hm$ets)
  expect_equal(hmeefc$mean, eefc$mean)
  expect_equal(hmeefc$upper, eefc$upper)
  expect_equal(hmeefc$lower, eefc$lower)

  fffc <- forecast(ff)
  hmfffc <- forecast(hm$thetam)
  expect_equal(fffc$mean, hmfffc$mean)
  expect_equal(fffc$upper, hmfffc$upper)
  expect_equal(fffc$lower, hmfffc$lower)

  ssfc <- forecast(ss, xreg = xregTest)
  hmssfc <- forecast(hm$stlm, xreg = xregTest)
  expect_equal(ssfc$mean, hmssfc$mean)
  expect_equal(ssfc$upper, hmssfc$upper)
  expect_equal(ssfc$lower, hmssfc$lower)

  xxfc <- forecast(xx, xreg = xregTest)
  hmxxfc <- forecast(hm$arfima, xreg = xregTest)
  expect_equal(xxfc$mean, hmxxfc$mean)
  expect_equal(xxfc$upper, hmxxfc$upper)
  expect_equal(xxfc$lower, hmxxfc$lower)

  ttfc <- forecast(tt)
  hmttfc <- forecast(hm$tbats)
  expect_equal(ttfc$mean, hmttfc$mean)
  expect_equal(ttfc$upper, hmttfc$upper)
  expect_equal(ttfc$lower, hmttfc$lower)

  zzfc <- zz
  hmzzfc <- forecast(hm$snaive)
  expect_equal(zzfc$mean, hmzzfc$mean)
  expect_equal(zzfc$upper, hmzzfc$upper)
  expect_equal(zzfc$lower, hmzzfc$lower)
})
