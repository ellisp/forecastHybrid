# Unit tests on the cvts function
naiveForecast <- function(train) {
  result <- list()
  result$series <- train
  result$forecast <- train[length(train)]
  class(result) <- "naive_model"
  result
}

forecastFunction <- function(model, h = 12) {
  result <- list()
  result$model <- model
  freq <- tsp(model$series)[3]
  result$mean <- rep(model$forecast, h)
  tsp(result$mean) <- c(tsp(model$series)[2] + 1 / freq, tsp(model$series)[2] + h / freq,
                        freq)
  class(result) <- "forecast"
  result
}

context("Testing cvts()")
test_that("Testing invalid inputs", {
  expect_error(cvts("invalid"),
               "arguments x, windowSize, and maxHorizon must all be numeric.",
               fixed = TRUE)
  expect_error(cvts(AirPassengers, windowSize = "yes"),
               "arguments x, windowSize, and maxHorizon must all be numeric.",
               fixed = TRUE)
  expect_error(cvts(AirPassengers, windowSize = 24, maxHorizon = "yes"),
               "arguments x, windowSize, and maxHorizon must all be numeric.",
               fixed = TRUE)
  # windowSize should be an integer
  expect_error(cvts(AirPassengers, FUN = thetam, FCFUN = forecast, windowSize = 3.2),
               "The arguments windowSize, and maxHorizon must be positive integers.")
  # the ts needs to be long enough for the chosen windowSize and maxHorizon
  expect_error(cvts(AirPassengers, FUN = thetam, FCFUN = forecast, windowSize = 130,
                    maxHorizon = 12),
               "The time series must be longer than windowSize + 2 * maxHorizon.",
               fixed = TRUE)
  # windowSize must be > 0
  expect_error(cvts(AirPassengers, windowSize = 0),
               "The arguments windowSize, and maxHorizon must be positive integers.",
               fixed = TRUE)
  # maxHorizon must be > 0
  expect_error(cvts(AirPassengers, maxHorizon = 0),
               "The arguments windowSize, and maxHorizon must be positive integers.",
               fixed = TRUE)
})

test_that("Testing valid inputs", {
  set.seed(42)
  expect_no_error(cvts(USAccDeaths, FUN = thetam, FCFUN = forecast, rolling = FALSE,
                       windowSize = 24, maxHorizon = 24))
  expect_no_error(cvts(USAccDeaths, FUN = rw_model, FCFUN = forecast, rolling = TRUE,
                       windowSize = 48, maxHorizon = 12, verbose = FALSE))
  series <- rnorm(10) + 1:10
  expect_no_error(cvts(series, windowSize = 6, maxHorizon = 2, saveModels = FALSE,
                       saveForecasts = FALSE))
})

test_that("Testing accuracy.cvts()", {
  inputSeries <- ts(rnorm(8), f = 2)
  cv <- cvts(inputSeries, windowSize = 4, maxHorizon = 2)
  expect_no_error(accuracy(cv))
  expect_warning(accuracy(f = cv)) # deprecated syntax f=
  expect_s3_class(accuracy(cv), "data.frame")
  expect_identical(nrow(accuracy(cv)), 2L)
  expect_true(all(c("ME", "RMSE", "MAE") %in% names(accuracy(cv))))
})

test_that("Extract forecasts works", {
  cv <- cvts(AirPassengers, FUN = naiveForecast, FCFUN = forecastFunction, rolling = TRUE,
             windowSize = 1, maxHorizon = 1)

  laggedForecasts <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 1L))
  orig <- window(AirPassengers, end = c(1960L, 11L))

  expect_equal(laggedForecasts, orig) # nolint: expect_identical_linter
  # Extraction with other dates should work
  secondLagged <- window(lag(extractForecasts(cv, 1)), start = c(1950L, 1L))
  expect_identical(length(laggedForecasts) - length(secondLagged), 12L)

  # Invalid horizons should fail
  expect_error(extractForecasts(cv, horizon = 2),
               "Cannot extract forecasts with a horizon greater than the model maxHorizon")
  # Other extraction horizons should work
  cv <- cvts(AirPassengers, FUN = naiveForecast, FCFUN = forecastFunction, rolling = TRUE,
             windowSize = 3, maxHorizon = 3, horizonAverage = TRUE)
  extraction1 <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 1L))
  extraction2 <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 2L))
  extraction3 <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 3L))
  expect_identical(length(extraction1) - length(extraction2), 1L)
  expect_identical(length(extraction2) - length(extraction3), 1L)

  # Appropriate first/last elements are NA
  expect_true(all(is.na(head(extraction1, 2))))
  expect_true(all(is.na(tail(extraction1, 2))))
  expect_true(all(is.na(head(extraction2, 1))))
  expect_true(all(is.na(tail(extraction2, 2))))
  expect_true(all(is.na(tail(extraction3, 2))))

  # Only first/last elements can be NA
  expect_false(anyNA(head(tail(extraction1, -2), -2)))
  expect_false(anyNA(head(tail(extraction2, -1), -2)))
  expect_false(anyNA(head(extraction3, -2)))
})

test_that("Time series partitions work", {
  slices <- tsPartition(AirPassengers, TRUE, 1, 1)
  trainIndices <- Map(function(x) x$trainIndices, slices)
  allTrainIndices <- Reduce(c, trainIndices)
  expect_identical(allTrainIndices, seq(1L, length(AirPassengers) - 1, 1L))

  testIndices <- Map(function(x) x$testIndices, slices)
  allTestIndices <- Reduce(c, testIndices)
  expect_identical(allTestIndices, seq(2L, length(AirPassengers), 1L))
})

test_that("Rolling forecasts work", {
  cv <- cvts(USAccDeaths, FUN = naiveForecast, FCFUN = forecastFunction,
             rolling = TRUE, windowSize = 1, maxHorizon = 1)

  forecasts <- vapply(cv$forecasts, function(x) x[[2]], numeric(1))
  trainSeries <- vapply(cv$forecasts, function(x) x[[1]]$series, numeric(1))
  expect_identical(USAccDeaths[1:(length(USAccDeaths) - 1)], trainSeries)
  expect_identical(USAccDeaths[1:(length(USAccDeaths) - 1)], forecasts)
})

test_that("Additional parameters can be passed to fitting functions", {
  cv <- cvts(AirPassengers, FUN = ets, FCFUN = forecast, rolling = FALSE, windowSize = 12,
             maxHorizon = 12, model = "MAM")

  etsFit <- ets(window(AirPassengers, end = c(1959, 12)), model = "MAM")

  ## The call objects alone are different seemingly because of the do.call used in cvts
  # so tests for identical result objects won't work
  etsWithCall <- forecast(etsFit, 12)
  etsWithoutCall <- etsWithCall[setdiff(names(etsWithCall), c("model", "call"))]
  fcLastWithoutCall <- cv$forecasts[[11]][setdiff(names(cv$forecasts[[11]]),
                                                  c("model", "call"))]
  # Fitted values and confidence intervals should be the same, however
  expect_true(all.equal(fcLastWithoutCall$lower, etsWithoutCall$lower))
  expect_true(all.equal(fcLastWithoutCall$mean, etsWithoutCall$mean))
  expect_true(all.equal(fcLastWithoutCall$upper, etsWithoutCall$upper))
  expect_true(all.equal(fcLastWithoutCall$method, etsWithoutCall$method))
  expect_true(all.equal(fitted(fcLastWithoutCall), fitted(etsWithoutCall)))
})

test_that("xreg is properly used", {
  ## Ensure xreg is ignored when a model that does not accept xreg is used
  series <- ts(rnorm(14), f = 2)
  maxHorizon <- 2
  windowSize <- 7
  expect_warning(cvts(series, FUN = thetam, windowSize = windowSize, maxHorizon = maxHorizon,
                      xreg = data.frame(x = rnorm(series))),
                 "Ignoring xreg parameter since fitting function does not accept xreg")

  ## Ensure xreg is ignored when NULL
  cv <- cvts(series, nnetar, xreg = NULL, windowSize = windowSize, maxHorizon = maxHorizon)
  xregForEachModel <- Map(function(x) x$xreg, cv$models)
  xregAllModels <- Reduce(c, xregForEachModel)
  expect_null(xregAllModels)

  ## Ensure xreg is used when a model accepts xreg and xreg is a vector
  series <- ts(rnorm(144), f = 2)
  maxHorizon <- 2
  windowSize <- 136
  xreg <-  runif(length(series))
  cv <- cvts(series, nnetar, maxHorizon = maxHorizon,
             xreg = xreg, windowSize = windowSize)

  xregsAllModels <- Map(function(x) x$xreg, cv$models)
  xregsLast <- xregsAllModels[[length(xregsAllModels)]]
  expect_identical(xreg[1:(length(series) - maxHorizon)], as.numeric(xregsLast))
})

test_that("cvts works with hybridModel and xreg", {
  set.seed(123)
  series <- ts(rnorm(36), start = c(1999, 1), frequency = 12)
  x <- ts(rnorm(36), start = c(1999, 1), frequency = 12)
  xMat <- cbind(x)

  ## Issue #96: xreg passed via a.args with FUN = hybridModel
  cvArgs <- cvts(series, FUN = hybridModel, models = "an",
                 rolling = TRUE, windowSize = 32,
                 a.args = list(xreg = xMat), maxHorizon = 2,
                 verbose = FALSE)
  expect_s3_class(cvArgs, "cvts")
  expect_identical(dim(residuals(cvArgs)), c(3L, 2L))
  expect_equal(cvArgs$xreg, as.matrix(xMat))
  slicesRolling <- tsPartition(series, rolling = TRUE, windowSize = 32, maxHorizon = 2)
  for (i in seq_along(cvArgs$models)) {
    expectedXreg <- as.matrix(xMat)[slicesRolling[[i]]$trainIndices, , drop = FALSE]
    expect_true(cvArgs$models[[i]]$xreg$auto.arima)
    expect_false(cvArgs$models[[i]]$xreg$nnetar)
    expect_identical(unname(cvArgs$models[[i]]$auto.arima$xreg), unname(expectedXreg))
  }

  ## Direct xreg passed to cvts() with FUN = hybridModel
  cvDirect <- cvts(series, FUN = hybridModel, models = "an",
                   rolling = FALSE, windowSize = 30,
                   xreg = xMat, maxHorizon = 2,
                   verbose = FALSE)
  expect_s3_class(cvDirect, "cvts")
  expect_identical(dim(residuals(cvDirect)), c(3L, 2L))
  expect_equal(cvDirect$xreg, as.matrix(xMat))
  slicesDirect <- tsPartition(series, rolling = FALSE, windowSize = 30, maxHorizon = 2)
  for (i in seq_along(cvDirect$models)) {
    expectedXreg <- as.matrix(xMat)[slicesDirect[[i]]$trainIndices, , drop = FALSE]
    expect_true(cvDirect$models[[i]]$xreg$auto.arima)
    expect_true(cvDirect$models[[i]]$xreg$nnetar)
    expect_identical(unname(cvDirect$models[[i]]$auto.arima$xreg), unname(expectedXreg))
    expect_identical(unname(cvDirect$models[[i]]$nnetar$xreg), unname(expectedXreg))
  }

  ## Identical multi-column mts and plain matrix xreg inputs
  t1 <- ts(rnorm(36), start = c(1999, 1), frequency = 12)
  t2 <- ts(rnorm(36), start = c(1999, 1), frequency = 12)
  mtsXreg <- cbind(t1, t2)
  matXreg <- cbind(as.numeric(t1), as.numeric(t2))
  cvMtsMat <- cvts(series, FUN = hybridModel, models = "an",
                   rolling = FALSE, windowSize = 32, maxHorizon = 2,
                   a.args = list(xreg = mtsXreg), n.args = list(xreg = matXreg),
                   verbose = FALSE)
  expect_s3_class(cvMtsMat, "cvts")
  expect_equal(unname(cvMtsMat$models[[1]]$auto.arima$xreg),
               unname(matXreg[1:32, , drop = FALSE]))
  expect_equal(unname(cvMtsMat$models[[1]]$nnetar$xreg),
               unname(matXreg[1:32, , drop = FALSE]))

  cvDirectMts <- cvts(series, FUN = hybridModel, models = "an",
                      rolling = FALSE, windowSize = 32, maxHorizon = 2,
                      xreg = mtsXreg, a.args = list(xreg = matXreg),
                      verbose = FALSE)
  expect_s3_class(cvDirectMts, "cvts")
  expect_equal(unname(cvDirectMts$models[[1]]$auto.arima$xreg),
               unname(matXreg[1:32, , drop = FALSE]))

  ## stlm with method = "arima" and ets in ensemble
  cvStlm <- cvts(series, FUN = hybridModel, models = "aes",
                 s.args = list(method = "arima"),
                 rolling = FALSE, windowSize = 30,
                 xreg = xMat, maxHorizon = 2,
                 verbose = FALSE)
  expect_true(cvStlm$models[[1]]$xreg$auto.arima)
  expect_true(cvStlm$models[[1]]$xreg$stlm)

  ## Warning when no selected hybridModel component accepts xreg
  expect_warning(cvts(series, FUN = hybridModel, models = "et",
                      windowSize = 30, maxHorizon = 2,
                      xreg = xMat, verbose = FALSE),
                 "Ignoring xreg parameter since fitting function does not accept xreg")

  ## Error on conflicting xreg arguments
  otherX <- matrix(rnorm(36), ncol = 1)
  expect_error(cvts(series, FUN = hybridModel, models = "an",
                    windowSize = 30, maxHorizon = 2,
                    a.args = list(xreg = xMat), n.args = list(xreg = otherX)),
               "All component model xreg arguments must be identical when used in cvts().",
               fixed = TRUE)
  expect_error(cvts(series, FUN = hybridModel, models = "an",
                    windowSize = 30, maxHorizon = 2,
                    xreg = xMat, a.args = list(xreg = otherX)),
               "Conflicting xreg arguments passed to cvts() and hybridModel() model args.",
               fixed = TRUE)
})

test_that("Custom FUN and FCFUN", {
  # stlm from "forecast" package
  FUN <- function(x) forecast::stlm(x) # nolint
  FCFUN <- function(x, h) forecast::forecast(x, h = h) # nolint
  series <- wineind
  windowSize <- 152
  expect_no_error(cvts(wineind, FUN = FUN, FCFUN = FCFUN, windowSize = windowSize))
  # lm from "stats" package
  FCFUN <- function(x, h) { # nolint
    dat <- data.frame(x = seq_along(x), y = x)
    mod <- lm(y ~ x, data = dat)
    newx <- data.frame(x = (length(x) + 1):(length(x) + h))
    pred <- predict(mod, newx)
    result <- list()
    result$mean <- pred
    result
  }
  series <- ts(rnorm(6), f = 2)
  expect_no_error(cvts(series, FCFUN = FCFUN, windowSize = 4, maxHorizon = 1))
})

test_that("Test parallel for UNIX and Windows", {
  series <- ts(rnorm(10), f = 2)
  cvSerial <- cvts(series, FUN = stlm, windowSize = 6, maxHorizon = 2, num.cores = 1)
  cvParallel <- cvts(series, FUN = stlm, windowSize = 6, maxHorizon = 2, num.cores = 2)
  expect_named(cvSerial, names(cvParallel))
  expect_null(cvSerial$xreg)
  expect_null(cvParallel$xreg)
  expect_identical(cvSerial$x, cvParallel$x)
  expect_identical(cvSerial$residuals, cvParallel$residuals)
  expect_identical(cvSerial$forecasts, cvParallel$forecasts)
  expect_true(all.equal(length(cvSerial$models), length(cvParallel$models), 3))

  # Fake Windows if we're on UNIX to test the parallel::makeCluster code branch. Fortunately
  # this works on UNIX too
  testthat::local_mocked_bindings(.platformOS = function() "windows")
  cvParallelWindows <- cvts(series, FUN = stlm, windowSize = 6, maxHorizon = 2, num.cores = 2)
  expect_named(cvSerial, names(cvParallelWindows))
  expect_null(cvParallelWindows$xreg)
  expect_identical(cvSerial$x, cvParallelWindows$x)
  expect_identical(cvSerial$residuals, cvParallelWindows$residuals)
  expect_identical(cvSerial$forecasts, cvParallelWindows$forecasts)
  expect_true(all.equal(length(cvSerial$models), length(cvParallelWindows$models), 3))
  # If we manually hack the number of cores in the parallel to 1, these objects should be the same
  cvParallelWindows$params$num.cores <- 1
  expect_equal(cvSerial, cvParallelWindows) # nolint: expect_identical_linter
  # The Windows code for package namespaces is tricky, so test another forecasting function
  # from a package outside of the "forecast" package
  windowSize <- 6
  maxHorizon <- 2
  cvAR <- cvts(series, FUN = ar, windowSize = windowSize, maxHorizon = maxHorizon, num.cores = 2)
  cvAR2 <- cvts(series, FUN = ar, windowSize = windowSize, maxHorizon = maxHorizon, num.cores = 2,
                extraPackages = "stats")
  numForecasts <- as.integer((length(series) - windowSize) / maxHorizon)
  expect_named(cvAR, names(cvAR2))
  expect_null(cvAR$xreg)
  expect_null(cvAR2$xreg)
  expect_identical(cvAR$x, cvAR2$x)
  expect_identical(cvAR$residuals, cvAR2$residuals)
  expect_identical(cvAR$forecasts, cvAR2$forecasts)
  expect_length(cvAR$models, numForecasts)
  expect_length(cvAR2$models, numForecasts)

  # A custom function should work the same way
  armodel <- function(...) ar(...)
  cvAR3 <- cvts(series, FUN = armodel, windowSize = windowSize, maxHorizon = maxHorizon,
                num.cores = 2, verbose = FALSE, extraPackages = "stats")
  expect_named(cvAR, names(cvAR3))
  expect_null(cvAR3$xreg)
  expect_identical(cvAR$x, cvAR3$x)
  expect_identical(cvAR$residuals, cvAR3$residuals)
  expect_length(cvAR$forecasts, length(cvAR3$forecasts))
  expect_length(cvAR$models, numForecasts)
  expect_length(cvAR3$models, numForecasts)

  # Code coverage report does not correctly capture the %dopar% code on a UNIX socket, so run
  # one more example to cover the parameters even though we do more extensive tests elsewhere
  # and are repeating ourselves
  simpleXreg <- cbind(rnorm(length(series)))
  cvQuiet <- cvts(series, FUN = stlm, windowSize = 6, maxHorizon = 2, num.cores = 2,
                  saveForecasts = FALSE, saveModels = FALSE, xreg = simpleXreg,
                  method = "arima")
  expect_null(cvQuiet$forecasts)
  expect_null(cvQuiet$models)
  expect_equal(cvQuiet$xreg, simpleXreg)
  # lm from "stats" package
  FCFUN <- function(x, h) { # nolint
    dat <- data.frame(x = seq_along(x), y = x)
    mod <- lm(y ~ x, data = dat)
    newx <- data.frame(x = (length(x) + 1):(length(x) + h))
    pred <- predict(mod, newx)
    result <- list()
    result$mean <- pred
    result
  }
  series <- ts(rnorm(6), f = 2)
  expect_no_error(cvts(series, FCFUN = FCFUN, windowSize = 4, maxHorizon = 1))
})

test_that("Extra options for cvts", {
  series <- ts(rnorm(12), f = 2)
  maxHorizon <- 2
  windowSize <- 6
  cv <- cvts(series, FUN = stlm, windowSize = windowSize, maxHorizon = maxHorizon, num.cores = 1,
             saveModels = TRUE, saveForecasts = TRUE)
  expect_s3_class(cv, "cvts")
  expect_type(cv$models, "list")
  expect_type(cv$forecasts, "list")
  expect_s3_class(cv$forecasts[[1]], "forecast")
  xregMat <- matrix(rnorm(2 * length(series)), ncol = 2)
  xregMat <- cbind(seq_along(series), 10 * sort(runif(series)))
  colnames(xregMat) <- c("a", "b")
  cv2 <- cvts(series, FUN = Arima, windowSize = windowSize, maxHorizon = maxHorizon, num.cores = 2,
              saveModels = FALSE, saveForecasts = FALSE, xreg = xregMat)
  expect_s3_class(cv2, "cvts")
  expect_null(cv2$models)
  expect_null(cv2$forecasts)
  expect_equal(cv2$x, series)
  expect_equal(xregMat, cv2$xreg)
  # using non-rolling forests, expect correct dimensions from CV object and residuals
  numForecasts <- floor((length(series) - windowSize) / maxHorizon)
  expect_equal(nrow(cv$residuals), numForecasts)
  expect_equal(ncol(cv$residuals), maxHorizon)
  expect_length(cv$forecasts, numForecasts)
  for (individualForecast in cv$forecasts) {
    expect_s3_class(individualForecast, "forecast")
    expect_equal(length(individualForecast$mean), maxHorizon)
  }
  for (individualModel in cv$models) {
    expect_s3_class(individualModel, "stlm")
  }
  expect_length(cv$models, numForecasts)

  expect_equal(nrow(cv2$residuals), numForecasts)
  expect_equal(ncol(cv2$residuals), maxHorizon)

  # cv with saved models/forecasts should match cv without
  cv3 <- cvts(series, FUN = Arima, windowSize = windowSize, maxHorizon = maxHorizon, num.cores = 2,
              saveModels = TRUE, saveForecasts = TRUE, xreg = xregMat)
  expect_equal(cv2$residuals, cv3$residuals)
  expect_equal(cv2$xreg, cv3$xreg)
  expect_equal(cv3$xreg, xregMat)
  iterCount <- 0
  for (individualModel in cv3$models) {
    expect_s3_class(individualModel, "Arima")
    expect_equal(colnames(individualModel$xreg), colnames(xregMat))
    expect_lte(nrow(individualModel$xreg), nrow(xregMat))
    expect_equal(ncol(individualModel$xreg), ncol(xregMat))
    # Forecast xreg should grow and match x
    expect_length(individualModel$x, windowSize + iterCount * maxHorizon)
    expect_equal(nrow(individualModel$xreg), length(individualModel$x))
    expect_length(individualModel$fitted, length(individualModel$x))
    expect_length(individualModel$residuals, length(individualModel$x))
    expect_equal(individualModel$fitted + individualModel$residuals, individualModel$x)
    # individual xreg and x should match expected input
    expect_identical(individualModel$xreg, xregMat[seq_len(nrow(individualModel$xreg)), ])
    expect_identical(individualModel$x, tsSubsetWithIndices(series, seq_along(individualModel$x)))
    iterCount <- iterCount + 1
  }
})

# These tests are more compute intensive and can push over the CRAN allowed time limit.
skip_on_cran()

test_that("Examples from docs", {
  # simple example with ets
  cvmod <- cvts(AirPassengers, FUN = ets, saveModels = FALSE, saveForecasts = FALSE,
                windowSize = 72, maxHorizon = 24)
  expect_s3_class(cvmod, "cvts")
  expect_length(cvmod, 6L)
  expect_null(cvmod$xreg)

  # hybridModel for cross validation
  maxHorizon <- 11L
  windowSize <- 48L
  cvmod2 <- cvts(USAccDeaths, FUN = hybridModel,
                 FCFUN = function(mod, h) forecast(mod, h = h, PI = FALSE),
                 rolling = FALSE, windowSize = windowSize, maxHorizon = maxHorizon)
  expect_s3_class(cvmod2, "cvts")
  expect_null(cvmod2$xreg)
  expect_length(cvmod2, 6L)
  numForecasts <- as.integer((length(USAccDeaths) - windowSize) / maxHorizon)
  expect_identical(dim(cvmod2$residuals), c(numForecasts, maxHorizon))
  expect_equal(length(cvmod2$forecasts), numForecasts)
  for (fc in cvmod2$forecasts) {
    expect_equal(length(fc$mean), maxHorizon)
  }
})
