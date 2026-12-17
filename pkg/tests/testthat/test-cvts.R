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

context("Testing input for cvts()")
test_that("Testing invalid inputs", {
  expect_error(cvts("invalid"))
  # useHorizon must be > 0
  expect_error(cvts(AirPassengers, FUN = thetam, FCFUN = forecast, useHorizon = 0L))
  # windowSize should be an integer
  expect_error(cvts(AirPassengers, FUN = thetam, FCFUN = forecast, windowSize = 3.2))
  expect_error(cvts(AirPassengers, FUN = thetam, FCFUN = forecast, windowSize = 130,
                    maxHorizon = 12))
  # windowSize must be > 0
  expect_error(cvts(AirPassengers, windowSize = 0))
  # maxHorizon must be > 0
  expect_error(cvts(AirPassengers, maxHorizon = 0))
})

test_that("Testing valid inputs", {
  expect_error(cvts(USAccDeaths, FUN = thetam, FCFUN = forecast, rolling = FALSE,
                    windowSize = 48, maxHorizon = 12), NA)
  expect_error(cvts(USAccDeaths, FUN = thetam, FCFUN = forecast, rolling = TRUE,
                    windowSize = 48, maxHorizon = 12, verbose = FALSE), NA)
  expect_error(cvts(rnorm(94), saveModels = FALSE, saveForecasts = FALSE), NA)
})

test_that("Testing accuracy.cvts()", {
  inputSeries <- ts(rnorm(8), f = 2)
  cv <- cvts(inputSeries, windowSize = 4, maxHorizon = 2)
  expect_error(accuracy(cv), NA)
  expect_warning(accuracy(f = cv)) # deprecated syntax f=
  expect_s3_class(accuracy(cv), "data.frame")
  expect_equal(nrow(accuracy(cv)), 2)
  expect_true(all(c("ME", "RMSE", "MAE") %in% names(accuracy(cv))))
})

test_that("Extract forecasts works", {
  cv <- cvts(AirPassengers, FUN = naiveForecast, FCFUN = forecastFunction, rolling = TRUE,
             windowSize = 1, maxHorizon = 1)

  laggedForecasts <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 1L))
  orig <- window(AirPassengers, end = c(1960L, 11L))

  expect_equal(laggedForecasts, orig)
  # Extraction with other dates should work
  secondLagged <- window(lag(extractForecasts(cv, 1)), start = c(1950L, 1L))
  expect_equal(length(laggedForecasts) - length(secondLagged), 12)

  # Invalid horizons should fail
  expect_error(extractForecasts(cv, horizon = 2),
               "Cannot extract forecasts with a horizon greater than the model maxHorizon")
  # Other extraction horizons should work
  cv <- cvts(AirPassengers, FUN = naiveForecast, FCFUN = forecastFunction, rolling = TRUE,
             windowSize = 3, maxHorizon = 3, horizonAverage = TRUE)
  extraction1 <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 1L))
  extraction2 <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 2L))
  extraction3 <- window(lag(extractForecasts(cv, 1)), start = c(1949L, 3L))
  expect_equal(length(extraction1) - length(extraction2), 1)
  expect_equal(length(extraction2) - length(extraction3), 1)

  # Appropriate first/last elements are NA
  expect_true(all(is.na(head(extraction1, 2))))
  expect_true(all(is.na(tail(extraction1, 2))))
  expect_true(all(is.na(head(extraction2, 1))))
  expect_true(all(is.na(tail(extraction2, 2))))
  expect_true(all(is.na(tail(extraction3, 2))))

  # Only first/last elements can be NA
  expect_true(!all(is.na(head(tail(extraction1, -2), -2))))
  expect_true(!all(is.na(head(tail(extraction2, -1), -2))))
  expect_true(!all(is.na(head(extraction3, -2))))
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
  cv <- cvts(AirPassengers, FUN = naiveForecast, FCFUN = forecastFunction,
             rolling = TRUE, windowSize = 1, maxHorizon = 1)

  forecasts <- vapply(cv$forecasts, function(x) x[[2]], numeric(1))
  trainSeries <- vapply(cv$forecasts, function(x) x[[1]]$series, numeric(1))
  expect_identical(AirPassengers[1:(length(AirPassengers) - 1)], trainSeries)
  expect_identical(AirPassengers[1:(length(AirPassengers) - 1)], forecasts)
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

test_that("Custom FUN and FCFUN", {
  # stlm from "forecast" package
  FUN <- function(x) forecast::stlm(x) # nolint
  FCFUN <- function(x, h) forecast::forecast(x, h = h) # nolint
  series <- wineind
  windowSize <- 152
  expect_error(cvts(wineind, FUN = FUN, FCFUN = FCFUN, windowSize = windowSize), NA)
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
  expect_error(cvts(series, FCFUN = FCFUN, windowSize = 4, maxHorizon = 1), NA)
})

test_that("Parity when 1 vs 2 cores used", {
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
  expect_equal(cvSerial, cvParallelWindows)
  # The Windows code for package namespaces is tricky, so test another forecasting function
  # from a package outside of the "forecast" package
  cvAR <- cvts(series, FUN = ar, windowSize = 6, maxHorizon = 2, num.cores = 2)
  cvAR2 <- cvts(series, FUN = ar, windowSize = 6, maxHorizon = 2, num.cores = 2,
                extraPackages = "stats")
  expect_named(cvAR, names(cvAR2))
  expect_null(cvAR$xreg)
  expect_null(cvAR2$xreg)
  expect_identical(cvAR$x, cvAR2$x)
  expect_identical(cvAR$residuals, cvAR2$residuals)
  expect_identical(cvAR$forecasts, cvAR2$forecasts)
  expect_true(all.equal(length(cvAR$models), length(cvAR2$models), 3))
  # A custom function should work the same way
  armodel <- function(...) ar(...)
  cvAR3 <- cvts(series, FUN = armodel, windowSize = 6, maxHorizon = 2, num.cores = 2,
                verbose = FALSE, extraPackages = "stats")
  expect_named(cvAR, names(cvAR3))
  expect_null(cvAR3$xreg)
  expect_identical(cvAR$x, cvAR3$x)
  expect_identical(cvAR$residuals, cvAR3$residuals)
  expect_equal(length(cvAR$forecasts), length(cvAR3$forecasts))
  expect_true(all.equal(length(cvAR$models), length(cvAR3$models), 3))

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
  expect_error(cvts(series, FCFUN = FCFUN, windowSize = 4, maxHorizon = 1), NA)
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
  expect_equal(length(cv$forecasts), numForecasts)
  for (individualForecast in cv$forecasts) {
    expect_s3_class(individualForecast, "forecast")
    expect_equal(length(individualForecast$mean), maxHorizon)
  }
  for (individualModel in cv$models) {
    expect_s3_class(individualModel, "stlm")
  }
  expect_equal(length(cv$models), numForecasts)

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
    expect_equal(length(individualModel$x), windowSize + iterCount * maxHorizon)
    expect_equal(nrow(individualModel$xreg), length(individualModel$x))
    expect_equal(length(individualModel$fitted), length(individualModel$x))
    expect_equal(length(individualModel$residuals), length(individualModel$x))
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
  cvmod2 <- cvts(USAccDeaths, FUN = ets,
                 saveModels = FALSE, saveForecasts = FALSE,
                 windowSize = 36, maxHorizon = 12)
  expect_length(cvmod2, 6L)

  cvmod3 <- cvts(AirPassengers, FUN = hybridModel,
                 FCFUN = function(mod, h) forecast(mod, h = h, PI = FALSE),
                 rolling = FALSE, windowSize = 48,
                 maxHorizon = 12)
  expect_length(cvmod3, 6L)
})
