# Unit tests on the hybridModel function
context("Testing hybridModel()")
test_that("Testing invalid inputs", {
  # Invalid arguments for models
  expect_error(hybridModel(y = 1:10, models = "jten"))
  expect_error(hybridModel(y = 1:10, models = "ae32"))
  expect_error(hybridModel(y = 1:10, models = "32"))
  expect_error(hybridModel(y = 1:10, models = ""))
  # Unused arguments
  expect_error(hybridModel(wineind, models = "an", f.args = list()))
  # models must be characters
  expect_error(hybridModel(y = 1:10, models = 5))
  expect_error(hybridModel(y = matrix(1:10, nrow = 5, ncol = 2),
                           models = 5))
  # Test for invalid mismatch length of y and xreg in a.args/s.args later?
  badxreg <- rnorm(length(wineind) - 1)
  expect_warning(expect_error(hybridModel(y = wineind, a.args = list(xreg = badxreg))))
  # More invalid inputs
  expect_error(hybridModel(y = "hello world"))
  # must provide input series
  expect_error(hybridModel())
  # input series must have data
  expect_error(hybridModel(y = numeric()))
  # input series must be numeric
  expect_error(hybridModel(y = "aten"))
  # models must be one of a, e, f, t, n, s, z
  expect_error(hybridModel(y = wineind, models = "abcderfghijk"))
  # ensemble must have at least two models
  expect_error(hybridModel(wineind, models = "a"))
  # num.core must be positive
  expect_error(hybridModel(wineind, num.cores = -1L))
  # num.cores must be an integer
  expect_error(hybridModel(wineind, num.cores = 3.3))
  # num.cores must be numeric
  expect_error(hybridModel(wineind, num.cores = "a"))
  # models must not be empty string
  expect_error(hybridModel(wineind, models = ""))
  # parallel should be a boolean
  expect_error(hybridModel(wineind, parallel = "a"))
})

test_that("Testing for warnings", {
  # hybridModel creates a warning when an arg list for an unused model is passed
  expect_warning(hybridModel(wineind, models = "fs", a.args = list()))
  expect_warning(hybridModel(wineind, models = "fs", e.args = list()))
  expect_warning(hybridModel(wineind, models = "fs", n.args = list()))
  expect_warning(hybridModel(wineind, models = "fn", s.args = list()))
  expect_warning(hybridModel(wineind, models = "fs", t.args = list()))
  # thetam() requires at least one seasonal period of data
  expect_warning(hybridModel(ts(rnorm(4), f = 7), models = "aef"))
  # ts is too short: nnetar() and stlm() with 2 * frequency(y) >= length(y)
  inputSeries <- ts(rnorm(8), f = 4)
  expect_warning(hybridModel(inputSeries, models = "aesn"))
  # ts is too short: stlm() with 2 * frequency(y) >= length(y)
  inputSeries <- ts(rnorm(7), f = 4)
  expect_warning(hybridModel(inputSeries, models = "efs"))
  # ets with frequency(y) > 24
  inputSeries <- ts(rnorm(75), f = 25)
  expect_warning(hybridModel(inputSeries, models = "ens"))
  # weights = "cv.weights" with errorMethod = "MASE" is not yet implemented
  expect_warning(hybridModel(wineind, models = "fs", weights = "cv.errors",
                             errorMethod = "MASE"))
  # weights = "insample.errors" when there is a perfect fit
  expect_warning(hybridModel(ts(1:20, f = 2), weight = "insample.errors"))
  # stlm requires seasonal data
  expect_warning(hybridModel(ts(c(3, 2, 1, 3, 2, 5, 3, f = 1)), models = "fsx"),
                 "The stlm model requires that the input data be a seasonal ts object. The stlm model will not be used.", # nolint: line_length_linter
                 fixed = TRUE)
  expect_warning(hybridModel(c(3, 2, 5, 3), models = "fsx"),
                 "The stlm model requires that the input data be a seasonal ts object. The stlm model will not be used.", # nolint: line_length_linter
                 fixed = TRUE)
})

test_that("Testing valid inputs", {
  set.seed(54321)
  expect_error(hybridModel(y = rnorm(10), models = "ae",
                           a.args = list(xreg = matrix(runif(10), nrow = 10))), NA)
  expect_warning(hybridModel(y = rnorm(10), models = "en",
                             a.args = list(lambda = 0.5)))
  inputSeries <- ts(runif(9, min = 1, max = 10), f = 4)
  longSeries <- ts(runif(90, min = 1, max = 50), f = 2)
  expect_error(hybridModel(longSeries, models = "fs", weights = "cv.errors", verbose = FALSE), NA)
  expect_warning(hybridModel(inputSeries, models = "aensft",
                             weights = "insample.errors"))
  # soft deprecated insample.errors
  expect_warning(hybridModel(wineind, models = "fs",
                             weights = "insample.errors"))
  expect_error(hybridModel(inputSeries, models = "ae",
                           e.args = list(lambda = 0.5)), NA)
  # test parallel
  expect_warning(hybridModel(inputSeries, models = "fs", parallel = TRUE), NA)
  expect_warning(hybridModel(inputSeries, models = "fs", parallel = TRUE,
                             num.cores = 2), NA)
  # Fake Windows if we're on UNIX to test the parallel::makeCluster code branch. Fortunately
  # this works on UNIX too
  lambda <- 0.66
  origMod <- hybridModel(inputSeries, models = "efs", parallel = TRUE, lambda = lambda,
                         e.args = list(opt.crit = "mse"),
                         s.args = list(etsmodel = "MMN"))
  testthat::local_mocked_bindings(.platformOS = function() "windows")
  windowsMod <- hybridModel(inputSeries, models = "efs", parallel = TRUE, lambda = lambda,
                            e.args = list(opt.crit = "mse"),
                            s.args = list(etsmodel = "MMN"))
  expect_named(origMod, names(windowsMod))
  expect_true(all(forecast(origMod)$mean == forecast(windowsMod)$mean))
  # lambda should be handled correctly by the models
  expect_equal(as.numeric(origMod$ets$lambda), lambda)
  expect_equal(windowsMod$ets$lambda, origMod$ets$lambda)
  expect_equal(as.numeric(origMod$stlm$lambda), lambda)
  expect_equal(windowsMod$stlm$lambda, origMod$stlm$lambda)
  # we used non-default ETS for STLM so it should be set
  expect_equal(windowsMod$stlm$method, origMod$stlm$method)
  expect_equal(as.character(windowsMod$stlm$model), "ETS(M,M,N)")
  # lamba passed to one specific model should be respected
  lambdaMod <- hybridModel(inputSeries, models = "efs", parallel = TRUE, lambda = lambda,
                           s.args = list(lambda = lambda + 0.1))
  expect_equal(as.numeric(lambdaMod$ets$lambda), lambda)
  expect_equal(as.numeric(lambdaMod$stlm$lambda), lambda + 0.1)
})

test_that("Testing long data", {
  set.seed(42)
  dat <- ts(rnorm(52 * 3), f = 52)
  expect_warning(hm <- hybridModel(y = dat, models = "fs"), NA) # nolint: implicit_assignment_linter
  expect_length(forecast(hm)$mean, 52 * 2)
  # Test for messy function call
  hm <- hybridModel(wineind)
  # Disable these for now because fails on r-devel
  # Less than orignal, messy function call
  # works on ARM, not AMD64 expect_true(format(object.size(hm)) <= "6035456 bytes")
  # No worse than improved function call
  # previously tested withexpect_true(format(object.size(hm)) <= "322352 bytes")
})

test_that("Testing model matching", {
  set.seed(123456)
  expect_error(hybridModel(y = rnorm(20), models = "AAAAE"), NA)
  expect_error(hybridModel(y = rnorm(20), models = "AtTaaa"), NA)
  expect_error(hybridModel(y = rnorm(20), models = "nNeTEEEeA"), NA)
})

context("Testing cv.errors")
test_that("Testing hybridModel(weights = \"cv.errors\")", {
  set.seed(33)
  inputSeries <- ts(rnorm(12), f = 2)
  expect_error(cvMod <- hybridModel(inputSeries, weights = "cv.errors", # nolint: implicit_assignment_linter
                                    windowSize = 8, cvHorizon = 2), NA)
  expect_length(cvMod$weights, length(unique(cvMod$weights)))
})

test_that("Testing the hybridModel object", {
  modelComparison <- list()
  for (parallel in c(FALSE, TRUE)) {
    set.seed(4)
    len <- 20
    freq <- 2
    testSeries <- ts(rgamma(len, 10), f = freq)
    cols <- c("a", "b", "c")
    xreg <- matrix(rnorm(len * length(cols)), nrow = len)
    colnames(xreg) <- cols
    # Ignore nnetar for now since it isn't reproducible
    models <- "aefstxz"
    arimaLambda <- NULL
    hm <- hybridModel(testSeries, models = models,
                      a.args = list(xreg = xreg, lambda = arimaLambda),
                      x.args = list(xreg = xreg),
                      parallel = parallel)
    for (obj in hm) {
      expect_false(is.null(obj))
      expect_false(inherits(obj, "NULL"))
    }
    # Ensure numeric values
    expect_true(is.numeric(hm$fitted)) # nolint: expect_type_linter
    expect_type(hm$fitted, "double")
    expect_true(is.numeric(hm$residuals)) # nolint: expect_type_linter
    expect_type(hm$residuals, "double")
    expect_true(is.numeric(hm$x)) # nolint: expect_type_linter
    expect_length(hm$fitted, length(testSeries))
    expect_length(hm$residuals, length(testSeries))
    expect_length(hm$x, length(testSeries))
    expect_true(all(hm$weights >= 0))
    expect_equal(sum(hm$weights), 1)
    expect_length(hm$weights, nchar(models))
    expect_identical(hm$frequency, freq)
    # Ensure xreg is correct in both the saved obects and the original call
    expect_true(hm$xreg$auto.arima)
    expect_identical(hm$auto.arima$call$xreg, xreg)
    expect_identical(hm$auto.arima$xreg, xreg)
    expect_null(hm$ets$call$xreg)
    expect_null(hm$thetam$call$xreg)
    expect_false(hm$xreg$stlm)
    expect_null(hm$stlm$call$xreg)
    expect_null(hm$tbats$call$xreg)
    expect_true(hm$xreg$arfima)
    expect_identical(hm$arfima$call$xreg, xreg)
    # Ensure lambdas are correct, both in the saved objects and the original call
    expect_length(hm$models, nchar(models))
    expect_true(all(names(hm$weights) == hm$models))
    expect_null(hm$lambda)
    expect_identical(hm$auto.arima$lambda, arimaLambda)
    expect_identical(hm$auto.arima$call$lambda, arimaLambda)
    expect_null(hm$ets$lambda)
    expect_null(hm$ets$call$lambda)
    expect_null(hm$thetam$lambda)
    expect_null(hm$thetam$call$lambda)
    expect_null(hm$stlm$lambda)
    expect_null(hm$stlm$call$lambda)
    expect_null(hm$tbats$lambda)
    expect_null(hm$tbats$call$lambda)
    expect_null(hm$arfima$lambda)
    expect_null(hm$arfima$call$lambda)
    expect_null(hm$snaive$lambda)
    # Ensure input series is correct, both in saved objects and the original call
    expect_identical(hm$x, testSeries)
    expect_identical(hm$auto.arima$x, testSeries)
    expect_identical(hm$ets$x, testSeries)
    expect_identical(hm$thetam$x, testSeries)
    expect_identical(hm$stlm$x, testSeries)
    expect_identical(hm$arfima$x, testSeries)
    expect_identical(hm$x, testSeries)
    # Ensure the models are of the expected classes
    expect_true(is.Arima(hm$auto.arima))
    expect_true(is.ets(hm$ets))
    expect_s3_class(hm$thetam, "thetam")
    expect_true(is.stlm(hm$stlm))
    expect_true(is.forecast(hm$snaive))

    # Base forecasts should work
    expect_error(forecast(hm$auto.arima, xreg = xreg), NA)
    # Test forecast
    h <- nrow(xreg)
    expect_error(forecast(hm, h = h, xreg = xreg), NA)
    modelComparison[[as.character(parallel)]] <- hm
  }
  # Compare the results from parallel = TRUE and parallel = FALSE
  tol <- 10^-8
  parallelFitted <- modelComparison[["TRUE"]]$fitted
  serialFitted <- modelComparison[["FALSE"]]$fitted
  expect_lt(sum(abs(parallelFitted - serialFitted), na.rm = TRUE), tol)
  expect_true(all(is.na(serialFitted) == is.na(parallelFitted)))

  parallelResiduals <- modelComparison[["TRUE"]]$residuals
  serialResiduals <- modelComparison[["FALSE"]]$residuals
  expect_lt(sum(abs(parallelResiduals - serialResiduals), na.rm = TRUE), tol)
  expect_true(all(is.na(serialResiduals) == is.na(parallelResiduals)))
})

test_that("Testing the weighting methods", {
  set.seed(15)
  inputSeries <- ts(rnorm(12), f = 2)
  tol <- 10^-8
  # Test two quick models since we will be performing cross validation
  models <- "fs"
  weights <- c("equal", "insample.errors", "cv.errors")
  errorMethods <- c("RMSE", "MAE", "MASE")
  results <- list()
  for (errorMethod in errorMethods) {
    for (weight in weights) {
      if (weight == "insample.errors") {
        expect_warning(hm <- hybridModel(inputSeries, models = models, # nolint: implicit_assignment_linter
                                         weights = weight,
                                         windowSize = 8,
                                         errorMethod = errorMethod))
        expect_length(unique(hm$weights), nchar(models))
      } else {
        if (weight == "cv.errors" && errorMethod == "MASE") {
          expect_warning(hm <- hybridModel(inputSeries, models = models, weights = weight, # nolint: implicit_assignment_linter
                                           windowSize = 8, errorMethod = errorMethod),
                         "cv errors currently do not support MASE. Reverting to RMSE.",
                         fixed = TRUE)
        } else {
          hm <- hybridModel(inputSeries, models = models, weights = weight, windowSize = 8,
                            errorMethod = errorMethod)
        }
        if (weight == "equal") {
          expect_length(unique(hm$weights), 1L)
        }
      }
      expect_named(hm$weights, hm$models)
      expect_length(hm$weights, nchar(models))
      expect_false(anyNA(hm$weights))
      expect_equal(sum(hm$weights), 1) # nolint: expect_identical_linter
      expect_all_true(hm$weights >= 0)
      expect_all_true(hm$weights <= 1)
      expect_length(hm$weights, nchar(models))
      results[[weight]] <- hm
    }
    # Test that weights are not equal
    weightResults <- vapply(results, function(x) x$weights, FUN.VALUE = numeric(nchar(models)))
    weightsDF <- as.list(data.frame(weightResults))
    expect_all_true(weightsDF$insample.errors != weightsDF$cv.errors)
    expect_all_true(weightsDF$insample.errors != weightsDF$equal)
    expect_all_true(weightsDF$equal != weightsDF$cv.errors)
  }
})

test_that("Testing the hybrid model with xreg", {
  # Test with data from issue #86
  trainSet <- beaver1[1:100, ]
  testSet <- beaver1[- (1:100), ]
  trainXreg <- as.matrix(data.frame(trainSet$activ, trainSet$time))
  trainSeries <- ts(trainSet$temp, f = 6)
  beaverhm <- hybridModel(trainSeries,
                          models = "aenstxz",
                          a.args = list(xreg = trainXreg),
                          n.args = list(xreg = trainXreg),
                          s.args = list(xreg = trainXreg, method = "arima"),
                          x.args = list(xreg = trainXreg))
  expect_named(beaverhm$xreg, c("auto.arima", "nnetar", "stlm", "arfima"))
  expect_all_true(unlist(beaverhm$xreg))
  # Ensure xreg is passed to the models
  expect_null(beaverhm$ets$call$xreg)
  expect_identical(beaverhm$auto.arima$call$xreg, trainXreg)
  expect_identical(beaverhm$nnetar$call$xreg, trainXreg)
  expect_identical(beaverhm$stlm$model$xreg, trainXreg)
  expect_identical(beaverhm$arfima$call$xreg, trainXreg)
  expect_equal(sum(beaverhm$weights), 1)
  expect_equal(length(unique(beaverhm$weights)), 1)

  beaverhm <- hybridModel(trainSeries,
                          models = "aenstxz",
                          a.args = list(xreg = trainXreg, d = 0),
                          n.args = list(xreg = trainXreg),
                          s.args = list(xreg = trainXreg, method = "arima"),
                          x.args = list(xreg = trainXreg),
                          z.args = list(lambda = 0.001),
                          weights = "cv.errors",
                          horizonAverage = TRUE)
  expect_named(beaverhm$xreg, c("auto.arima", "nnetar", "stlm", "arfima"))
  expect_all_true(unlist(beaverhm$xreg))
  # Ensure xreg is passed to the models
  expect_null(beaverhm$ets$call$xreg)
  expect_identical(beaverhm$auto.arima$call$xreg, trainXreg)
  expect_identical(beaverhm$nnetar$call$xreg, trainXreg)
  expect_identical(beaverhm$stlm$model$xreg, trainXreg)
  expect_identical(beaverhm$arfima$call$xreg, trainXreg)
  expect_equal(sum(beaverhm$weights), 1)
  expect_length(unique(beaverhm$weights), length(beaverhm$weights))
  expect_null(beaverhm$auto.arima$lambda)
  expect_null(beaverhm$ets$lambda)
  expect_null(beaverhm$nnetar$lambda)
  expect_null(beaverhm$stlm$lambda)
  expect_null(beaverhm$tbats$lambda)
  expect_null(beaverhm$arfima$lambda)
  expect_equal(as.numeric(beaverhm$snaive$lambda), 0.001)
})
