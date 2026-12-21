# Unit tests on the generic function
context("Testing generic functions")
numObs <- 30L
set.seed(2345)
# Seaosnal data is required for the stlm model and will throw a warning
inputSeries <- ts(10 + rnorm(numObs), f = 3)
hm <- hybridModel(y = inputSeries, verbose = FALSE)
test_that("Testing summary and print methods", {
  # The generic methods should not throw an error
  expect_no_error(summary(hm))
  expect_no_error(capture_output(print(hm)))
  expect_true(is.hybridModel(hm))
})

test_that("Testing generics is.hybridModel(), fitted(), residuals(), and accuracy()", {
  inputSeries <- subset(USAccDeaths, end = 25)
  # add some seasonality so there are roots to plot in the arima model
  inputSeries <- 100 * (1:12) + USAccDeaths
  exampleModel <- hybridModel(inputSeries)
  expect_true(is.hybridModel(exampleModel))
  expect_length(fitted(exampleModel),
                length(residuals(exampleModel)))
  expect_length(fitted(exampleModel, individual = TRUE),
                length(residuals(exampleModel, individual = TRUE)))
  expect_no_error(accuracy(exampleModel))
  msg <- "Using `f` as the argument for `accuracy()` is deprecated. Please use `object` instead."
  expect_warning(accuracy(f = exampleModel), msg, fixed = TRUE)
  expect_no_error(accuracy(exampleModel, individual = TRUE))
  expect_no_error(plot(exampleModel, type = "fit", ggplot = FALSE))
  expect_error(plot(exampleModel, type = "fitsssssss", ggplot = FALSE))
  expect_no_error(plot(exampleModel, type = "models", ggplot = FALSE))
  expect_no_error(plot(exampleModel, type = "fit", ggplot = TRUE))
  expect_no_error(plot(exampleModel, type = "models", ggplot = TRUE))
})

test_that("Testing fitted and residual methods", {
  # The generic methods should not throw an error
  expect_no_error(fitted(hm))
  expect_no_error(residuals(hm))
  expect_no_error(fitted(hm, individual = TRUE))
  expect_no_error(residuals(hm, individual = TRUE))
  # There should be a fitted and residual for each observation in the input series
  expect_length(fitted(hm), numObs)
  expect_length(residuals(hm), numObs)
  expect_length(residuals(hm, individual = TRUE)$nnetar, numObs)
  expect_length(fitted(hm, individual = TRUE)$tbats, numObs)
  # TSP attributes should match when the input series is not a ts object
  expect_identical(tsp(residuals(hm)), tsp(fitted(hm)))
  # Residuals should be smaller than actual or fitted values
  hm <- hybridModel(wineind, model = "fs")
  expect_true(all(residuals(hm) < fitted(hm), na.rm = TRUE))
  expect_true(all(residuals(hm) < wineind, na.rm = TRUE))
  # TSP attributes should match when the input series is a ts object
  expect_identical(tsp(residuals(hm)), tsp(fitted(hm)))
  expect_identical(tsp(wineind), tsp(fitted(hm)))
})
