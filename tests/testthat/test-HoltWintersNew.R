test_that("non-numeric alpha errors", {
  expect_snapshot(ses(WWWusage, initial = "simple", alpha = TRUE), error = TRUE)
})

test_that("simple initialization with biasadj handles missing values", {
  y <- AirPassengers
  y[20] <- NA
  fit <- hw(y, initial = "simple", lambda = 0.2, biasadj = TRUE)
  expect_false(anyNA(fitted(fit)))
})
