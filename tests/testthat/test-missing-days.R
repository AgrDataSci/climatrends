# Known-answer tests for series with missing days. A missing day breaks a
# spell, and proportions count only the days with data.

test_that("a missing day breaks dry and wet spells", {
  r = rainfall(c(0, 0, NA, 0, 0, 5))
  expect_equal(r$MLDS, 2L)
  r = rainfall(c(5, 5, NA, 5, 0))
  expect_equal(r$MLWS, 2L)
})

test_that("a missing day breaks a run of frosty days", {
  r = temperature(c(5, 5, 5, 5, 10), c(-1, -1, NA, -1, 5))
  expect_equal(r$CFD, 2L)
})

test_that("warm and cold spells still break at a missing day", {
  tmax = c(31, 31, NA, 31, 20, 20, 20, 20, 20, 20)
  tmin = c(5, 5, NA, 5, 15, 15, 15, 15, 15, 15)
  r = temperature(tmax, tmin)
  expect_equal(r$WSDI, 2L)
  expect_equal(r$CSDI, 2L)
})

test_that("heat stress events work with a missing day and no hot day", {
  r = crop_sensitive(c(20, NA, 22, 25), c(10, 11, 12, 13))
  expect_equal(r$hse_31, 0)
  expect_equal(r$hse_ms_31, 0)
})

test_that("heat stress events count only the days with data", {
  r = crop_sensitive(c(32, 33, NA, 20), c(20, 21, 22, 10))
  expect_equal(r$hse_31, 2 / 3)
  expect_equal(r$hse_ms_31, 2)
  # a single hot day is not an event
  r = crop_sensitive(c(32, 20, NA, 20), c(20, 10, 10, 10))
  expect_equal(r$hse_31, 0)
  expect_equal(r$hse_ms_31, 0)
})

test_that("a missing day breaks a heat stress event", {
  r = crop_sensitive(c(32, 33, NA, 34, 35, 36, 20), rep(15, 7))
  expect_equal(r$hse_ms_31, 3)
  expect_equal(r$hse_31, 5 / 6)
})

test_that("series with no data give NA", {
  expect_true(is.na(rainfall(c(NA_real_, NA_real_))$MLDS))
  expect_true(is.na(temperature(c(NA_real_, NA_real_), c(NA_real_, NA_real_))$CFD))
  r = crop_sensitive(c(NA_real_, NA_real_), c(NA_real_, NA_real_))
  expect_true(is.na(r$hse_31))
  expect_true(is.na(r$hse_ms_31))
})
