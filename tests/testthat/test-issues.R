library(testthat)
library(tsbox)


test_that("ts_trend does retransform (#193)", {
  ans <- ts_trend(AirPassengers)
  expect_s3_class(ans, "ts")
})


test_that("regular zoo and xts can be processed", {
  library(zoo)
  z <- as.zoo(USAccDeaths)
  expect_s3_class(ts_tbl(z), "tbl")
  expect_s3_class(ts_tbl(xts::as.xts(z)), "tbl")
})

test_that("ensure time is always ordered (#202)", {
  unorderd <- ts_tbl(ts(1:3, start = 2000))[c(2, 3, 1), ]
  expect_true(all(diff(ts_tbl(unorderd)$time) > 0))
})

test_that("low-frequency series starting after January round-trip (#233)", {
  x <- ts(as.numeric(AirPassengers), start = c(1950, 2), frequency = 2)
  y <- ts(as.numeric(AirPassengers), start = c(1950, 1), frequency = 2)

  expect_equal(ts_ts(ts_tbl(x)), x)
  expect_equal(ts_ts(ts_df(x)), x)
  expect_equal(ts_ts(ts_dt(x)), x)
  expect_equal(ts_ts(ts_xts(x)), x)
  expect_equal(ts_ts(ts_tbl(y)), y)
  expect_equal(start(ts_index(x)), c(1950, 2))
  expect_equal(start(ts_pcy(x)), c(1950, 2))
  expect_equal(start(ts_lag(y, 1)), c(1950, 2))
  expect_equal(start(ts_lag(x, 2)), c(1951, 2))

  for (fr in c(3, 6)) {
    s <- ts(1:10, start = c(1950, 2), frequency = fr)
    expect_equal(ts_ts(ts_tbl(s)), s)
  }

  ann_july <- ts(1:6, start = 2000.5, frequency = 1)
  expect_equal(ts_ts(ts_tbl(ann_july)), ann_july)
})
