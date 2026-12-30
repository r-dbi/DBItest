test_that("the server time is the current time by default", {
  before <- Sys.time()
  now <- tweaks()$server_time()

  expect_s3_class(now, "POSIXct")
  expect_true(now >= before)
  expect_true(now <= Sys.time())
})

test_that("the server time can be set", {
  recorded <- as.POSIXct("2001-02-03 04:05:06", tz = "UTC")

  expect_identical(
    tweaks(server_time = function() recorded)$server_time(),
    recorded
  )
})

test_that("current timestamps are compared with the given time", {
  now <- as.POSIXct("2001-02-03 04:05:06", tz = "UTC")

  expect_true(is_roughly_current_timestamp_typed(now - 2, now))
  expect_false(is_roughly_current_timestamp_typed(now - 3, now))
  # A recorded run takes a while, all later results are accepted
  expect_true(is_roughly_current_timestamp_typed(now + 600, now))
  expect_false(is_roughly_current_timestamp_typed(
    now - 3,
    lubridate::with_tz(now, "America/Los_Angeles")
  ))
  expect_true(is_roughly_current_timestamp_typed(
    now,
    lubridate::with_tz(now, "America/Los_Angeles")
  ))
})

test_that("current dates are compared with the local date of the given time", {
  withr::local_timezone("America/Los_Angeles")
  # 23:59 on February 2 in the local time zone
  now <- as.POSIXct("2001-02-03 07:59:00", tz = "UTC")

  for (offset in -1:1) {
    date <- as.Date("2001-02-02") + offset
    expect_true(is_roughly_current_date_typed(date, now))
    expect_true(is_roughly_current_date(format(date), now))
  }
  for (offset in c(-2, 2)) {
    date <- as.Date("2001-02-02") + offset
    expect_false(is_roughly_current_date_typed(date, now))
    expect_false(is_roughly_current_date(format(date), now))
  }
})

test_that("the local date of the current time is today", {
  withr::local_timezone("Pacific/Kiritimati")
  expect_identical(local_date(Sys.time()), Sys.Date())

  withr::local_timezone("Pacific/Pago_Pago")
  expect_identical(local_date(Sys.time()), Sys.Date())
})

test_that("the tests of the current date and timestamp ask for the server time", {
  skip_if_not_installed("RSQLite")

  calls <- 0L
  server_time <- function() {
    calls <<- calls + 1L
    Sys.time()
  }
  ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = ":memory:"),
    set_as_default = FALSE,
    tweaks = tweaks(server_time = server_time)
  )
  con <- local_connection(ctx)

  for (test_name in c("data_date_current", "data_timestamp_current")) {
    calls <- 0L
    spec_result[[test_name]](ctx = ctx, con = con)
    expect_gt(calls, 0L)
  }
})
