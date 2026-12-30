test_that("the server time is the current time by default", {
  before <- Sys.time()
  now <- tweaks()$server_time()

  expect_s3_class(now, "POSIXct")
  expect_gte(now, before)
  expect_lte(now, Sys.time())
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

test_that("all tests of the current date and timestamp compare with the server time", {
  recorded <- as.POSIXct("2001-02-03 04:05:06", tz = "UTC")
  ctx <- list(tweaks = tweaks(server_time = function() recorded))

  # The answers that a server gave at that time, one for each test
  answers <- list(
    data_date_current = "2001-02-03",
    data_date_current_typed = as.Date("2001-02-03"),
    data_timestamp_current = "2001-02-03 04:05:06",
    data_timestamp_current_typed = recorded
  )

  for (test_name in names(answers)) {
    # No database is needed, and SQLite would return neither dates nor timestamps
    state <- new.env()
    local_mocked_bindings(test_select_with_null = function(con, ..., .ctx) {
      state$accepted <- list(...)[[1L]](answers[[test_name]])
    })
    spec_result[[test_name]](ctx = ctx, con = NULL)
    expect_true(state$accepted, label = test_name)
  }
})

test_that("an unusable server time fails with a clear message", {
  server_time_of <- function(server_time) {
    get_server_time(list(tweaks = tweaks(server_time = server_time)))
  }
  now <- Sys.time()

  expect_identical(server_time_of(function() now), now)

  expect_error(server_time_of(NULL), "`server_time` must be a function")
  expect_error(server_time_of(now), "`server_time` must be a function")

  expect_error(server_time_of(list()), "`server_time` must be a function")
  expect_error(server_time_of(character()), "`server_time` must be a function")

  unusable <- list(
    NULL,
    1,
    "2001-02-03",
    as.Date("2001-02-03"),
    now[0],
    c(now, now),
    as.POSIXct(NA)
  )
  for (value in unusable) {
    expect_error(
      server_time_of(function() value),
      "`server_time\\(\\)` must be a single non-missing `POSIXct` value"
    )
  }
})
