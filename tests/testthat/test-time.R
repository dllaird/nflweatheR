utc <- function(x) as.POSIXct(x, tz = "UTC")

# A synthetic game: 80 plays spread over regulation, timed by the clock model.
fake_game <- function(kick = utc("2023-10-01 17:00:00"), n = 80) {
  gsr <- round(seq(3600, 30, length.out = n))
  qtr <- 4 - (gsr - 1) %/% 900
  qsr <- gsr - (4 - qtr) * 900
  cm <- clock_elapsed_min(qtr, gsr, qsr)
  t <- kick + clock_model$kickoff_lag_min * 60 + clock_real_min(qtr, cm) * 60
  data.frame(game_id = "2023_04_AAA_BBB", play_id = seq_len(n) * 10,
             season = 2023L, game_date = "2023-10-01", qtr = qtr,
             game_seconds_remaining = gsr, quarter_seconds_remaining = qsr,
             time_of_day = format(t, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
             stringsAsFactors = FALSE)
}

test_that("time_of_day is UTC from 2005, local before", {
  x <- parse_time_of_day(
    c("2023-09-10T17:02:43.600Z", "2003-09-07T12:05:19Z", "13:17:35", NA),
    c(2023, 2003, 2001, 2023),
    c("2023-09-10", "2003-09-07", "2001-09-09", "2023-09-10"),
    c("America/Chicago", "America/Chicago", "America/New_York", NA))
  expect_equal(x[1], utc("2023-09-10 17:02:43.6"))
  expect_equal(x[2], utc("2003-09-07 17:05:19")) # CDT = UTC-5
  expect_equal(x[3], utc("2001-09-09 17:17:35")) # EDT = UTC-4
  expect_true(is.na(x[4]))
})

test_that("clock elapsed covers regulation and overtime", {
  expect_equal(clock_elapsed_min(1, 3600, 900), 0)
  expect_equal(clock_elapsed_min(2, 1800, 0), 30)
  expect_equal(clock_elapsed_min(5, 0, 600), 60)
  expect_equal(clock_elapsed_min(5, 0, 300), 65)
})

test_that("clean recorded times are used directly", {
  g <- fake_game()
  s <- snap_times(g, rep(NA, nrow(g)), rep(utc("2023-10-01 17:00:00"), nrow(g)))
  expect_equal(s$snap_time_utc, parse_time_of_day(g$time_of_day, g$season,
                                                  g$game_date, NA))
  expect_false(any(s$time_estimated))
  expect_true(all(s$time_status == "ok"))
})

test_that("row order is preserved for shuffled input", {
  g <- fake_game()
  set.seed(1)
  o <- sample(nrow(g))
  s <- snap_times(g[o, ], rep(NA, nrow(g)), rep(NA, nrow(g)))
  expect_equal(s$snap_time_utc,
               parse_time_of_day(g$time_of_day[o], 2023, g$game_date[o], NA))
})

test_that("corrupt plays are replaced by interpolation and flagged", {
  g <- fake_game()
  truth <- parse_time_of_day(g$time_of_day, 2023, g$game_date, NA)
  g$time_of_day[30] <- format(truth[30] + 20 * 3600, "%Y-%m-%dT%H:%M:%SZ",
                              tz = "UTC")
  g$time_of_day[c(10, 11, 50)] <- NA
  s <- snap_times(g, rep(NA, nrow(g)), rep(NA, nrow(g)))
  expect_true(all(s$time_estimated[c(10, 11, 30, 50)]))
  expect_equal(sum(s$time_estimated), 4)
  err <- abs(as.numeric(s$snap_time_utc - truth, units = "mins"))
  expect_true(all(err[c(10, 11, 30, 50)] < 1))
})

test_that("plays before the first recorded time use the clock model", {
  g <- fake_game()
  truth <- parse_time_of_day(g$time_of_day, 2023, g$game_date, NA)
  g$time_of_day[1:5] <- NA
  s <- snap_times(g, rep(NA, nrow(g)), rep(NA, nrow(g)))
  expect_equal(as.numeric(s$snap_time_utc[1:5]), as.numeric(truth[1:5]),
               tolerance = 1e-6)
  expect_true(all(s$time_estimated[1:5]))
})

test_that("games shifted by whole hours are corrected", {
  g <- fake_game()
  truth <- parse_time_of_day(g$time_of_day, 2023, g$game_date, NA)
  g$time_of_day <- format(truth - 3 * 3600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
  s <- snap_times(g, rep(NA, nrow(g)), rep(utc("2023-10-01 17:00:00"), nrow(g)))
  expect_equal(unique(s$time_status), "shifted_3h")
  expect_equal(s$snap_time_utc, truth)
  expect_true(all(s$time_estimated))
})

test_that("a 12 h schedule error keeps the play times", {
  g <- fake_game(kick = utc("2023-10-02 01:00:00"))
  truth <- parse_time_of_day(g$time_of_day, 2023, g$game_date, NA)
  s <- snap_times(g, rep(NA, nrow(g)), rep(utc("2023-10-01 13:00:00"), nrow(g)))
  expect_equal(unique(s$time_status), "schedule_off_12h")
  expect_equal(s$snap_time_utc, truth)
  expect_false(any(s$time_estimated))
})

test_that("unexplained conflicts give NA times", {
  g <- fake_game()
  s <- snap_times(g, rep(NA, nrow(g)), rep(utc("2023-10-01 12:25:00"), nrow(g)))
  expect_equal(unique(s$time_status), "conflict")
  expect_true(all(is.na(s$snap_time_utc)))
})

test_that("games without times are estimated from the kickoff", {
  g <- fake_game()
  truth <- parse_time_of_day(g$time_of_day, 2023, g$game_date, NA)
  g$time_of_day <- NA
  s <- snap_times(g, rep(NA, nrow(g)), rep(utc("2023-10-01 17:00:00"), nrow(g)))
  expect_equal(unique(s$time_status), "estimated_from_kickoff")
  expect_true(all(s$time_estimated))
  err <- abs(as.numeric(s$snap_time_utc - truth, units = "mins"))
  expect_true(all(err < 0.01)) # the fake game uses the same model
  s2 <- snap_times(g, rep(NA, nrow(g)), rep(NA, nrow(g)))
  expect_true(all(is.na(s2$snap_time_utc)))
  expect_equal(unique(s2$time_status), "no_time")
})

test_that("HH:MM:SS local times after midnight move to the next day", {
  g <- fake_game(kick = utc("2001-10-02 01:00:00")) # 21:00 EDT Monday
  g$season <- 2001L
  g$game_date <- "2001-10-01"
  truth <- parse_time_of_day(g$time_of_day, 2023, g$game_date, NA)
  g$time_of_day <- format(truth, "%H:%M:%S", tz = "America/New_York")
  s <- snap_times(g, rep("America/New_York", nrow(g)),
                  rep(utc("2001-10-02 01:00:00"), nrow(g)))
  err <- abs(as.numeric(s$snap_time_utc - truth, units = "secs"))
  expect_true(all(err < 1))
  expect_equal(unique(s$time_status), "ok")
})
