# Quality-control checks. Each "kept" case is a pattern that real weather
# produces and that must survive; each "removed" case is taken from a real
# fault in the 2016-2025 data (see inst/validation/qc_check.md).

t0 <- utc("2023-01-01 00:00")
gb_kick <- utc("2023-09-24 17:00:00") # 2023_03_NO_GB

# IEM-style observations, one per minute, with sensible defaults.
obs_minutes <- function(n, ...) {
  obs <- iem_empty()[rep(NA_integer_, n), ]
  obs$station <- "KXXX"
  obs$obs_time_utc <- t0 + 60 * (seq_len(n) - 1)
  obs$tmpf <- 50
  obs$dwpf <- 40
  obs$sknt <- 10
  obs$gust_sknt <- 14
  obs$drct <- 270
  obs$gust_drct <- 280
  obs$ptype <- "NP"
  args <- list(...)
  for (nm in names(args)) obs[[nm]] <- rep_len(args[[nm]], n)
  obs
}
conv <- function(obs, qc = TRUE) {
  convert_obs(obs, t0, t0 + 60 * nrow(obs), qc = qc)
}

test_that("spike_flag finds one-minute jumps only", {
  expect_equal(which(spike_flag(c(12, 12, 12, 31, 12, 12), 10)), 4)
  expect_equal(which(spike_flag(c(64, NA, 64, 3, 64, 64), 10)), 4)
  # through a gap of up to two minutes to the next reading
  expect_equal(which(spike_flag(c(64, 64, 3, NA, 64, 64), 10)), 3)
  expect_equal(which(spike_flag(c(64, 64, 3, NA, NA, 64), 10)), 3)
  # two bad readings in a row (KBKL 2017-10-08: 75, 47, 122, -, -, 76)
  expect_equal(which(spike_flag(c(75, 47, 122, NA, NA, 76, 76), 10)), c(2, 3))
  # not a spike: a step, a ramp, a multi-minute dip, small noise, edges
  expect_false(any(spike_flag(c(50, 50, 50, 30, 30, 30), 10)))
  expect_false(any(spike_flag(seq(80, 40, by = -4), 10)))
  expect_false(any(spike_flag(c(84, 84, 75, 72, 73, 77, 81, 84), 10)))
  expect_false(any(spike_flag(c(79, 86, 83, 79, 83, 82), 10)))
  expect_false(any(spike_flag(c(30, 50, 50, 50, 70), 10)))
  # neighbours too far away to judge
  expect_false(any(spike_flag(c(12, NA, NA, NA, 31, NA, NA, NA, 12), 10)))
})

test_that("wet_bulb_f matches Stull (2011)", {
  # Stull's worked example: 20 C at 50% RH -> 13.7 C
  td <- 9.27 * 9 / 5 + 32 # dew point giving RH 50% at 20 C
  expect_equal(rel_humidity_pct(68, td), 50, tolerance = 0.01)
  expect_equal((wet_bulb_f(68, td) - 32) * 5 / 9, 13.7, tolerance = 0.01)
  # saturated air: wet bulb is about the air temperature
  expect_lt(abs(wet_bulb_f(32, 32) - 32), 0.5)
  expect_true(is.na(wet_bulb_f(40, NA)))
})

test_that("wind average above the recent peak gust is removed", {
  # KTEB 2019-12-29: 2-minute average 94 kt, peak gust 6 kt
  obs <- obs_minutes(4, sknt = c(5, 94, 71, 5), gust_sknt = 6)
  wx <- conv(obs)
  expect_equal(wx$wind_speed_mph, knots_to_mph(c(5, NA, NA, 5)))
  expect_true(all(is.na(wx$wind_gust_mph[2:3])))
  expect_true(all(is.na(wx$wind_dir_deg[2:3])))
  expect_equal(wx$wx_qc, c("none", "wind_avg_above_gust",
                           "wind_avg_above_gust", "none"))
  expect_equal(wx$temp_f, rep(50, 4)) # other fields untouched
})

test_that("real wind patterns are kept", {
  # wind dropping fast: the average still covers last minute's 30 kt gust
  obs <- obs_minutes(3, sknt = c(22, 20, 12), gust_sknt = c(30, 13, 14))
  expect_equal(conv(obs)$wind_speed_mph, knots_to_mph(c(22, 20, 12)))
  # within the 3 kt rounding allowance
  obs <- obs_minutes(2, sknt = c(10, 18), gust_sknt = 15)
  expect_equal(conv(obs)$wx_qc, c("none", "none"))
  # no gust reported: nothing to compare against
  obs <- obs_minutes(2, sknt = 40, gust_sknt = NA)
  expect_equal(conv(obs)$wind_speed_mph, knots_to_mph(c(40, 40)))
})

test_that("temperature and dew point spikes are removed, fronts kept", {
  obs <- obs_minutes(7, tmpf = c(92, 92, -1, 92, 92, 92, 92),
                     dwpf = c(70, 70, 70, 70, 112, 70, 70))
  wx <- conv(obs)
  expect_equal(wx$temp_f, c(92, 92, NA, 92, 92, 92, 92))
  expect_equal(wx$dewpoint_f, c(70, 70, 70, 70, NA, 70, 70))
  expect_equal(wx$wx_qc[3], "temp_spike")
  expect_equal(wx$wx_qc[5], "dewpoint_spike")
  # a cold front: 20 F in 3 minutes, then steady
  front <- c(60, 60, 54, 47, 40, 40, 40)
  obs <- obs_minutes(7, tmpf = front, dwpf = 30)
  expect_equal(conv(obs)$temp_f, front)
  expect_true(all(conv(obs)$wx_qc == "none"))
})

test_that("a failing sensor drops the field for the whole window", {
  # KPHL 2024-12-29: real ~63 F alternating with 2-6 F readings
  tmp <- rep(63, 60)
  tmp[seq(3, 60, by = 5)] <- 3 # 12 one-minute drops
  obs <- obs_minutes(60, tmpf = tmp, dwpf = 40)
  wx <- conv(obs)
  expect_true(all(is.na(wx$temp_f)))
  expect_true(all(grepl("temp_unreliable", wx$wx_qc)))
  expect_equal(wx$dewpoint_f, rep(40, 60)) # dew point sensor is fine
  # a few glitches in a window are only removed one by one
  tmp <- rep(63, 60)
  tmp[c(10, 30, 50)] <- 3
  wx <- conv(obs_minutes(60, tmpf = tmp, dwpf = 40))
  expect_equal(sum(is.na(wx$temp_f)), 3)
})

test_that("dew point above temperature drops both (sensor fault)", {
  # (KTEB 2019-12-01 had -11 F with a 2 F dew point)
  obs <- obs_minutes(3, tmpf = 30, dwpf = c(31, 35, 20))
  wx <- conv(obs)
  expect_equal(wx$temp_f, c(30, NA, 30))
  expect_equal(wx$dewpoint_f, c(31, NA, 20))
  expect_equal(wx$wx_qc, c("none", "dewpoint_above_temp", "none"))
})

test_that("snow is recoded only where the wet bulb is too warm", {
  obs <- obs_minutes(5, ptype = c("S-", "S-", "S", "S-", "R-"),
                     tmpf = c(84, 34, 40, 41, 84),
                     dwpf = c(70, 30, 20, 36, 70))
  wx <- conv(obs)
  # 84 F: impossible. 34/30 F: real. 40 F in dry air (wet bulb ~33 F):
  # real snow falling through dry air. 41/36 F (wet bulb ~38.6 F): too warm.
  expect_equal(wx$precip_type,
               c("unknown", "light snow", "snow", "unknown", "light rain"))
  expect_equal(wx$wx_qc,
               c("snow_too_warm", "none", "none", "snow_too_warm", "none"))
  # no dew point: wet bulb unknown, keep the code
  obs <- obs_minutes(1, ptype = "S-", tmpf = 45, dwpf = NA)
  expect_equal(conv(obs)$precip_type, "light snow")
})

test_that("several checks in one minute are all listed", {
  obs <- obs_minutes(3, sknt = c(5, 90, 5), gust_sknt = 6,
                     tmpf = c(50, 80, 50))
  expect_equal(conv(obs)$wx_qc[2], "wind_avg_above_gust;temp_spike")
})

test_that("qc = FALSE returns the raw values", {
  obs <- obs_minutes(3, sknt = c(5, 94, 5), gust_sknt = 6,
                     tmpf = c(84, 84, 84), ptype = "S-", dwpf = c(70, 90, 70))
  wx <- conv(obs, qc = FALSE)
  expect_equal(wx$wind_speed_mph, knots_to_mph(c(5, 94, 5)))
  expect_equal(wx$dewpoint_f, c(70, 90, 70))
  expect_true(all(wx$precip_type == "light snow"))
  expect_true(all(is.na(wx$wx_qc)))
})

test_that("minutes with no observation have NA wx_qc", {
  obs <- obs_minutes(3)[c(1, 3), ]
  wx <- convert_obs(obs, t0, t0 + 180)
  expect_equal(wx$wx_qc, c("none", NA, "none"))
})

test_that("add_weather reports wx_qc and falls back to a clean minute", {
  withr::local_options(nflweatheR.cache_dir = withr::local_tempdir())
  p <- fake_pbp("2023_03_NO_GB", gb_kick, "GNB00")
  snap <- as.POSIXct(p$time_of_day[10], format = "%Y-%m-%dT%H:%M:%OS",
                     tz = "UTC")
  bad_min <- format(snap, "%Y-%m-%d %H:%M", tz = "UTC")
  ok <- fake_iem()
  httr2::local_mocked_responses(function(req) {
    body <- strsplit(httr2::resp_body_string(ok(req)), "\n")[[1]]
    i <- grep(paste0(",", bad_min, ","), body, fixed = TRUE)
    f <- strsplit(body[i], ",")[[1]]
    f[15] <- "99" # tmpf: a one-minute spike in a 30-39 F series
    body[i] <- paste(f, collapse = ",")
    httr2::response(200, body = charToRaw(paste0(paste(body, collapse = "\n"),
                                                 "\n")))
  })
  w <- add_weather(p, progress = FALSE)
  hit <- format(w$wx_obs_time_utc, "%Y-%m-%d %H:%M", tz = "UTC") == bad_min
  expect_true(any(hit))
  expect_true(all(w$wx_qc[hit] == "temp_spike"))
  expect_true(all(w$wx_qc[!hit] == "none"))
  m <- as.numeric(w$wx_obs_time_utc[hit])
  expect_equal(w$temp_f[hit], fake_temp(m - 60)) # the minute before
  expect_true(all(w$wx_time_offset_min[hit] == 1))
  w0 <- add_weather(p, qc = FALSE, progress = FALSE)
  expect_true(all(w0$temp_f[hit] == 99))
  expect_true(all(is.na(w0$wx_qc)))
  expect_error(add_weather(p, qc = NA, progress = FALSE))
})
