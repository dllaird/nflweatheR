gb_kick <- utc("2023-09-24 17:00:00")  # 2023_03_NO_GB
hou_kick <- utc("2023-09-17 17:00:00") # 2023_02_IND_HOU
det_kick <- utc("2023-09-17 17:00:00") # 2023_02_SEA_DET (dome)

test_pbp <- function() {
  rbind(
    fake_pbp("2023_03_NO_GB", gb_kick, "GNB00", "outdoors"),
    fake_pbp("2023_02_IND_HOU", hou_kick, "HOU00", "closed"),
    fake_pbp("2023_02_SEA_DET", det_kick, "DET00", "dome"),
    # international game carrying the home team's US stadium in nflverse
    fake_pbp("2025_01_KC_LAC", utc("2025-09-06 00:00:00"), "LAX01", "dome",
             n = 10)
  )
}

local_mock_iem <- function(..., env = parent.frame()) {
  withr::local_options(nflweatheR.cache_dir = withr::local_tempdir(.local_envir = env),
                       .local_envir = env)
  httr2::local_mocked_responses(fake_iem(...), env = env)
}

test_that("rows, order and original columns are preserved", {
  local_mock_iem()
  p <- test_pbp()
  set.seed(2)
  p <- p[sample(nrow(p)), ]
  w <- add_weather(p, progress = FALSE)
  expect_equal(nrow(w), nrow(p))
  expect_identical(w[, names(p)], p)
  expect_equal(names(w), c(names(p), weather_cols, bookkeeping_cols))
})

test_that("column types", {
  local_mock_iem()
  w <- add_weather(test_pbp(), progress = FALSE)
  chr <- c("wx_station", "precip_type", "wx_source")
  lgl <- c("wx_exposed", "wx_time_estimated")
  for (f in setdiff(c(weather_cols, "wx_time_offset_min"), c(chr, lgl))) {
    expect_true(is.numeric(w[[f]]), label = f)
  }
  for (f in chr) expect_type(w[[f]], "character")
  for (f in lgl) expect_type(w[[f]], "logical")
  expect_s3_class(w$wx_obs_time_utc, "POSIXct")
  expect_equal(attr(w$wx_obs_time_utc, "tzone"), "UTC")
})

test_that("values are matched to the snap's UTC minute and converted", {
  local_mock_iem()
  p <- test_pbp()
  w <- add_weather(p, progress = FALSE)
  gb <- w$game_id == "2023_03_NO_GB"
  snap <- as.POSIXct(p$time_of_day[gb], format = "%Y-%m-%dT%H:%M:%OS",
                     tz = "UTC")
  m <- floor(as.numeric(snap) / 60) * 60
  expect_equal(as.numeric(w$wx_obs_time_utc[gb]), m)
  expect_equal(w$temp_f[gb], fake_temp(m))
  expect_equal(w$wind_speed_mph[gb], knots_to_mph(fake_wind_kt(m)))
  expect_equal(w$wind_gust_mph[gb], knots_to_mph(fake_wind_kt(m) + 5))
  expect_true(all(w$wx_station[gb] == "KGRB"))
  expect_true(all(w$wx_source[gb] == "asos_1min"))
  expect_true(all(w$wx_time_offset_min[gb] == 0))
  expect_true(all(w$precip_type[gb] == "none"))
  expect_true(all(w$pressure_inhg[gb] == 29.50)) # pair agrees: lowest
  expect_true(all(w$wind_dir_deg[gb] == 270))
  expect_equal(w$rel_humidity_pct[gb], rel_humidity_pct(fake_temp(m), 20))
  expect_equal(w$wind_chill_f[gb],
               wind_chill_f(fake_temp(m), knots_to_mph(fake_wind_kt(m))))
  expect_equal(w$visibility_mi[gb], rep(asos_visibility_mi(0.05, "D"), sum(gb)))
  expect_false(any(w$wx_time_estimated[gb]))
  expect_true(all(w$wx_exposed[gb]))
  st <- nfl_stadiums[nfl_stadiums$stadium_id == "GNB00", ]
  expect_true(all(w$stadium_orientation_deg[gb] == st$orientation_deg))
  expect_true(all(w$wx_station_dist_mi[gb] == st$primary_dist_mi))
})

test_that("domes and international games get NA weather", {
  local_mock_iem()
  w <- add_weather(test_pbp(), progress = FALSE)
  for (g in c("2023_02_SEA_DET", "2025_01_KC_LAC")) {
    k <- w$game_id == g
    expect_true(all(is.na(w$temp_f[k])), label = g)
    expect_true(all(is.na(w$wx_station[k])), label = g)
    expect_true(all(is.na(w$stadium_orientation_deg[k])), label = g)
  }
  expect_true(all(!w$wx_exposed[w$game_id == "2023_02_SEA_DET"]))
  # the override says outdoors (Sao Paulo), but the venue is out of scope
  expect_true(all(w$wx_exposed[w$game_id == "2025_01_KC_LAC"]))
})

test_that("closed roofs: indoor = 'flag' keeps weather, 'na' blanks it", {
  local_mock_iem()
  p <- test_pbp()
  w <- add_weather(p, progress = FALSE)
  h <- w$game_id == "2023_02_IND_HOU"
  expect_true(all(!w$wx_exposed[h]))
  expect_true(all(!is.na(w$temp_f[h])))
  expect_true(all(w$wx_station[h] == "KHOU"))
  w2 <- add_weather(p, indoor = "na", progress = FALSE)
  expect_true(all(is.na(w2$temp_f[h])))
  expect_true(all(is.na(w2$wx_station[h])))
  expect_true(all(!w2$wx_exposed[h]))
  expect_equal(w2$temp_f[!h], w$temp_f[!h])
})

test_that("missing minutes use the nearest within max_offset_min", {
  local_mock_iem(missing_every = 2) # tmpf missing on even minutes
  p <- fake_pbp("2023_03_NO_GB", gb_kick, "GNB00")
  w <- add_weather(p, progress = FALSE)
  m <- as.numeric(w$wx_obs_time_utc)
  even <- (m / 60) %% 2 == 0
  expect_equal(w$temp_f[!even], fake_temp(m[!even]))
  expect_equal(w$temp_f[even], fake_temp(m[even] - 60)) # earlier first
  expect_true(all(w$wx_time_offset_min[even] == 1))
  expect_true(all(w$wx_time_offset_min[!even] == 0))
  expect_equal(w$wind_speed_mph, knots_to_mph(fake_wind_kt(m)))
  w0 <- add_weather(p, max_offset_min = 0, progress = FALSE)
  expect_true(all(is.na(w0$temp_f[even])))
  expect_false(anyNA(w0$wind_speed_mph))
})

test_that("a backup station is used when the primary has no data", {
  log <- new.env()
  local_mock_iem(stations = "SGR", log = log)
  p <- fake_pbp("2023_02_IND_HOU", hou_kick, "HOU00", "open")
  w <- add_weather(p, progress = FALSE)
  expect_true(all(w$wx_station == "KSGR"))
  expect_equal(log$calls, c("HOU", "SGR"))
  st <- asos_stations("HOU00")
  expect_true(all(w$wx_station_dist_mi == st$dist_mi[st$icao == "KSGR"]))
  # the backup is farther than allowed: no weather
  w2 <- add_weather(p, max_station_dist_mi = 1, progress = FALSE)
  expect_true(all(is.na(w2$wx_station)))
})

test_that("one request per station per game, then the cache", {
  log <- new.env()
  local_mock_iem(log = log)
  p <- test_pbp()
  add_weather(p, progress = FALSE)
  expect_equal(sort(log$calls), c("GRB", "HOU"))
  add_weather(p, progress = FALSE)
  expect_equal(sort(log$calls), c("GRB", "HOU")) # nothing new
})

test_that("request errors warn and give NA for that game only", {
  withr::local_options(nflweatheR.cache_dir = withr::local_tempdir())
  ok <- fake_iem()
  httr2::local_mocked_responses(function(req) {
    if (grepl("station=GRB", req$url)) httr2::response(404) else ok(req)
  })
  p <- test_pbp()
  expect_warning(w <- add_weather(p, progress = FALSE), "IEM request failed")
  expect_true(all(is.na(w$temp_f[w$game_id == "2023_03_NO_GB"])))
  expect_false(anyNA(w$temp_f[w$game_id == "2023_02_IND_HOU"]))
})

test_that("games with no time_of_day are estimated from the kickoff", {
  local_mock_iem()
  p <- fake_pbp("2023_03_NO_GB", gb_kick, "GNB00", tod = FALSE)
  w <- add_weather(p, progress = FALSE)
  expect_true(all(w$wx_time_estimated))
  expect_false(anyNA(w$temp_f))
})

test_that("games before 2000 get NA", {
  local_mock_iem()
  p <- fake_pbp("1999_17_SEA_GB", utc("1999-12-26 18:00:00"), "GNB00",
                season = 1999L)
  w <- add_weather(p, progress = FALSE)
  expect_true(all(is.na(w$temp_f)))
})

test_that("extra = TRUE adds precipitation sums and field-relative wind", {
  local_mock_iem()
  p <- fake_pbp("2023_03_NO_GB", gb_kick, "GNB00")
  w <- add_weather(p, extra = TRUE, progress = FALSE)
  expect_equal(names(w), c(names(p), weather_cols, bookkeeping_cols,
                           extra_cols))
  expect_true(all(w$precip_15min_in == 0))
  expect_true(all(w$precip_60min_in == 0))
  expect_true(all(w$visibility_coeff == 0.05))
  wf <- wind_field_components(270, w$wind_speed_mph, w$stadium_orientation_deg)
  expect_equal(w$wind_along_mph, wf$wind_along_mph)
  expect_equal(w$wind_cross_mph, wf$wind_cross_mph)
})

test_that("input checks", {
  expect_error(add_weather(1:3), "data frame")
  expect_error(add_weather(data.frame(game_id = "x")), "missing column")
  p <- fake_pbp("2023_03_NO_GB", gb_kick, "GNB00")[0, ]
  w <- add_weather(p, progress = FALSE)
  expect_equal(nrow(w), 0)
  expect_equal(names(w), c(names(p), weather_cols, bookkeeping_cols))
})

test_that("get_game_weather returns the minute series for each game", {
  local_mock_iem()
  g <- data.frame(game_id = c("2023_03_NO_GB", "2023_02_SEA_DET"),
                  stadium_id = c("GNB00", "DET00"), roof = c("outdoors", "dome"))
  x <- get_game_weather(g, progress = FALSE)
  expect_equal(unique(x$game_id), "2023_03_NO_GB")
  expect_equal(nrow(x), 360)
  expect_equal(range(x$minutes_from_kickoff), c(-60L, 299L))
  expect_equal(x$obs_time_utc[1], gb_kick - 3600)
  expect_equal(x$temp_f, fake_temp(as.numeric(x$obs_time_utc)))
  expect_true(all(x$wx_station == "KGRB"))
})

test_that("dew point above temperature drops both (sensor fault)", {
  obs <- iem_empty()[1:3, ]
  obs$station <- "KGRB"
  obs$obs_time_utc <- utc("2023-01-01 00:00") + c(0, 60, 120)
  obs$tmpf <- c(30, -11, 30)
  obs$dwpf <- c(31, 2, 20)
  wx <- convert_obs(obs, utc("2023-01-01 00:00"), utc("2023-01-01 00:03"))
  expect_equal(wx$temp_f, c(30, NA, 30))
  expect_equal(wx$dewpoint_f, c(31, NA, 20))
})
