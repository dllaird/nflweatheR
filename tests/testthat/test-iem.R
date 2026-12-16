utc <- function(x) as.POSIXct(x, tz = "UTC")

test_that("ICAO ids map to IEM ids", {
  expect_equal(iem_station_id(c("KGRB", "K12N", "GRB", "PANC")),
               c("GRB", "12N", "GRB", "PANC"))
})

test_that("the request carries the verified IEM parameters", {
  req <- iem_request("KGRB", utc("2024-01-14 18:00"), utc("2024-01-14 18:10"))
  q <- httr2::url_parse(req$url)$query
  expect_equal(q$station, "GRB")
  expect_equal(q$sts, "2024-01-14T18:00Z")
  expect_equal(q$ets, "2024-01-14T18:10Z")
  expect_equal(q$tz, "UTC")
  expect_equal(q$sample, "1min")
  expect_equal(lengths(regmatches(req$url, gregexpr("vars=", req$url))),
               length(iem_vars))
  expect_match(req$options$useragent, "^nflweatheR/")
})

test_that("IEM CSV is parsed with types and M as NA", {
  txt <- paste0(
    "station,station_name,valid(UTC),vis1_coeff,vis1_nd,drct,sknt,gust_drct,",
    "gust_sknt,ptype,precip,pres1,pres2,pres3,tmpf,dwpf\n",
    "GRB,Ashwaubenon,2024-01-14 18:00,0.123,D,253,12,250,18,S-,0.01,",
    "29.123,29.125,M,4,-3\n",
    "GRB,Ashwaubenon,2024-01-14 18:01,M,M,M,M,M,M,M,M,M,M,M,M,M\n")
  x <- parse_iem_csv(txt, "KGRB")
  expect_s3_class(x, "tbl_df")
  expect_equal(nrow(x), 2)
  expect_equal(names(x), names(iem_empty()))
  expect_equal(x$station, c("KGRB", "KGRB"))
  expect_equal(x$obs_time_utc, utc(c("2024-01-14 18:00", "2024-01-14 18:01")))
  expect_equal(attr(x$obs_time_utc, "tzone"), "UTC")
  expect_equal(x$vis1_coeff[1], 0.123)
  expect_equal(x$ptype[1], "S-")
  expect_equal(x$pres2[1], 29.125)
  expect_true(is.na(x$pres3[1]))
  expect_true(all(is.na(unlist(x[2, -(1:2)]))))
})

test_that("header-only CSV gives zero rows; non-CSV gives an error", {
  hdr <- "station,station_name,valid(UTC),tmpf\n"
  x <- parse_iem_csv(hdr, "KGRB")
  expect_equal(nrow(x), 0)
  expect_equal(names(x), names(iem_empty()))
  e <- parse_iem_csv("Unknown station provided\n", "KXXX")
  expect_equal(attr(e, "error"), "Unknown station provided")
  expect_equal(attr(parse_iem_csv("", "KXXX"), "error"), "empty response")
})

test_that("cache rules: 48 h for data, 60 days for empty windows", {
  now <- utc("2024-03-01 00:00")
  expect_false(cacheable(utc("2024-02-28 01:00"), 10, now)) # 47 h
  expect_true(cacheable(utc("2024-02-27 23:00"), 10, now))  # 49 h
  expect_false(cacheable(utc("2024-01-15 00:00"), 0, now))
  expect_true(cacheable(utc("2023-12-01 00:00"), 0, now))
  expect_equal(cache_key("KGRB", utc("2024-01-14 17:00"), utc("2024-01-14 23:00")),
               "KGRB_20240114T1700_20240114T2300.rds")
})

test_that("cache directory honours the option, and clear removes files", {
  dir <- withr::local_tempdir()
  withr::local_options(nflweatheR.cache_dir = dir)
  expect_equal(nflweather_cache_dir(), dir)
  cache_write("a.rds", iem_empty())
  expect_equal(cache_read("a.rds"), iem_empty())
  expect_null(cache_read("missing.rds"))
  expect_message(n <- nflweather_cache_clear(), "Removed 1")
  expect_equal(n, 1)
  expect_length(list.files(dir), 0)
})

test_that("iem_fetch downloads (recorded fixture) and then reads the cache", {
  skip_if_not_installed("httptest2")
  dir <- withr::local_tempdir()
  withr::local_options(nflweatheR.cache_dir = dir)
  s <- utc("2024-01-14 18:00")
  e <- utc("2024-01-14 18:10")
  httptest2::with_mock_dir("fixtures/iem", {
    x <- iem_fetch("KGRB", s, e)
  })
  expect_equal(nrow(x), 10)
  expect_equal(min(x$obs_time_utc), s)
  expect_true(max(x$obs_time_utc) < e) # ets is exclusive
  expect_true(all(x$tmpf < 32, na.rm = TRUE))
  expect_true(file.exists(file.path(dir, cache_key("KGRB", s, e))))
  # second call: no network allowed, must come from the cache
  httr2::local_mocked_responses(function(req) stop("network used"))
  expect_equal(iem_fetch("KGRB", s, e), x)
})

test_that("request errors warn and return NULL; nothing is cached", {
  dir <- withr::local_tempdir()
  withr::local_options(nflweatheR.cache_dir = dir)
  s <- utc("2024-01-14 18:00")
  e <- utc("2024-01-14 18:10")
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404))
  expect_warning(x <- iem_fetch("KGRB", s, e), "IEM request failed")
  expect_null(x)
  httr2::local_mocked_responses(function(req) httr2::response(
    status_code = 200, body = charToRaw("Unknown station provided\n")))
  expect_warning(x <- iem_fetch("KXXX", s, e), "Unknown station")
  expect_null(x)
  expect_length(list.files(dir), 0)
})

test_that("asos_stations lists stations and a venue's search order", {
  a <- asos_stations()
  expect_true(all(c("icao", "iem_id", "lat", "lon") %in% names(a)))
  expect_true("KGRB" %in% a$icao)
  expect_false(anyDuplicated(a$icao) > 0)
  used <- unique(na.omit(c(nfl_stadiums$primary_station,
    unlist(strsplit(na.omit(nfl_stadiums$backup_stations), ",")))))
  expect_true(all(used %in% a$icao))
  g <- asos_stations("GNB00")
  expect_equal(g$icao[1], "KGRB")
  expect_equal(g$role[1], "primary")
  expect_error(asos_stations("XXX00"), "not in")
})
