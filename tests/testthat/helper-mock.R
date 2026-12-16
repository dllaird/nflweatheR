# Helpers for add_weather() tests: synthetic play-by-play and a fake IEM
# service whose values are simple functions of the minute.

utc <- function(x) as.POSIXct(x, tz = "UTC")

# Synthetic play-by-play for one game, timed with the package's clock model.
fake_pbp <- function(game_id, kickoff, stadium_id, roof = "outdoors",
                     season = as.integer(substr(game_id, 1, 4)), n = 60,
                     tod = TRUE) {
  gsr <- round(seq(3600, 30, length.out = n))
  qtr <- 4 - (gsr - 1) %/% 900
  qsr <- gsr - (4 - qtr) * 900
  cm <- clock_elapsed_min(qtr, gsr, qsr)
  t <- kickoff + clock_model$kickoff_lag_min * 60 +
    clock_real_min(qtr, cm) * 60
  data.frame(
    game_id = game_id, play_id = seq_len(n) * 10, season = season,
    game_date = format(kickoff - 6 * 3600, "%Y-%m-%d", tz = "UTC"),
    qtr = qtr, game_seconds_remaining = gsr,
    quarter_seconds_remaining = qsr,
    time_of_day = if (tod) format(t, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC") else
      NA_character_,
    stadium_id = stadium_id, roof = roof, desc = paste("play", seq_len(n)),
    stringsAsFactors = FALSE)
}

# Values the fake service reports for a minute (seconds since epoch).
fake_temp <- function(t) 30 + (t / 60) %% 10
fake_wind_kt <- function(t) 5 + (t / 60) %% 7

# A mock for httr2::local_mocked_responses(). `stations` lists the IEM ids
# that have data; `missing_every` blanks every k-th minute's tmpf.
fake_iem <- function(stations = c("GRB", "HOU"), missing_every = 0,
                     log = NULL) {
  function(req) {
    q <- httr2::url_parse(req$url)$query
    if (!is.null(log)) log$calls <- c(log$calls, q$station)
    hdr <- paste0("station,station_name,valid(UTC),vis1_coeff,vis1_nd,drct,",
                  "sknt,gust_drct,gust_sknt,ptype,precip,pres1,pres2,pres3,",
                  "tmpf,dwpf\n")
    if (!q$station %in% stations) {
      return(httr2::response(200, body = charToRaw(hdr)))
    }
    s <- as.numeric(as.POSIXct(q$sts, format = "%Y-%m-%dT%H:%MZ", tz = "UTC"))
    e <- as.numeric(as.POSIXct(q$ets, format = "%Y-%m-%dT%H:%MZ", tz = "UTC"))
    t <- seq(s, e - 60, by = 60)
    tmp <- as.character(fake_temp(t))
    if (missing_every > 0) tmp[(t / 60) %% missing_every == 0] <- "M"
    body <- paste0(
      q$station, ",Test,", format(as.POSIXct(t, tz = "UTC"), "%Y-%m-%d %H:%M"),
      ",0.05,D,270,", fake_wind_kt(t), ",280,", fake_wind_kt(t) + 5,
      ",NP,0.00,29.50,29.52,M,", tmp, ",20\n", collapse = "")
    httr2::response(200, body = charToRaw(paste0(hdr, body)))
  }
}
