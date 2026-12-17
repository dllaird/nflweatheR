# Attach weather at the snap to play-by-play, and per-minute game weather.

weather_cols <- c(
  "stadium_orientation_deg", "wx_station", "wx_station_dist_mi",
  "visibility_mi", "wind_dir_deg", "wind_speed_mph", "wind_gust_dir_deg",
  "wind_gust_mph", "precip_type", "precip_in", "pressure_inhg", "temp_f",
  "dewpoint_f", "rel_humidity_pct", "wind_chill_f"
)
bookkeeping_cols <- c("wx_obs_time_utc", "wx_time_offset_min", "wx_source",
                      "wx_exposed", "wx_time_estimated", "wx_qc")
extra_cols <- c("precip_15min_in", "precip_60min_in", "visibility_coeff",
                "wind_field_angle_deg", "wind_along_mph", "wind_cross_mph")

# Observation fields matched one by one (name in the converted obs table).
match_fields <- c("visibility_mi", "visibility_coeff", "wind_dir_deg",
                  "wind_speed_mph", "wind_gust_dir_deg", "wind_gust_mph",
                  "precip_type", "precip_in", "pressure_inhg", "temp_f",
                  "dewpoint_f")

pbp_required <- c("game_id", "play_id", "season", "game_date", "qtr",
                  "game_seconds_remaining", "quarter_seconds_remaining",
                  "time_of_day", "stadium_id", "roof")

# Raw IEM rows -> one row per minute in [start, end), units converted.
# With qc = TRUE the plausibility checks of qc.R are applied first, and
# `wx_qc` names the checks that fired in each minute (NA for minutes with no
# observation, and for every minute when qc = FALSE).
convert_obs <- function(obs, start, end, qc = TRUE) {
  mins <- seq(as.numeric(start), as.numeric(end) - 60, by = 60)
  out <- tibble::tibble(obs_time_utc = as.POSIXct(mins, tz = "UTC"))
  i <- match(mins, as.numeric(obs$obs_time_utc))
  raw <- lapply(stats::setNames(nm = iem_vars), function(v) obs[[v]][i])
  qc_flags <- rep(NA_character_, length(mins))
  warm_snow <- rep(FALSE, length(mins))
  if (qc) {
    q <- qc_raw(raw)
    raw <- q$raw
    qc_flags <- ifelse(is.na(i), NA_character_, q$flags)
    warm_snow <- q$snow_too_warm
  }
  pick <- function(v) raw[[v]]
  pres <- asos_pressure(pick("pres1"), pick("pres2"), pick("pres3"))
  out$visibility_coeff <- pick("vis1_coeff")
  out$visibility_mi <- asos_visibility_mi(out$visibility_coeff,
                                          pick("vis1_nd"))
  out$wind_dir_deg <- pick("drct")
  out$wind_speed_mph <- knots_to_mph(pick("sknt"))
  out$wind_gust_dir_deg <- pick("gust_drct")
  out$wind_gust_mph <- knots_to_mph(pick("gust_sknt"))
  out$precip_type <- decode_ptype(pick("ptype"))
  out$precip_type[warm_snow] <- "unknown"
  out$precip_in <- pick("precip")
  out$pressure_inhg <- pres$pressure_inhg
  out$temp_f <- pick("tmpf")
  out$dewpoint_f <- pick("dwpf")
  out$wx_qc <- qc_flags
  out
}

# For each target minute (seconds since epoch, on the minute grid of `wx`),
# the value of `field` at the nearest minute within +-max_off that is not
# NA. Exact minute first, then -1, +1, -2, +2, ...
match_field <- function(wx, field, target, max_off) {
  v <- wx[[field]]
  t0 <- as.numeric(wx$obs_time_utc[1])
  pos <- (target - t0) / 60 + 1
  val <- v[NA_integer_][seq_along(target)]
  off <- rep(NA_integer_, length(target))
  offs <- c(0L, as.vector(rbind(-seq_len(max_off), seq_len(max_off))))
  for (o in offs) {
    need <- is.na(off) & !is.na(pos)
    if (!any(need)) break
    p <- pos[need] + o
    ok <- p >= 1 & p <= length(v)
    got <- rep(FALSE, length(p))
    got[ok] <- !is.na(v[p[ok]])
    idx <- which(need)[got]
    val[idx] <- v[p[got]]
    off[idx] <- o
  }
  list(value = val, offset = off)
}

# Share of target minutes that get a wind speed and a temperature.
station_score <- function(wx, target, max_off) {
  if (is.null(wx) || !length(target)) return(c(0, 0))
  c(mean(!is.na(match_field(wx, "wind_speed_mph", target, max_off)$value)),
    mean(!is.na(match_field(wx, "temp_f", target, max_off)$value)))
}

# Pick the station for one game: the first in search order whose window
# gives wind speed and temperature for at least half the target minutes;
# otherwise the station with the most matches. Returns NULL if none.
choose_station <- function(stations, start, end, target, max_off, cache,
                           qc = TRUE) {
  best <- NULL
  best_score <- 0
  for (j in seq_len(nrow(stations))) {
    obs <- iem_fetch(stations$icao[j], start, end, cache = cache)
    if (is.null(obs) || !nrow(obs)) next
    wx <- convert_obs(obs, start, end, qc = qc)
    sc <- station_score(wx, target, max_off)
    cand <- list(icao = stations$icao[j], dist_mi = stations$dist_mi[j],
                 wx = wx)
    if (all(sc >= 0.5)) return(cand)
    if (sum(sc) > best_score) {
      best <- cand
      best_score <- sum(sc)
    }
  }
  best
}

floor_min <- function(x) as.POSIXct(floor(as.numeric(x) / 60) * 60, tz = "UTC")

# Venue row of nfl_stadiums for each game (NA if out of scope).
game_venue <- function(stadium_id, season) {
  s <- nflweatheR::nfl_stadiums
  vapply(seq_along(stadium_id), function(i) {
    k <- which(s$stadium_id == stadium_id[i] &
                 season[i] >= s$first_season & season[i] <= s$last_season)
    if (length(k) == 1) k else NA_integer_
  }, integer(1))
}

# Apply game_venue_overrides. Returns stadium_id and roof per game.
override_venue <- function(game_id, stadium_id, roof) {
  o <- nflweatheR::game_venue_overrides
  i <- match(game_id, o$game_id)
  hit <- !is.na(i)
  stadium_id[hit] <- o$stadium_id[i[hit]]
  roof[hit] <- o$roof[i[hit]]
  list(stadium_id = stadium_id, roof = roof)
}

# TRUE if the field is open to the weather for this game.
exposed <- function(roof, roof_type) {
  out <- ifelse(roof %in% c("outdoors", "open"), TRUE,
                ifelse(roof %in% c("dome", "closed"), FALSE, NA))
  out[!is.na(roof_type) & roof_type == "canopy"] <- FALSE
  out
}

#' Add weather at the snap to nflverse play-by-play
#'
#' For every play, attaches the weather observed at the moment of the snap
#' by the nearest suitable ASOS station, from the NOAA/NCEI 1-minute ASOS
#' archive (DSI-6405/6406) served by the Iowa Environmental Mesonet. One
#' request is made per station per game, covering kickoff - 1 h to
#' kickoff + 5 h (UTC), and cached (see [nflweather_cache_dir()]).
#'
#' **Scope.** US venues open to the weather (see [nfl_stadiums]) for games
#' on or after 2000-01-01. International venues, domes and earlier games
#' keep their rows, with `NA` weather.
#'
#' **Snap time.** From `time_of_day`, corrected for its season-dependent
#' time zone and errors. Missing times are interpolated or estimated from
#' the game clock (`wx_time_estimated = TRUE`). See
#' `system.file("validation", "time_alignment.md", package = "nflweatheR")`.
#'
#' **Matching.** Each field is matched separately to the observation for
#' the snap's UTC minute, or else the nearest minute within
#' `max_offset_min` that has a value (exact minute first, then earlier
#' before later). The station is chosen per game: the primary station, or
#' else the first backup within `max_station_dist_mi` with wind and
#' temperature for at least half the game's snaps.
#'
#' **Quality control** (`qc = TRUE`). Values that cannot be physically real
#' are removed before matching, so the field falls back to the nearest
#' good minute (and a station whose wind or temperature fails for most of a
#' game is passed over for a backup). Only impossible values are removed;
#' real fast changes such as fronts and rain-cooled gusts are kept:
#' * `wind_avg_above_gust`: the 2-minute average wind exceeds the peak
#'   5-second wind of the two minutes it covers by more than 3 kt (a faulty
#'   anemometer). All wind fields of that minute are dropped.
#' * `temp_spike`, `dewpoint_spike`: a reading more than 10 F away from both
#'   neighbouring readings, in the same direction (a one-minute glitch).
#' * `temp_unreliable`, `dewpoint_unreliable`: 10 or more such spikes in
#'   the game's window, so the sensor is failing; the field is dropped for
#'   the whole window.
#' * `dewpoint_above_temp`: dew point more than 1 F above the temperature.
#'   Both are dropped.
#' * `snow_too_warm`: snow reported at a wet-bulb temperature above 3 C
#'   (37.4 F). The type becomes `"unknown"`.
#'
#' The thresholds and the evidence for them are in
#' `system.file("validation", "qc_check.md", package = "nflweatheR")`.
#'
#' @param pbp nflverse play-by-play (e.g. from `nflreadr::load_pbp()`). It
#'   must have the columns `game_id`, `play_id`, `season`, `game_date`,
#'   `qtr`, `game_seconds_remaining`, `quarter_seconds_remaining`,
#'   `time_of_day`, `stadium_id` and `roof`.
#' @param max_offset_min Largest gap, in minutes, between the snap minute
#'   and the observation used for a field.
#' @param max_station_dist_mi Largest station distance for backup stations.
#' @param indoor What to do for plays under a roof (closed retractable roof,
#'   SoFi Stadium's canopy): `"flag"` attaches the outdoor weather and sets
#'   `wx_exposed = FALSE`; `"na"` sets the weather to `NA`.
#' @param extra Add `precip_15min_in`, `precip_60min_in` (precipitation in
#'   the 15 and 60 minutes ending at the snap minute; `NA` if more than 20%
#'   of those minutes are missing), `visibility_coeff` (raw ASOS extinction
#'   coefficient) and the field-relative wind `wind_field_angle_deg`,
#'   `wind_along_mph`, `wind_cross_mph` (see [wind_field_components()]).
#' @param qc Apply the quality-control checks (see Details). `FALSE` gives
#'   the values exactly as IEM serves them.
#' @param cache Use the on-disk cache.
#' @param progress Show a progress bar.
#'
#' @return `pbp` with the same rows in the same order and all its columns,
#'   plus:
#'   \describe{
#'   \item{stadium_orientation_deg}{Bearing of the field's long axis.}
#'   \item{wx_station, wx_station_dist_mi}{ICAO id of the station used and
#'     its distance from the field.}
#'   \item{visibility_mi}{Visibility from the sensor's extinction
#'     coefficient (day or night equation), capped at 10.}
#'   \item{wind_dir_deg, wind_speed_mph}{2-minute average wind.}
#'   \item{wind_gust_dir_deg, wind_gust_mph}{Peak 5-second wind.}
#'   \item{precip_type}{Decoded precipitation identifier.}
#'   \item{precip_in}{Precipitation in that minute, inches.}
#'   \item{pressure_inhg}{Station pressure (ASOS sensor-pair rule).}
#'   \item{temp_f, dewpoint_f}{Temperature and dew point.}
#'   \item{rel_humidity_pct, wind_chill_f}{Derived, see
#'     [rel_humidity_pct()] and [wind_chill_f()].}
#'   \item{wx_obs_time_utc}{The snap minute (UTC) that was matched.}
#'   \item{wx_time_offset_min}{Largest absolute offset, in minutes, between
#'     that minute and the observation used for any field.}
#'   \item{wx_source}{`"asos_1min"` when weather was attached.}
#'   \item{wx_exposed}{`TRUE` if the field was open to the weather,
#'     `FALSE` under a roof, `NA` if unknown.}
#'   \item{wx_time_estimated}{`TRUE` if the snap time was estimated.}
#'   \item{wx_qc}{Quality-control checks that failed in the snap minute,
#'     separated by `;` (`"none"` if all passed). The affected fields then
#'     come from the nearest good minute. `NA` when no weather was attached,
#'     no observation exists for that minute, or `qc = FALSE`.}
#'   }
#' @seealso [get_game_weather()], [nfl_stadiums], [asos_stations()]
#' @export
#' @examples
#' \dontrun{
#' pbp <- nflreadr::load_pbp(2023)
#' pbp <- add_weather(pbp)
#' }
add_weather <- function(pbp, max_offset_min = 2, max_station_dist_mi = 25,
                        indoor = c("flag", "na"), extra = FALSE,
                        qc = TRUE, cache = TRUE, progress = interactive()) {
  indoor <- match.arg(indoor)
  if (!is.data.frame(pbp)) cli::cli_abort("{.arg pbp} must be a data frame.")
  miss <- setdiff(pbp_required, names(pbp))
  if (length(miss)) {
    cli::cli_abort("{.arg pbp} is missing column{?s} {.field {miss}}.")
  }
  stopifnot(is.numeric(max_offset_min), max_offset_min >= 0,
            is.numeric(max_station_dist_mi), isTRUE(qc) || isFALSE(qc))
  max_off <- as.integer(max_offset_min)
  new <- c(weather_cols, bookkeeping_cols, if (extra) extra_cols)
  clash <- intersect(new, names(pbp))
  if (length(clash)) {
    cli::cli_warn("Replacing existing column{?s} {.field {clash}}.")
  }
  n <- nrow(pbp)
  out <- empty_weather(n, extra)
  if (n == 0) return(bind_weather(pbp, out))

  # --- per game ---------------------------------------------------------
  gid <- as.character(pbp$game_id)
  first <- !duplicated(gid)
  games <- data.frame(game_id = gid[first], season = pbp$season[first],
                      game_date = as.character(pbp$game_date[first]),
                      stringsAsFactors = FALSE)
  ov <- override_venue(games$game_id, as.character(pbp$stadium_id[first]),
                       as.character(pbp$roof[first]))
  st <- nflweatheR::nfl_stadiums
  games$venue <- game_venue(ov$stadium_id, games$season)
  games$venue[!is.na(games$game_date) &
                as.Date(games$game_date) < as.Date("2000-01-01")] <- NA
  games$exposed <- exposed(ov$roof, st$roof_type[games$venue])
  gi <- match(gid, games$game_id)
  out$wx_exposed <- games$exposed[gi]
  out$stadium_orientation_deg <- st$orientation_deg[games$venue[gi]]

  todo <- which(!is.na(games$venue) &
                  !(indoor == "na" & games$exposed %in% FALSE))
  if (!length(todo)) return(bind_weather(pbp, out))

  # --- snap times (in-scope games only) -----------------------------------
  rows <- which(gi %in% todo)
  tz <- st$tz[games$venue[gi[rows]]]
  ko <- game_kickoffs$kickoff_utc[match(gid[rows], game_kickoffs$game_id)]
  sub <- as.data.frame(pbp)[rows, pbp_required]
  sub$time_of_day <- as.character(sub$time_of_day)
  snaps <- snap_times(sub, tz, ko)
  snap_min <- as.numeric(floor_min(snaps$snap_time_utc))
  out$wx_obs_time_utc[rows] <- as.POSIXct(snap_min, tz = "UTC")
  out$wx_time_estimated[rows] <- snaps$time_estimated

  if (progress) {
    pb <- cli::cli_progress_bar("Fetching weather", total = length(todo))
  }
  for (g in todo) {
    if (progress) cli::cli_progress_update(id = pb)
    r <- rows[gi[rows] == g]
    tgt <- snap_min[match(r, rows)]
    if (all(is.na(tgt))) next
    kick <- game_kickoffs$kickoff_utc[match(games$game_id[g],
                                            game_kickoffs$game_id)]
    win <- game_window(kick, tgt, max_off)
    stations <- stadium_station_list(st[games$venue[g], ])
    stations <- stations[stations$role == "primary" |
                           stations$dist_mi <= max_station_dist_mi, ]
    if (!nrow(stations)) next
    pick <- choose_station(stations, win[1], win[2], tgt[!is.na(tgt)],
                           max_off, cache, qc = qc)
    if (is.null(pick)) next
    out$wx_station[r] <- pick$icao
    out$wx_station_dist_mi[r] <- pick$dist_mi
    out$wx_source[r] <- "asos_1min"
    worst <- rep(NA_integer_, length(r))
    for (f in match_fields) {
      m <- match_field(pick$wx, f, tgt, max_off)
      if (f %in% names(out)) out[[f]][r] <- m$value
      if (f != "visibility_coeff") {
        worst <- pmax(worst, abs(m$offset), na.rm = TRUE)
      }
    }
    out$wx_time_offset_min[r] <- worst
    pos <- (tgt - as.numeric(pick$wx$obs_time_utc[1])) / 60 + 1
    out$wx_qc[r] <- pick$wx$wx_qc[pos]
    if (extra) {
      out$visibility_coeff[r] <- match_field(pick$wx, "visibility_coeff",
                                             tgt, max_off)$value
      out$precip_15min_in[r] <- window_sum(pick$wx, tgt, 15)
      out$precip_60min_in[r] <- window_sum(pick$wx, tgt, 60)
    }
  }
  if (progress) cli::cli_progress_done(id = pb)

  out$rel_humidity_pct <- rel_humidity_pct(out$temp_f, out$dewpoint_f)
  out$wind_chill_f <- wind_chill_f(out$temp_f, out$wind_speed_mph)
  if (extra) {
    wf <- wind_field_components(out$wind_dir_deg, out$wind_speed_mph,
                                out$stadium_orientation_deg)
    out$wind_field_angle_deg <- wf$wind_field_angle_deg
    out$wind_along_mph <- wf$wind_along_mph
    out$wind_cross_mph <- wf$wind_cross_mph
  }
  if (indoor == "na") {
    under <- out$wx_exposed %in% FALSE
    for (f in c(setdiff(weather_cols, "stadium_orientation_deg"),
                "wx_source", "wx_time_offset_min", "wx_qc",
                if (extra) extra_cols)) {
      out[[f]][under] <- NA
    }
  }
  bind_weather(pbp, out)
}

# Fetch window for one game: kickoff - 1 h to kickoff + 5 h, widened to
# cover every snap (+- max_off) if a game ran long or started late.
game_window <- function(kick, snap_min, max_off) {
  s <- range(snap_min, na.rm = TRUE)
  lo <- s[1] - (max_off + 60) * 60 # also covers precip_60min_in
  hi <- s[2] + (max_off + 1) * 60
  if (!is.na(kick)) {
    lo <- min(lo, as.numeric(kick) - 3600)
    hi <- max(hi, as.numeric(kick) + 5 * 3600)
  }
  as.POSIXct(c(floor(lo / 60) * 60, ceiling(hi / 60) * 60), tz = "UTC")
}

# Precipitation in the `width` minutes ending at each target minute;
# NA if more than 20% of the minutes are missing.
window_sum <- function(wx, target, width) {
  t0 <- as.numeric(wx$obs_time_utc[1])
  v <- wx$precip_in
  vapply(target, function(t) {
    if (is.na(t)) return(NA_real_)
    p <- (t - t0) / 60 + 1 - (seq_len(width) - 1)
    p <- p[p >= 1 & p <= length(v)]
    x <- v[p]
    if (length(x) < width || mean(is.na(x)) > 0.2) return(NA_real_)
    sum(x, na.rm = TRUE)
  }, numeric(1))
}

empty_weather <- function(n, extra) {
  out <- list(
    stadium_orientation_deg = rep(NA_real_, n),
    wx_station = rep(NA_character_, n),
    wx_station_dist_mi = rep(NA_real_, n),
    visibility_mi = rep(NA_real_, n),
    wind_dir_deg = rep(NA_real_, n),
    wind_speed_mph = rep(NA_real_, n),
    wind_gust_dir_deg = rep(NA_real_, n),
    wind_gust_mph = rep(NA_real_, n),
    precip_type = rep(NA_character_, n),
    precip_in = rep(NA_real_, n),
    pressure_inhg = rep(NA_real_, n),
    temp_f = rep(NA_real_, n),
    dewpoint_f = rep(NA_real_, n),
    rel_humidity_pct = rep(NA_real_, n),
    wind_chill_f = rep(NA_real_, n),
    wx_obs_time_utc = as.POSIXct(rep(NA_real_, n), tz = "UTC"),
    wx_time_offset_min = rep(NA_integer_, n),
    wx_source = rep(NA_character_, n),
    wx_exposed = rep(NA, n),
    wx_time_estimated = rep(NA, n),
    wx_qc = rep(NA_character_, n)
  )
  if (extra) {
    out$precip_15min_in <- rep(NA_real_, n)
    out$precip_60min_in <- rep(NA_real_, n)
    out$visibility_coeff <- rep(NA_real_, n)
    out$wind_field_angle_deg <- rep(NA_real_, n)
    out$wind_along_mph <- rep(NA_real_, n)
    out$wind_cross_mph <- rep(NA_real_, n)
  }
  out
}

bind_weather <- function(pbp, out) {
  for (f in names(out)) pbp[[f]] <- out[[f]]
  pbp
}

#' Minute-by-minute weather for whole games
#'
#' Returns every 1-minute ASOS observation from kickoff - 1 h to
#' kickoff + 5 h (UTC) for each game, from the station [add_weather()]
#' would use. The station is judged on kickoff to kickoff + 3.5 h.
#'
#' @param games A data frame with one row per game and the columns
#'   `game_id` and `stadium_id` (e.g. `nflreadr::load_schedules()`), and
#'   optionally `roof`. Kickoff times come from the bundled schedule
#'   reference (games played on or after 2000-01-01 when the package was
#'   built). For other games, give `gameday` and `gametime` (US Eastern, as
#'   in nflverse schedules).
#' @inheritParams add_weather
#' @return A tibble with one row per game and minute: `game_id`,
#'   `stadium_id`, `wx_station`, `wx_station_dist_mi`, `wx_exposed`,
#'   `obs_time_utc`, `minutes_from_kickoff`, the weather fields of
#'   [add_weather()] plus `visibility_coeff`, and `wx_qc` (the
#'   quality-control checks that failed in that minute; see
#'   [add_weather()]). Games out of scope or without data have no rows.
#' @export
#' @examples
#' \dontrun{
#' sched <- nflreadr::load_schedules(2023)
#' get_game_weather(sched[sched$game_id == "2023_15_DEN_DET", ])
#' }
get_game_weather <- function(games, max_offset_min = 2,
                             max_station_dist_mi = 25, qc = TRUE,
                             cache = TRUE, progress = interactive()) {
  if (!is.data.frame(games)) {
    cli::cli_abort("{.arg games} must be a data frame.")
  }
  miss <- setdiff(c("game_id", "stadium_id"), names(games))
  if (length(miss)) {
    cli::cli_abort("{.arg games} is missing column{?s} {.field {miss}}.")
  }
  games <- as.data.frame(games)[!duplicated(games$game_id), , drop = FALSE]
  max_off <- as.integer(max_offset_min)
  season <- if ("season" %in% names(games)) games$season else
    as.integer(substr(games$game_id, 1, 4))
  roof <- if ("roof" %in% names(games)) as.character(games$roof) else
    rep(NA_character_, nrow(games))
  ov <- override_venue(games$game_id, as.character(games$stadium_id), roof)
  st <- nflweatheR::nfl_stadiums
  venue <- game_venue(ov$stadium_id, season)
  kick <- game_kickoffs$kickoff_utc[match(games$game_id,
                                          game_kickoffs$game_id)]
  if (all(c("gameday", "gametime") %in% names(games))) {
    sched <- as.POSIXct(paste(games$gameday, games$gametime),
                        format = "%Y-%m-%d %H:%M", tz = "America/New_York")
    sched <- as.POSIXct(as.numeric(sched), tz = "UTC")
    kick[is.na(kick)] <- sched[is.na(kick)]
  }
  venue[!is.na(kick) & kick < as.POSIXct("2000-01-01", tz = "UTC")] <- NA
  res <- vector("list", nrow(games))
  if (progress) {
    pb <- cli::cli_progress_bar("Fetching weather", total = nrow(games))
  }
  for (g in seq_len(nrow(games))) {
    if (progress) cli::cli_progress_update(id = pb)
    if (is.na(venue[g]) || is.na(kick[g])) next
    k <- floor(as.numeric(kick[g]) / 60) * 60
    start <- as.POSIXct(k - 3600, tz = "UTC")
    end <- as.POSIXct(k + 5 * 3600, tz = "UTC")
    stations <- stadium_station_list(st[venue[g], ])
    stations <- stations[stations$role == "primary" |
                           stations$dist_mi <= max_station_dist_mi, ]
    if (!nrow(stations)) next
    pick <- choose_station(stations, start, end,
                           seq(k, k + 210 * 60, by = 60), max_off, cache,
                           qc = qc)
    if (is.null(pick)) next
    wx <- pick$wx
    wx$rel_humidity_pct <- rel_humidity_pct(wx$temp_f, wx$dewpoint_f)
    wx$wind_chill_f <- wind_chill_f(wx$temp_f, wx$wind_speed_mph)
    res[[g]] <- tibble::tibble(
      game_id = games$game_id[g], stadium_id = ov$stadium_id[g],
      wx_station = pick$icao, wx_station_dist_mi = pick$dist_mi,
      wx_exposed = exposed(ov$roof[g], st$roof_type[venue[g]]),
      minutes_from_kickoff = as.integer((as.numeric(wx$obs_time_utc) -
                                           as.numeric(kick[g])) %/% 60),
      wx[, c("obs_time_utc", "visibility_mi", "visibility_coeff",
             "wind_dir_deg", "wind_speed_mph", "wind_gust_dir_deg",
             "wind_gust_mph", "precip_type", "precip_in", "pressure_inhg",
             "temp_f", "dewpoint_f", "rel_humidity_pct", "wind_chill_f",
             "wx_qc")]
    )
  }
  if (progress) cli::cli_progress_done(id = pb)
  res <- res[!vapply(res, is.null, logical(1))]
  if (!length(res)) {
    return(tibble::tibble(game_id = character(), stadium_id = character(),
                          obs_time_utc = as.POSIXct(character(), tz = "UTC")))
  }
  out <- do.call(rbind, res)
  out[, c("game_id", "stadium_id", "wx_station", "wx_station_dist_mi",
          "wx_exposed", "obs_time_utc", "minutes_from_kickoff",
          setdiff(names(out), c("game_id", "stadium_id", "wx_station",
                                "wx_station_dist_mi", "wx_exposed",
                                "obs_time_utc", "minutes_from_kickoff")))]
}
