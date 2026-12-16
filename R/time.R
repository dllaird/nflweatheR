# Snap times in UTC from nflverse play-by-play.
#
# Findings from data-raw/04_time_alignment.R (inst/validation/time_alignment.md):
#   * 1999-2000: `time_of_day` is empty for every play.
#   * 2001-2002: "HH:MM:SS", the stadium's local wall-clock time.
#   * 2003-2004: ISO 8601 with a "Z" suffix, but the clock is still the
#     stadium's local time (not UTC).
#   * 2005 on : ISO 8601 UTC.
#   * In every era some games are shifted by whole hours, and single plays
#     can be hours (often 20 h) off their neighbours.
#   * Real-time gaps between plays are smooth: linear interpolation on
#     play_id has a median error of 0.2 min (p90 1.6 min).

# Real minutes elapsed per game-clock minute, and the extra break minutes
# at halftime and before overtime. Least-squares fit to 2008-2025 plays with
# a recorded time_of_day (data-raw/04_time_alignment.R). The intercept is
# relative to the first snap.
clock_model <- list(per_clock_min = 2.786, halftime_min = 17.785,
                    ot_break_min = 16.066, kickoff_lag_min = 2.6)

# The season up to which `time_of_day` is the stadium's local clock.
local_clock_last_season <- 2004

# Game clock elapsed, in minutes, from the start of the game.
clock_elapsed_min <- function(qtr, game_seconds_remaining,
                              quarter_seconds_remaining) {
  ifelse(qtr <= 4, (3600 - game_seconds_remaining) / 60,
         60 + 10 * (qtr - 5) + (600 - quarter_seconds_remaining) / 60)
}

# Model real minutes since the first snap.
clock_real_min <- function(qtr, clock_min) {
  clock_model$per_clock_min * clock_min +
    ifelse(qtr >= 3, clock_model$halftime_min, 0) +
    ifelse(qtr >= 5, clock_model$ot_break_min, 0)
}

# Parse `time_of_day` to UTC. `tz` is the stadium's IANA time zone (used
# for seasons <= 2004); `game_date` supplies the date for "HH:MM:SS".
parse_time_of_day <- function(tod, season, game_date, tz) {
  n <- length(tod)
  out <- rep(as.POSIXct(NA_real_, tz = "UTC"), n)
  ok <- !is.na(tod) & nzchar(tod)
  iso <- ok & grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}", tod)
  wall <- rep(NA_character_, n)
  wall[iso] <- sub("Z$", "", sub("T", " ", tod[iso]))
  hms <- ok & !iso & grepl("^\\d{1,2}:\\d{2}(:\\d{2})?$", tod)
  wall[hms] <- paste(game_date[hms], tod[hms])
  local <- season <= local_clock_last_season
  utc_i <- which(!is.na(wall) & !local)
  out[utc_i] <- as.POSIXct(wall[utc_i], format = "%Y-%m-%d %H:%M:%OS",
                           tz = "UTC")
  loc_i <- which(!is.na(wall) & local & !is.na(tz))
  for (z in unique(tz[loc_i])) {
    k <- loc_i[tz[loc_i] == z]
    v <- as.POSIXct(wall[k], format = "%Y-%m-%d %H:%M:%OS", tz = z)
    out[k] <- as.POSIXct(as.numeric(v), tz = "UTC")
  }
  out
}

# One game's plays, in play order. Returns list(time, estimated, status).
#   time      POSIXct UTC snap time
#   estimated TRUE where the time was not read directly from time_of_day
#   status    game-level code (see time_alignment.md)
game_snap_times <- function(t, hms, qtr, clock_min, kickoff = NA) {
  n <- length(t)
  tt <- as.numeric(t)
  status <- "ok"
  # "HH:MM:SS" times after local midnight belong to the next day
  if (any(hms, na.rm = TRUE)) {
    k <- which(!is.na(tt) & hms)
    if (length(k) > 1) {
      wrap <- tt[k] < stats::median(tt[k]) - 12 * 3600
      tt[k[wrap]] <- tt[k[wrap]] + 86400
    }
  }
  model <- clock_real_min(qtr, clock_min) * 60
  if (anyNA(model) && sum(!is.na(model)) >= 2) { # rows without a clock
    model <- stats::approx(which(!is.na(model)), model[!is.na(model)],
                           xout = seq_len(n), rule = 2)$y
  }
  # Each play implies a first-snap time (its time minus the modelled
  # elapsed time). Plays more than 50 min from the game's median implied
  # first snap are corrupt (the model's error is up to about 25 min).
  k <- which(!is.na(tt) & !is.na(model))
  if (length(k) >= 3) {
    implied <- tt[k] - model[k]
    bad <- abs(implied - stats::median(implied)) > 50 * 60
    tt[k[bad]] <- NA
  }
  # then single plays more than 15 min from their 9-play running median
  k <- which(!is.na(tt))
  if (length(k) >= 5) {
    med <- stats::runmed(tt[k], min(9, length(k) - (length(k) + 1) %% 2),
                         endrule = "median")
    bad <- abs(tt[k] - med) > 15 * 60
    tt[k[bad]] <- NA
  }
  shifted <- FALSE
  # game-level check against the scheduled kickoff
  k <- which(!is.na(tt) & !is.na(model))
  if (length(k) && !is.na(kickoff)) {
    # minutes from the scheduled kickoff to the first snap implied by the
    # earliest clean play (the model is least wrong near the start)
    d <- (tt[k[1]] - model[k[1]] - as.numeric(kickoff)) / 60
    if (d < -20 || d > 60) {
      h <- round(d / 60)
      if (abs(abs(d) - 720) <= 30) {
        status <- "schedule_off_12h" # schedule AM/PM error; trust plays
      } else if (h != 0 && abs(h) <= 5 && (d - 60 * h) >= -20 &&
                 (d - 60 * h) <= 60) {
        tt <- tt - h * 3600
        shifted <- TRUE
        status <- paste0("shifted_", -h, "h")
      } else {
        status <- "conflict"
        tt[] <- NA
      }
    }
  }
  est <- is.na(tt) | shifted
  k <- which(!is.na(tt))
  if (length(k) >= 2) {
    inside <- seq_len(n) > k[1] & seq_len(n) < k[length(k)] & is.na(tt)
    tt[inside] <- stats::approx(k, tt[k], xout = which(inside))$y
  }
  if (length(k) >= 1) {
    first <- k[1]
    last <- k[length(k)]
    pre <- seq_len(n) < first
    post <- seq_len(n) > last
    tt[pre] <- tt[first] + model[pre] - model[first]
    tt[post] <- tt[last] + model[post] - model[last]
  } else if (!is.na(kickoff) && status == "ok") {
    tt <- as.numeric(kickoff) + clock_model$kickoff_lag_min * 60 + model
    if (status == "ok") status <- "estimated_from_kickoff"
  } else if (status == "ok") {
    status <- "no_time"
  }
  list(time = as.POSIXct(tt, tz = "UTC"), estimated = est & !is.na(tt),
       status = status)
}

#' Snap times for play-by-play rows
#'
#' @param pbp Data frame with `game_id`, `play_id`, `season`, `game_date`,
#'   `qtr`, `game_seconds_remaining`, `quarter_seconds_remaining`,
#'   `time_of_day`.
#' @param tz Stadium IANA time zone for each row (for seasons <= 2004).
#' @param kickoff Scheduled kickoff (POSIXct UTC) for each row, or NA.
#' @return tibble with `snap_time_utc`, `time_estimated`, `time_status`, in
#'   the row order of `pbp`.
#' @noRd
snap_times <- function(pbp, tz, kickoff) {
  n <- nrow(pbp)
  tod <- as.character(pbp$time_of_day)
  t <- parse_time_of_day(tod, pbp$season, as.character(pbp$game_date), tz)
  hms <- !is.na(tod) & !grepl("T", tod)
  cm <- clock_elapsed_min(pbp$qtr, pbp$game_seconds_remaining,
                          pbp$quarter_seconds_remaining)
  out_t <- rep(NA_real_, n)
  out_e <- rep(NA, n)
  out_s <- rep(NA_character_, n)
  idx <- split(seq_len(n), pbp$game_id)
  for (i in idx) {
    i <- i[order(pbp$play_id[i])]
    r <- game_snap_times(t[i], hms[i], pbp$qtr[i], cm[i], kickoff[i[1]])
    out_t[i] <- as.numeric(r$time)
    out_e[i] <- r$estimated
    out_s[i] <- r$status
  }
  tibble::tibble(snap_time_utc = as.POSIXct(out_t, tz = "UTC"),
                 time_estimated = out_e, time_status = out_s)
}
