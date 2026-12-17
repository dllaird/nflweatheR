# Plausibility checks on 1-minute ASOS observations.
#
# The checks only remove values that cannot be physically real. Each rule
# and threshold was calibrated on every cached IEM window from the
# 2016-2025 build (932,602 station-minutes); see
# data-raw/checks/qc_calibration.R and inst/validation/qc_check.md.
#
#   wind_avg_above_gust  The 2-minute average wind exceeds the peak 5-second
#                        wind of that minute and the minute before (the two
#                        minutes it averages) by more than 3 kt. An average
#                        cannot exceed its maximum: 3 kt allows for the
#                        rounding to whole knots and the 5-second sampling.
#                        All wind fields of the minute are dropped.
#   temp_spike,          A reading that differs by more than 10 F from both
#   dewpoint_spike       of its nearest neighbours (within 3 minutes), in
#                        the same direction. The ASOS sensor responds over
#                        about a minute, so a real change cannot jump out
#                        and back within one minute. Real fast changes (fronts,
#                        rain-cooled outflow) take several minutes and are
#                        never flagged.
#   temp_unreliable,     10 or more spikes of the field in one window: the
#   dewpoint_unreliable  sensor is failing (KPHL 2024-12-29 alternates
#                        between 63 F and 3 F for hours), and the
#                        single-minute rule can then keep the bad values and
#                        flag the good ones. The field is dropped for the
#                        whole window. No other window had more than 4.
#   dewpoint_above_temp  Dew point above temperature by more than 1 F (beyond
#                        rounding). Both values are dropped, since it is not
#                        known which sensor is wrong.
#   snow_too_warm        Snow reported with a wet-bulb temperature above
#                        3 C (37.4 F), where snow cannot reach the ground.
#                        Wet-bulb, not air temperature, so that snow falling
#                        through dry air above freezing is kept. The type
#                        becomes "unknown"; the precipitation amount is kept.

qc_limits <- list(
  wind_gust_tol_kt = 3,
  spike_f = 10,
  spikes_unreliable = 10,
  dewpoint_excess_f = 1,
  snow_max_wetbulb_f = 37.4
)

#' Wet-bulb temperature (Stull 2011)
#'
#' @param temp_f,dewpoint_f Air temperature and dew point, degF.
#' @return Wet-bulb temperature, degF. Stull's fit to the psychrometric
#'   equation at sea-level pressure; within about 1 C for RH 5-99% and
#'   -20 to 50 C.
#' @references Stull, R., 2011: Wet-bulb temperature from relative humidity
#'   and air temperature. J. Appl. Meteor. Climatol., 50, 2267-2269.
#' @noRd
wet_bulb_f <- function(temp_f, dewpoint_f) {
  t <- f_to_c(temp_f)
  rh <- rel_humidity_pct(temp_f, dewpoint_f)
  tw <- t * atan(0.151977 * sqrt(rh + 8.313659)) + atan(t + rh) -
    atan(rh - 1.676331) + 0.00391838 * rh^1.5 * atan(0.023101 * rh) -
    4.686035
  tw * 9 / 5 + 32
}

# TRUE where v[i] differs by more than `lim` from both its nearest non-NA
# neighbours (looking at most `reach` minutes each way), in the same
# direction. `v` is on a contiguous 1-minute grid.
spike_flag <- function(v, lim, reach = 3) {
  n <- length(v)
  idx <- seq_len(n)
  neighbour <- function(dir) {
    out <- rep(NA_real_, n)
    for (k in seq_len(reach)) {
      j <- idx + dir * k
      ok <- j >= 1 & j <= n & is.na(out)
      out[ok] <- v[j[ok]]
    }
    out
  }
  a <- v - neighbour(-1)
  b <- v - neighbour(1)
  !is.na(a) & !is.na(b) & sign(a) == sign(b) & abs(a) > lim & abs(b) > lim
}

# Apply the checks to raw IEM fields on the minute grid (a named list of
# equal-length vectors, as read by convert_obs()). Returns the cleaned
# fields and, per minute, the names of the checks that fired ("none" if
# none did).
qc_raw <- function(raw) {
  n <- length(raw$tmpf)
  hit <- list()
  flag <- function(name, where) hit[[name]] <<- where

  # wind: 2-min average above the peak gust of the minutes it covers
  g <- suppressWarnings(pmax(raw$gust_sknt, c(NA, raw$gust_sknt[-n]),
                             na.rm = TRUE))
  w <- !is.na(raw$sknt) & !is.na(g) &
    raw$sknt > g + qc_limits$wind_gust_tol_kt
  flag("wind_avg_above_gust", w)
  for (f in c("drct", "sknt", "gust_drct", "gust_sknt")) raw[[f]][w] <- NA

  # one-minute spikes (judged on the raw series, then removed)
  ts <- spike_flag(raw$tmpf, qc_limits$spike_f)
  ds <- spike_flag(raw$dwpf, qc_limits$spike_f)
  flag("temp_spike", ts)
  flag("dewpoint_spike", ds)
  had_t <- !is.na(raw$tmpf)
  had_d <- !is.na(raw$dwpf)
  raw$tmpf[ts] <- NA
  raw$dwpf[ds] <- NA
  # a failing sensor: drop the field for the whole window
  if (sum(ts) >= qc_limits$spikes_unreliable) {
    flag("temp_unreliable", had_t)
    raw$tmpf[] <- NA
  }
  if (sum(ds) >= qc_limits$spikes_unreliable) {
    flag("dewpoint_unreliable", had_d)
    raw$dwpf[] <- NA
  }

  # dew point above temperature
  bad <- !is.na(raw$tmpf) & !is.na(raw$dwpf) &
    raw$dwpf > raw$tmpf + qc_limits$dewpoint_excess_f
  flag("dewpoint_above_temp", bad)
  raw$tmpf[bad] <- NA
  raw$dwpf[bad] <- NA

  # snow where the wet-bulb temperature is too warm for it
  snow <- grepl("^S", toupper(trimws(raw$ptype)))
  tw <- wet_bulb_f(raw$tmpf, raw$dwpf)
  warm <- snow & !is.na(tw) & tw > qc_limits$snow_max_wetbulb_f
  flag("snow_too_warm", warm)

  flags <- rep("none", n)
  for (nm in names(hit)) {
    k <- which(hit[[nm]])
    flags[k] <- ifelse(flags[k] == "none", nm, paste(flags[k], nm, sep = ";"))
  }
  list(raw = raw, flags = flags, snow_too_warm = warm)
}
