# Unit conversions and derived quantities ----------------------------------
#
# Every function here is vectorised, NA-propagating and free of network calls.

#' Convert knots to miles per hour
#'
#' 1 international knot = 1852 m/h and 1 statute mile = 1609.344 m, so
#' 1 kt = 1.150779 mph.
#'
#' @param x Numeric vector of speeds in knots.
#' @return Numeric vector of speeds in mph.
#' @family conversions
#' @export
#' @examples
#' knots_to_mph(c(0, 10, NA))
knots_to_mph <- function(x) {
  x * (1852 / 1609.344)
}

#' Relative humidity from temperature and dew point
#'
#' Uses the Magnus formula with the constants of Alduchov & Eskridge (1996),
#' a = 17.625 and b = 243.04 degC, which they recommend for -40 to 50 degC:
#'
#' \deqn{RH = 100 \frac{\exp(a T_d / (b + T_d))}{\exp(a T / (b + T))}}
#'
#' with \eqn{T} and \eqn{T_d} in degC.
#'
#' @references Alduchov, O. A., and R. E. Eskridge, 1996: Improved Magnus
#'   form approximation of saturation vapor pressure. *J. Appl. Meteor.*,
#'   35, 601-609. \doi{10.1175/1520-0450(1996)035<0601:IMFAOS>2.0.CO;2}
#'
#' @param temp_f,dewpoint_f Air temperature and dew point in degF.
#' @return Relative humidity in percent, capped at 100. `NA` when either
#'   input is `NA`.
#' @family conversions
#' @export
#' @examples
#' rel_humidity_pct(c(70, 32), c(50, 32))
rel_humidity_pct <- function(temp_f, dewpoint_f) {
  a <- 17.625
  b <- 243.04
  t <- f_to_c(temp_f)
  td <- f_to_c(dewpoint_f)
  rh <- 100 * exp(a * td / (b + td)) / exp(a * t / (b + t))
  pmin(rh, 100)
}

#' NWS (2001) wind chill
#'
#' \deqn{WC = 35.74 + 0.6215 T - 35.75 V^{0.16} + 0.4275 T V^{0.16}}
#'
#' with \eqn{T} in degF and \eqn{V} the wind speed in mph. Following the
#' NWS, the index is defined only for \eqn{T \le 50} degF and
#' \eqn{V > 3} mph; outside that range the result is `NA`.
#'
#' @references NOAA/NWS (2001), Wind Chill Temperature Index,
#'   <https://www.weather.gov/media/epz/wxcalc/windChill.pdf>.
#'
#' @param temp_f Air temperature in degF.
#' @param wind_mph Wind speed in mph.
#' @return Wind chill in degF, or `NA`.
#' @family conversions
#' @export
#' @examples
#' wind_chill_f(c(0, 60, 20), c(15, 15, 2))
wind_chill_f <- function(temp_f, wind_mph) {
  v16 <- wind_mph^0.16
  wc <- 35.74 + 0.6215 * temp_f - 35.75 * v16 + 0.4275 * temp_f * v16
  ok <- !is.na(temp_f) & !is.na(wind_mph) & temp_f <= 50 & wind_mph > 3
  wc[!ok] <- NA_real_
  wc
}

#' Visibility from an ASOS extinction coefficient
#'
#' Converts the 1-minute extinction coefficient reported by the ASOS forward
#' scatter sensor (DSI-6405, `vis1_coeff`) into a visibility in statute
#' miles, using the same day/night equations as the NWS ASOS algorithm as
#' described by Rasmussen et al. (1999, section 6c):
#'
#' * **Day** (`nd = "D"`): Koschmieder's law with a contrast threshold
#'   \eqn{\epsilon = 0.055}, \eqn{V = -\ln(0.055)/\sigma \approx 2.90/\sigma}.
#' * **Night** (`nd = "N"`): the simplified Allard's law
#'   \eqn{C_{DB} V = I_0 \exp(-\sigma V)} with \eqn{I_0 = 25} candles and
#'   \eqn{C_{DB} = 0.084} mi\eqn{^{-1}}, solved numerically for \eqn{V}.
#' * Unknown day/night flag: day equation (the more conservative of the two).
#'
#' The result is capped at 10 mi, matching ASOS reporting. Unlike a METAR
#' value it is a single-minute estimate: ASOS reports a 10-minute harmonic
#' mean, rounded down to a reportable increment.
#'
#' **Units of the coefficient.** NCEI's DSI-6405 documentation does not state
#' them. Comparing IEM's coefficients with METAR visibility at the same
#' stations gives a much better fit when the coefficient is read as
#' km\eqn{^{-1}} than as mi\eqn{^{-1}}, so `"per_km"` is the default. This is
#' an empirical finding, listed in `inst/TODO_verify.md`.
#'
#' @references Rasmussen, R. M., J. Vivekanandan, J. Cole, B. Myers, and
#'   C. Masters, 1999: The estimation of snowfall rate using visibility.
#'   *J. Appl. Meteor.*, 38, 1542-1563.
#'   \doi{10.1175/1520-0450(1999)038<1542:TEOSRU>2.0.CO;2}
#'
#' @param coeff Extinction coefficient.
#' @param nd Day/night flag from the sensor (`"D"`/`"N"`, any case).
#' @param coeff_units Units of `coeff`: `"per_km"` or `"per_mi"`.
#' @param cap_mi Maximum reported value. Use `Inf` for no cap.
#' @return Visibility in statute miles.
#' @family conversions
#' @export
#' @examples
#' asos_visibility_mi(c(0.05, 0.5, 2), c("D", "D", "N"))
asos_visibility_mi <- function(coeff, nd = NA_character_,
                               coeff_units = c("per_km", "per_mi"),
                               cap_mi = 10) {
  coeff_units <- match.arg(coeff_units)
  n <- length(coeff)
  nd <- rep_len(toupper(as.character(nd)), n)
  sigma_mi <- if (coeff_units == "per_km") coeff * 1.609344 else coeff
  out <- rep(NA_real_, n)
  ok <- !is.na(sigma_mi) & sigma_mi >= 0
  night <- ok & !is.na(nd) & nd == "N"
  day <- ok & !night
  out[day] <- -log(0.055) / sigma_mi[day]
  if (any(night)) {
    out[night] <- vapply(sigma_mi[night], allard_night_vis_mi, numeric(1))
  }
  pmin(out, cap_mi)
}

# Solve C_DB * V = I0 * exp(-sigma * V) for V (miles); sigma in mi^-1.
allard_night_vis_mi <- function(sigma, i0 = 25, cdb = 0.084) {
  vmax <- i0 / cdb # visibility when sigma -> 0
  if (sigma <= 0) {
    return(vmax)
  }
  f <- function(v) log(i0 / (cdb * v)) / v - sigma
  stats::uniroot(f, lower = 1e-8, upper = vmax, tol = 1e-9)$root
}

#' ASOS station pressure from up to three sensors
#'
#' Applies the rule in the ASOS User's Guide (NWS 1998, section 3.3.2): the
#' reported pressure is the lowest value from a pair of sensors that agree
#' within 0.04 inHg. If no pair agrees (or fewer than two sensors report),
#' the median of the available sensors is used instead.
#'
#' @param pres1,pres2,pres3 Sensor pressures in inHg.
#' @param tol Agreement tolerance in inHg.
#' @return A tibble with `pressure_inhg` and `pressure_rule`
#'   (`"asos_pair"`, `"median"` or `NA` when no sensor reports).
#' @family conversions
#' @export
#' @examples
#' asos_pressure(c(29.00, 29.00, NA), c(29.03, 29.10, NA), c(NA, 29.20, NA))
asos_pressure <- function(pres1, pres2 = NA_real_, pres3 = NA_real_,
                          tol = 0.04) {
  n <- max(length(pres1), length(pres2), length(pres3))
  p <- cbind(rep_len(as.numeric(pres1), n), rep_len(as.numeric(pres2), n),
             rep_len(as.numeric(pres3), n))
  value <- rep(NA_real_, n)
  rule <- rep(NA_character_, n)
  pairs <- list(c(1, 2), c(1, 3), c(2, 3))
  # small epsilon so 0.04 exactly counts as agreement despite float error
  eps <- 1e-9
  for (i in seq_len(n)) {
    row <- p[i, ]
    if (all(is.na(row))) next
    cand <- numeric(0)
    for (pr in pairs) {
      a <- row[pr[1]]
      b <- row[pr[2]]
      if (!is.na(a) && !is.na(b) && abs(a - b) <= tol + eps) {
        cand <- c(cand, a, b)
      }
    }
    if (length(cand)) {
      value[i] <- min(cand)
      rule[i] <- "asos_pair"
    } else {
      value[i] <- stats::median(row, na.rm = TRUE)
      rule[i] <- "median"
    }
  }
  tibble::tibble(pressure_inhg = value, pressure_rule = rule)
}

#' Decode the ASOS precipitation identifier
#'
#' Decodes the DSI-6406 precipitation identifier (`ptype` on IEM). NCEI
#' documents `NP` (no precipitation), `R` (rain) and `S` (snow), with
#' optional intensity `-` (light) or `+` (heavy). The archive also contains
#' `P` (precipitation detected but type unknown) and `M` (missing).
#' Other codes (`?0`-`?3`, `P?`, `--`, ...) look like field misalignment in
#' the raw records and are decoded as `"unknown"`.
#'
#' @param x Character vector of raw codes.
#' @return Character vector: `"none"`, `"rain"`, `"light rain"`,
#'   `"heavy rain"`, `"snow"`, `"light snow"`, `"heavy snow"`,
#'   `"precip (type unknown)"`, `"unknown"`, or `NA` for missing.
#' @family conversions
#' @export
#' @examples
#' decode_ptype(c("NP", "R-", "S+", "S", "P", "?1", "M", NA))
decode_ptype <- function(x) {
  code <- toupper(trimws(as.character(x)))
  out <- rep("unknown", length(code))
  out[is.na(code) | code %in% c("", "M")] <- NA_character_
  out[code %in% "NP"] <- "none"
  out[code %in% "P"] <- "precip (type unknown)"
  for (base in c("R", "S")) {
    word <- if (base == "R") "rain" else "snow"
    out[code %in% base] <- word
    out[code %in% paste0(base, "-")] <- paste("light", word)
    out[code %in% paste0(base, "+")] <- paste("heavy", word)
  }
  out
}

#' Great-circle distance in statute miles
#'
#' Haversine formula on a sphere of radius 3958.7613 mi (the IUGG mean
#' Earth radius, 6371.0088 km).
#'
#' @param lat1,lon1,lat2,lon2 Coordinates in decimal degrees.
#' @return Distance in miles.
#' @family conversions
#' @export
#' @examples
#' # Lambeau Field to Green Bay Austin Straubel airport
#' haversine_mi(44.5013, -88.0622, 44.4794, -88.1367)
haversine_mi <- function(lat1, lon1, lat2, lon2) {
  r <- 6371.0088 / 1.609344
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 +
    cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}

#' Field-relative wind components
#'
#' Splits the wind into components along and across the field's long axis.
#'
#' Sign convention: `orientation_deg` is the bearing of the long axis in
#' \[0, 180), so it points from one end zone (the "south-ish" end, on the
#' side of bearing `orientation_deg + 180`) toward the other.
#'
#' * `wind_along_mph` > 0: the wind blows **toward** bearing
#'   `orientation_deg`, i.e. a tailwind for a team moving in that direction.
#' * `wind_cross_mph` > 0: the wind blows toward the **right** of that
#'   direction (90 degrees clockwise from `orientation_deg`).
#' * `wind_field_angle_deg`: smallest angle (0-90) between the wind and the
#'   field's long axis. 0 means straight down the field, 90 straight across.
#'
#' `wind_dir_deg` follows meteorological convention: the direction the wind
#' blows **from**.
#'
#' @param wind_dir_deg Wind direction (from), degrees.
#' @param wind_speed_mph Wind speed, mph.
#' @param orientation_deg Field long-axis bearing in \[0, 180).
#' @return A tibble with `wind_field_angle_deg`, `wind_along_mph`,
#'   `wind_cross_mph`.
#' @family conversions
#' @export
#' @examples
#' # North-south field, wind from the south at 10 mph: a 10 mph tailwind
#' # for the team moving north.
#' wind_field_components(180, 10, 0)
wind_field_components <- function(wind_dir_deg, wind_speed_mph,
                                  orientation_deg) {
  to_dir <- (wind_dir_deg + 180) %% 360 # direction the air moves toward
  delta <- (to_dir - orientation_deg) * pi / 180
  along <- wind_speed_mph * cos(delta)
  cross <- wind_speed_mph * sin(delta)
  ang <- abs(((wind_dir_deg - orientation_deg) + 180) %% 360 - 180)
  ang <- pmin(ang, 180 - ang)
  calm <- !is.na(wind_speed_mph) & wind_speed_mph == 0
  ang[calm] <- NA_real_
  tibble::tibble(
    wind_field_angle_deg = ang,
    wind_along_mph = along,
    wind_cross_mph = cross
  )
}

f_to_c <- function(x) (x - 32) * 5 / 9
