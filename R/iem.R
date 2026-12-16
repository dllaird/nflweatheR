# Client for the Iowa Environmental Mesonet (IEM) 1-minute ASOS service.
#
# Service: https://mesonet.agron.iastate.edu/cgi-bin/request/asos1min.py
# IEM serves the NOAA/NCEI DSI-6405 (page 1) and DSI-6406 (page 2) archives.
# Verified behaviour (2026-12):
#   * `station` takes the 3-letter IEM id (`GRB`); the ICAO id (`KGRB`) is
#     rejected with "Unknown station provided".
#   * `vars` is required and repeated once per variable.
#   * `sts` is inclusive and `ets` exclusive, ISO 8601 (`2024-01-14T18:00Z`).
#   * `tz=UTC` gives the `valid(UTC)` column; missing values are `M`.

iem_url <- "https://mesonet.agron.iastate.edu/cgi-bin/request/asos1min.py"

# Variables requested from IEM (columns of IEM's `alldata_1minute` table).
iem_vars <- c("vis1_coeff", "vis1_nd", "drct", "sknt", "gust_drct",
              "gust_sknt", "ptype", "precip", "pres1", "pres2", "pres3",
              "tmpf", "dwpf")

iem_user_agent <- function() {
  paste0("nflweatheR/", utils::packageVersion("nflweatheR"),
         " (R package; play-by-play weather from IEM 1-minute ASOS)")
}

# ICAO id -> IEM id. Contiguous-US stations drop the leading "K".
iem_station_id <- function(icao) {
  ifelse(nchar(icao) == 4 & substr(icao, 1, 1) == "K",
         substr(icao, 2, 4), icao)
}

fmt_iem_time <- function(x) {
  format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%dT%H:%MZ", tz = "UTC")
}

iem_request <- function(icao, start_utc, end_utc) {
  q <- c(list(station = iem_station_id(icao)),
         stats::setNames(as.list(iem_vars), rep("vars", length(iem_vars))),
         list(sts = fmt_iem_time(start_utc), ets = fmt_iem_time(end_utc),
              sample = "1min", what = "download", tz = "UTC",
              delim = "comma"))
  req <- httr2::request(getOption("nflweatheR.iem_url", iem_url))
  req <- httr2::req_url_query(req, !!!q)
  req <- httr2::req_user_agent(req, iem_user_agent())
  req <- httr2::req_timeout(req, 120)
  # at most one request per second to IEM
  req <- httr2::req_throttle(req, capacity = 1, fill_time_s = 1,
                             realm = "mesonet.agron.iastate.edu")
  req <- httr2::req_retry(
    req, max_tries = 4, retry_on_failure = TRUE,
    is_transient = function(resp)
      httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
    backoff = function(i) 2^i
  )
  req
}

# Empty result with the parsed column types.
iem_empty <- function() {
  tibble::tibble(
    station = character(), obs_time_utc = as.POSIXct(character(), tz = "UTC"),
    vis1_coeff = numeric(), vis1_nd = character(), drct = numeric(),
    sknt = numeric(), gust_drct = numeric(), gust_sknt = numeric(),
    ptype = character(), precip = numeric(), pres1 = numeric(),
    pres2 = numeric(), pres3 = numeric(), tmpf = numeric(), dwpf = numeric()
  )
}

# Parse the CSV body of an asos1min.py download. If the body is not the
# expected CSV, returns an empty list with attribute "error".
parse_iem_csv <- function(text, icao) {
  first <- sub("\r?\n.*$", "", substr(text, 1, 500))
  if (!startsWith(first, "station,")) {
    msg <- trimws(substr(first, 1, 200))
    if (!nzchar(msg)) msg <- "empty response"
    return(structure(list(), error = msg))
  }
  df <- utils::read.csv(text = text, na.strings = c("M", ""),
                        check.names = FALSE, stringsAsFactors = FALSE,
                        colClasses = "character")
  out <- iem_empty()
  if (!nrow(df)) return(out)
  num <- function(v) if (is.null(df[[v]])) NA_real_ else
    suppressWarnings(as.numeric(df[[v]]))
  chr <- function(v) if (is.null(df[[v]])) NA_character_ else trimws(df[[v]])
  tibble::tibble(
    station = icao,
    obs_time_utc = as.POSIXct(df[["valid(UTC)"]], format = "%Y-%m-%d %H:%M",
                              tz = "UTC"),
    vis1_coeff = num("vis1_coeff"), vis1_nd = chr("vis1_nd"),
    drct = num("drct"), sknt = num("sknt"), gust_drct = num("gust_drct"),
    gust_sknt = num("gust_sknt"), ptype = chr("ptype"),
    precip = num("precip"), pres1 = num("pres1"), pres2 = num("pres2"),
    pres3 = num("pres3"), tmpf = num("tmpf"), dwpf = num("dwpf")
  )
}

#' Fetch one station's 1-minute observations for a time window
#'
#' @param icao ICAO station id (e.g. `"KGRB"`).
#' @param start_utc,end_utc Window as POSIXct; `end_utc` is exclusive.
#' @param cache Use the on-disk cache.
#' @return A tibble (possibly with zero rows), or `NULL` after a request or
#'   parse error (a cli warning says why).
#' @noRd
iem_fetch <- function(icao, start_utc, end_utc, cache = TRUE) {
  start_utc <- as.POSIXct(start_utc, tz = "UTC")
  end_utc <- as.POSIXct(end_utc, tz = "UTC")
  key <- cache_key(icao, start_utc, end_utc)
  if (cache) {
    hit <- cache_read(key)
    if (!is.null(hit)) return(hit)
  }
  resp <- tryCatch(
    httr2::req_perform(iem_request(icao, start_utc, end_utc)),
    error = function(e) e
  )
  window <- paste(fmt_iem_time(start_utc), "to", fmt_iem_time(end_utc))
  if (inherits(resp, "error")) {
    cli::cli_warn(c(
      "IEM request failed for {.val {icao}} ({window}); weather set to NA.",
      "x" = conditionMessage(resp)
    ))
    return(NULL)
  }
  out <- parse_iem_csv(httr2::resp_body_string(resp), icao)
  if (!is.null(attr(out, "error"))) {
    cli::cli_warn(c(
      "IEM returned an error for {.val {icao}} ({window}); weather set to NA.",
      "x" = attr(out, "error")
    ))
    return(NULL)
  }
  if (cache && cacheable(end_utc, nrow(out))) cache_write(key, out)
  out
}
