# Choose ASOS stations for each venue era.
#
# Inputs:
#   data-raw/cache/venue_geometry.csv     (02_venue_geometry.R)
#   data-raw/cache/ncei_1min_inventory.csv (01_ncei_inventory.R)
#   data-raw/venue_seeds.csv
#   data-raw/game_venue_overrides.csv
#   nflverse schedules (games.csv), downloaded here
#   IEM ASOS network GeoJSON for every US state + DC:
#     https://mesonet.agron.iastate.edu/geojson/network/{ST}_ASOS.geojson
#
# Rule:
#   * Candidates: IEM stations with attribute HAS1MIN = 1 within 40 mi of the
#     field center.
#   * Coverage: share of the venue era's game months (from the schedule) for
#     which NCEI has BOTH the page-1 (wind/visibility) and page-2 (temperature,
#     pressure, precipitation) file for the station.
#   * primary_station: nearest candidate with coverage >= 0.50 (matching
#     falls back to backups game by game, so a near station with partial
#     coverage beats a far one with full coverage); if none
#     reaches 0.50, the candidate with the highest coverage (ties: nearest).
#   * backup_stations: every other candidate with coverage > 0 within 40 mi,
#     nearest first. add_weather() only uses those within max_station_dist_mi
#     (default 25).
#   * Scope: games on or after 2000-01-01 only. International venues and
#     permanently enclosed domes are dropped later, in nfl_stadiums.R.
#
# Output: data-raw/cache/station_picks.csv
# Rerun : Rscript data-raw/03_station_selection.R

library(httr2)
library(jsonlite)
source("R/conversions.R") # haversine_mi()

ua <- "nflweatheR-data-raw/0.0.1 (R package build script)"
cache_dir <- file.path("data-raw", "cache")
net_dir <- file.path(cache_dir, "iem_networks")
dir.create(net_dir, showWarnings = FALSE, recursive = TRUE)

seeds <- read.csv("data-raw/venue_seeds.csv", fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE, na.strings = "")
geo <- read.csv(file.path(cache_dir, "venue_geometry.csv"),
                fileEncoding = "UTF-8", stringsAsFactors = FALSE)
inv <- read.csv(file.path(cache_dir, "ncei_1min_inventory.csv"),
                stringsAsFactors = FALSE)
ovr <- read.csv("data-raw/game_venue_overrides.csv", fileEncoding = "UTF-8",
                stringsAsFactors = FALSE)

# --- schedule: game months per venue era ------------------------------------
games_f <- file.path(cache_dir, "games.csv")
if (!file.exists(games_f)) {
  download.file("https://github.com/nflverse/nfldata/raw/master/data/games.csv",
                games_f, mode = "wb", quiet = TRUE)
}
games <- read.csv(games_f, stringsAsFactors = FALSE)
games <- games[games$season >= 1999, c("game_id", "season", "gameday",
                                       "stadium_id")]
i <- match(ovr$game_id, games$game_id)
games$stadium_id[i[!is.na(i)]] <- ovr$stadium_id[!is.na(i)]
games$gameday <- as.Date(games$gameday)
games <- games[games$gameday <= Sys.Date(), ] # games already played
# Package scope (user decision 2026-12-15): nothing before 2000-01-01.
games <- games[games$gameday >= as.Date("2000-01-01"), ]

venue_games <- function(s) {
  g <- games[games$stadium_id == s$stadium_id, ]
  if (!is.na(s$season_from)) g <- g[g$season >= s$season_from, ]
  if (!is.na(s$season_to)) g <- g[g$season <= s$season_to, ]
  g
}

# --- IEM station metadata -----------------------------------------------------
states <- c(state.abb, "DC")
read_network <- function(st) {
  f <- file.path(net_dir, paste0(st, "_ASOS.geojson"))
  if (!file.exists(f)) {
    Sys.sleep(1)
    resp <- request(sprintf(
      "https://mesonet.agron.iastate.edu/geojson/network/%s_ASOS.geojson", st)) |>
      req_user_agent(ua) |>
      req_retry(max_tries = 3) |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    if (resp_status(resp) != 200) return(NULL)
    writeLines(resp_body_string(resp), f, useBytes = TRUE)
  }
  j <- fromJSON(f, simplifyVector = FALSE)
  if (!length(j$features)) return(NULL)
  do.call(rbind, lapply(j$features, function(ft) {
    p <- ft$properties
    data.frame(
      iem_id = ft$id, name = p$sname %||% NA, network = p$network,
      lon = ft$geometry$coordinates[[1]], lat = ft$geometry$coordinates[[2]],
      elevation_m = p$elevation %||% NA,
      has1min = identical(p$attributes$HAS1MIN, "1"),
      archive_begin = p$archive_begin %||% NA,
      archive_end = p$archive_end %||% NA,
      stringsAsFactors = FALSE)
  }))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
stations <- do.call(rbind, lapply(states, read_network))
stations <- stations[stations$has1min, ]
# ICAO id for CONUS stations is K + 3-letter id; NCEI files use the ICAO id.
stations$icao <- ifelse(nchar(stations$iem_id) == 3,
                        paste0("K", stations$iem_id), stations$iem_id)

# --- per venue era -------------------------------------------------------------
inv$both <- inv$pg1 & inv$pg2
inv_key <- paste(inv$station4, inv$year, inv$month)[inv$both]

picks <- lapply(seq_len(nrow(seeds)), function(k) {
  s <- seeds[k, ]
  g <- geo[geo$venue_key == s$venue_key, ]
  vg <- venue_games(s)
  base <- data.frame(
    venue_key = s$venue_key, first_season = if (nrow(vg)) min(vg$season) else NA,
    last_season = if (nrow(vg)) max(vg$season) else NA, n_games = nrow(vg),
    primary_station = NA_character_, primary_dist_mi = NA_real_,
    primary_coverage = NA_real_, backup_stations = NA_character_,
    backup_dist_mi = NA_character_, backup_coverage = NA_character_,
    n_candidates = 0L, stringsAsFactors = FALSE)
  if (s$country != "US" || is.na(g$lat) || !nrow(vg)) return(base)
  months <- unique(format(vg$gameday, "%Y %m"))
  months <- sub(" 0", " ", months)
  d <- haversine_mi(g$lat, g$lon, stations$lat, stations$lon)
  cand <- stations[d <= 40, ]
  cand$dist_mi <- d[d <= 40]
  if (!nrow(cand)) return(base)
  cand$coverage <- vapply(cand$icao, function(icao)
    mean(paste(icao, months) %in% inv_key), numeric(1))
  cand <- cand[order(cand$dist_mi), ]
  base$n_candidates <- nrow(cand)
  good <- which(cand$coverage >= 0.5)
  p <- if (length(good)) good[1] else
    if (max(cand$coverage) > 0) order(-cand$coverage, cand$dist_mi)[1] else NA
  if (is.na(p)) return(base)
  base$primary_station <- cand$icao[p]
  base$primary_dist_mi <- round(cand$dist_mi[p], 1)
  base$primary_coverage <- round(cand$coverage[p], 2)
  b <- cand[-p, ]
  b <- b[b$coverage > 0, ]
  if (nrow(b)) {
    base$backup_stations <- paste(b$icao, collapse = ",")
    base$backup_dist_mi <- paste(round(b$dist_mi, 1), collapse = ",")
    base$backup_coverage <- paste(round(b$coverage, 2), collapse = ",")
  }
  base
})
picks <- do.call(rbind, picks)

# Manual review flags: venue on or near a large body of water / coastline
# where the airport's exposure differs from the stadium's. These are
# judgement calls for a human to review, not data.
water_review <- c(
  CHI98 = "Lakefront (Lake Michigan); KMDW/KORD are inland, KCGX (Meigs) closed 2003",
  CLE00 = "Lakefront (Lake Erie); KBKL is also lakefront, KCLE is inland",
  BUF00 = "About 10 mi from Lake Erie; KBUF is north-east, inland",
  BUF00_2026 = "About 10 mi from Lake Erie; KBUF is north-east, inland",
  NYC00 = "Meadowlands wetlands; KTEB/KEWR nearby, KLGA across the Hudson",
  NYC01 = "Meadowlands wetlands; KTEB/KEWR nearby, KLGA across the Hudson",
  SFO00 = "Candlestick Point on SF Bay (notorious wind); KSFO is across the Bay shoreline",
  SFO01 = "Santa Clara, near the south end of SF Bay",
  OAK00 = "Near SF Bay; KOAK on the bay shore",
  SEA00 = "Near Elliott Bay; KBFI inland valley, KSEA on a plateau",
  SEA98 = "Near Elliott Bay (dome)",
  SEA99 = "On Lake Washington / Union Bay",
  SDG00 = "Mission Valley, inland; KSAN on San Diego Bay",
  TAM00 = "Near Tampa Bay; KTPA adjacent",
  JAX00 = "On the St. Johns River",
  BAL00 = "Near the Inner Harbor; KBWI inland, KDMH (downtown) closer",
  PHI00 = "Near the Delaware River; KPHL on the river",
  PHI99 = "Near the Delaware River; KPHL on the river",
  NOR00 = "Between the Mississippi River and Lake Pontchartrain (dome)",
  GNB00 = "Near the Fox River / Green Bay",
  CIN00 = "On the Ohio River; KCVG is across the river in Kentucky",
  CIN99 = "On the Ohio River; KCVG is across the river in Kentucky",
  PIT00 = "At the river confluence; KPIT and KAGC on the plateaus",
  PIT99 = "At the river confluence; KPIT and KAGC on the plateaus"
)
picks$water_review <- unname(water_review[picks$venue_key])
picks$flag_far <- !is.na(picks$primary_dist_mi) & picks$primary_dist_mi > 15
write.csv(picks, file.path(cache_dir, "station_picks.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("wrote ", nrow(picks), " venue picks")

# Metadata for every station named as a primary or backup.
used <- unique(na.omit(c(picks$primary_station,
                         unlist(strsplit(na.omit(picks$backup_stations), ",")))))
meta <- stations[stations$icao %in% used, ]
meta <- data.frame(
  icao = meta$icao, iem_id = meta$iem_id, name = meta$name,
  state = sub("_ASOS$", "", meta$network), lat = meta$lat, lon = meta$lon,
  elevation_ft = round(as.numeric(meta$elevation_m) / 0.3048),
  iem_archive_begin = meta$archive_begin, stringsAsFactors = FALSE)
meta <- meta[order(meta$icao), ]
write.csv(meta, file.path(cache_dir, "asos_station_meta.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
message("wrote ", nrow(meta), " station rows")
