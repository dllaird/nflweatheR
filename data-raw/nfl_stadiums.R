# Build the bundled datasets `nfl_stadiums` and `game_venue_overrides`.
#
# Run from the package root, in order:
#   Rscript data-raw/01_ncei_inventory.R     # NCEI 1-minute station-month inventory
#   Rscript data-raw/02_venue_geometry.R     # field center, orientation, elevation
#   Rscript data-raw/03_station_selection.R  # primary / backup ASOS stations
#   Rscript data-raw/nfl_stadiums.R          # this file: assemble and save
#
# Every value comes from one of those scripts or from the hand-curated
# data-raw/venue_seeds.csv (stadium_id, Wikipedia title, roof type, notes).
# Unverified values are NA and listed in inst/TODO_verify.md.

cache_dir <- file.path("data-raw", "cache")
# IANA time zone by state, for the venues in scope (needed for 2001-2004
# play times, which are the stadium's local clock).
state_tz <- c(
  GA = "America/New_York", MD = "America/New_York", MA = "America/New_York",
  NY = "America/New_York", NC = "America/New_York", OH = "America/New_York",
  MI = "America/Detroit", FL = "America/New_York", PA = "America/New_York",
  NJ = "America/New_York", IN = "America/Indiana/Indianapolis",
  IL = "America/Chicago", WI = "America/Chicago", TX = "America/Chicago",
  MN = "America/Chicago", MO = "America/Chicago", LA = "America/Chicago",
  TN = "America/Chicago", CO = "America/Denver", AZ = "America/Phoenix",
  CA = "America/Los_Angeles", WA = "America/Los_Angeles",
  NV = "America/Los_Angeles")
seeds <- read.csv("data-raw/venue_seeds.csv", fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE, na.strings = "")
geo <- read.csv(file.path(cache_dir, "venue_geometry.csv"),
                fileEncoding = "UTF-8", stringsAsFactors = FALSE)
picks <- read.csv(file.path(cache_dir, "station_picks.csv"),
                  fileEncoding = "UTF-8", stringsAsFactors = FALSE)
games <- read.csv(file.path(cache_dir, "games.csv"), stringsAsFactors = FALSE)
ovr <- read.csv("data-raw/game_venue_overrides.csv", fileEncoding = "UTF-8",
                stringsAsFactors = FALSE, na.strings = "")

games <- games[as.Date(games$gameday) >= as.Date("2000-01-01"), ]
i <- match(ovr$game_id, games$game_id)
games$stadium_id[i] <- ovr$stadium_id
games$stadium[i] <- ovr$venue

# names and home teams seen in the schedule for each venue era
era_info <- function(s) {
  g <- games[games$stadium_id == s$stadium_id, ]
  if (!is.na(s$season_from)) g <- g[g$season >= s$season_from, ]
  if (!is.na(s$season_to)) g <- g[g$season <= s$season_to, ]
  g <- g[order(g$season), ]
  reg <- g[g$location == "Home", ]
  data.frame(
    venue_key = s$venue_key,
    stadium_names = paste(unique(rev(g$stadium)), collapse = "; "),
    teams = paste(sort(unique(reg$home_team)), collapse = ","),
    stringsAsFactors = FALSE
  )
}
info <- do.call(rbind, lapply(seq_len(nrow(seeds)), function(k)
  era_info(seeds[k, ])))

st <- Reduce(function(a, b) merge(a, b, by = "venue_key", all.x = TRUE),
             list(seeds, info, geo, picks))

nfl_stadiums <- tibble::tibble(
  stadium_id = st$stadium_id,
  stadium_name = vapply(strsplit(st$stadium_names, "; "), `[`, "", 1),
  stadium_names = st$stadium_names,
  teams = ifelse(st$teams == "", NA, st$teams),
  lat = st$lat,
  lon = st$lon,
  coord_source = st$coord_source,
  elevation_ft = st$elevation_ft,
  roof_type = st$roof_type,
  orientation_deg = st$orientation_deg,
  orientation_source = st$orientation_source,
  first_season = as.integer(st$first_season),
  last_season = as.integer(st$last_season),
  country = st$country,
  tz = unname(state_tz[st$state]),
  primary_station = st$primary_station,
  primary_dist_mi = st$primary_dist_mi,
  primary_coverage = st$primary_coverage,
  backup_stations = st$backup_stations,
  backup_dist_mi = st$backup_dist_mi,
  review_flag = trimws(paste0(
    ifelse(!is.na(st$primary_dist_mi) & st$primary_dist_mi > 15,
           "station > 15 mi. ", ""),
    ifelse(!is.na(st$water_review), paste0("water/coast: ", st$water_review),
           ""))),
  notes = st$notes
)
nfl_stadiums$review_flag[nfl_stadiums$review_flag == ""] <- NA

# Package scope (user decision 2026-12-15): US venues only, no permanently
# enclosed domes, no games before 2000-01-01. Retractable roofs and SoFi's
# open-sided canopy stay; add_weather() handles closed roofs per game.
nfl_stadiums <- nfl_stadiums[nfl_stadiums$country == "US" &
                               nfl_stadiums$roof_type != "dome" &
                               !is.na(nfl_stadiums$first_season), ]
nfl_stadiums <- nfl_stadiums[order(nfl_stadiums$stadium_id,
                                   nfl_stadiums$first_season), ]

game_venue_overrides <- tibble::as_tibble(ovr)

save(nfl_stadiums, file = "data/nfl_stadiums.rda", compress = "xz",
     version = 2)
save(game_venue_overrides, file = "data/game_venue_overrides.rda",
     compress = "xz", version = 2)
# Internal station metadata for asos_stations(): stations used by in-scope
# venues only.
meta <- read.csv(file.path(cache_dir, "asos_station_meta.csv"),
                 fileEncoding = "UTF-8", stringsAsFactors = FALSE)
used <- unique(na.omit(c(nfl_stadiums$primary_station, unlist(strsplit(
  na.omit(nfl_stadiums$backup_stations), ",")))))
station_meta <- tibble::as_tibble(meta[meta$icao %in% used, ])
station_meta$name <- iconv(station_meta$name, "UTF-8", "ASCII//TRANSLIT")
# Internal kickoff reference (data-raw/04_time_alignment.R).
game_kickoffs <- read.csv(file.path(cache_dir, "game_kickoffs.csv"),
                          stringsAsFactors = FALSE)
game_kickoffs$kickoff_utc <- as.POSIXct(game_kickoffs$kickoff_utc,
                                        tz = "UTC")
game_kickoffs <- tibble::as_tibble(game_kickoffs)
save(station_meta, game_kickoffs, file = "R/sysdata.rda", compress = "xz",
     version = 2)

write.csv(nfl_stadiums, file.path("inst", "extdata", "nfl_stadiums.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
message("saved ", nrow(nfl_stadiums), " stadium rows")
