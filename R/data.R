#' NFL venues with field geometry and ASOS station assignments
#'
#' One row per venue era for every US `stadium_id` in nflverse play-by-play
#' with games on or after 2000-01-01 whose field is open to the weather
#' (outdoors, retractable roof, or SoFi's open-sided canopy). International
#' venues and permanently enclosed domes are out of scope: [add_weather()]
#' returns `NA` weather for their games. A `stadium_id` that
#' covers two different buildings (`BUF00`: the 1973 stadium through 2025
#' and the new Highmark Stadium from 2026) has one row per building. Built by
#' the scripts in `data-raw/`.
#'
#' @format A tibble with one row per venue era:
#' \describe{
#'   \item{stadium_id}{nflverse stadium id.}
#'   \item{stadium_name}{Most recent name in the nflverse schedule.}
#'   \item{stadium_names}{All names seen in the schedule, newest first.}
#'   \item{teams}{Home teams (nflverse abbreviations) with regular home games
#'     there.}
#'   \item{lat, lon}{Center of the playing field (minimum-area rectangle of
#'     the OSM pitch polygon). Where no pitch was available, the Wikipedia
#'     article coordinates (building level); see `coord_source`.}
#'   \item{coord_source}{`osm:way/<id>` (with `@date` for historical data) or
#'     `wikipedia:<article>`.}
#'   \item{elevation_ft}{Ground elevation at `lat`/`lon` from the Copernicus
#'     GLO-90 DEM (via the Open-Meteo elevation API).}
#'   \item{roof_type}{`outdoors`, `retractable` or `canopy`.}
#'   \item{orientation_deg}{Compass bearing of the field's long axis, in
#'     \[0, 180), clockwise from true north. `NA` if it could not be derived
#'     from OSM.}
#'   \item{orientation_source}{OSM element the orientation was computed from.}
#'   \item{first_season, last_season}{NFL seasons with in-scope games (on or
#'     after 2000-01-01) at the venue.}
#'   \item{country}{ISO 3166-1 alpha-2 code.}
#'   \item{tz}{IANA time zone of the venue (used for 2001-2004 play times,
#'     which are the stadium's local clock).}
#'   \item{primary_station}{ICAO id of the ASOS station used first. `NA`
#'     when no station has 1-minute data.}
#'   \item{primary_dist_mi}{Great-circle distance to the primary station.}
#'   \item{primary_coverage}{Share of the venue's game months for which NCEI
#'     holds the station's 1-minute files.}
#'   \item{backup_stations, backup_dist_mi}{Comma-separated backup stations
#'     within 40 mi, nearest first, with their distances.}
#'   \item{review_flag}{Why the station pick needs a human look: station
#'     > 15 mi, or venue near water/coastline.}
#'   \item{notes}{Free-text notes.}
#' }
#' @source OpenStreetMap contributors (ODbL), via the Overpass API and the
#'   OSM API; Wikipedia; Iowa Environmental Mesonet station metadata;
#'   NOAA/NCEI 1-minute ASOS file inventory; nflverse schedules; Copernicus
#'   GLO-90 DEM. See `data-raw/` and `inst/TODO_verify.md`.
#' @examples
#' head(nfl_stadiums[, c("stadium_id", "stadium_name", "primary_station")])
"nfl_stadiums"

#' Corrected venues for games misattributed in nflverse
#'
#' In nflverse schedules and play-by-play, several international games carry
#' the designated home team's US `stadium_id` (and its `roof`). `add_weather()`
#' applies these corrections before matching, so those games get `NA` weather
#' instead of the US stadium's. `DUB00` and `BER00` are ids created by
#' nflweatheR, not nflverse ids.
#'
#' @format A tibble with columns `game_id`, `stadium_id` (corrected), `roof`
#'   (corrected; `NA` if unknown), `nflverse_stadium_id`, `nflverse_roof`,
#'   `venue` and `source`.
#' @source <https://en.wikipedia.org/wiki/NFL_International_Series> and the
#'   `stadium` column of nflverse play-by-play.
#' @examples
#' game_venue_overrides[, c("game_id", "stadium_id", "nflverse_stadium_id")]
"game_venue_overrides"
