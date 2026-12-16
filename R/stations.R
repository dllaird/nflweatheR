#' ASOS stations used by nflweatheR
#'
#' Metadata for every ASOS station named as a primary or backup station in
#' [nfl_stadiums], from the Iowa Environmental Mesonet (IEM) network
#' metadata (stations IEM flags as having 1-minute data).
#'
#' @param stadium_id Optional `stadium_id`. If given, returns only that
#'   venue's stations in the order they are tried (primary first), with the
#'   distance from the field in `dist_mi`.
#' @return A tibble with columns `icao`, `iem_id` (the id the IEM service
#'   takes), `name`, `state`, `lat`, `lon`, `elevation_ft` and
#'   `iem_archive_begin`; plus `stadium_id`, `role` and `dist_mi` when
#'   `stadium_id` is given.
#' @export
#' @examples
#' asos_stations()
#' asos_stations("GNB00")
asos_stations <- function(stadium_id = NULL) {
  meta <- station_meta
  if (is.null(stadium_id)) return(meta)
  s <- nflweatheR::nfl_stadiums
  s <- s[s$stadium_id == stadium_id, ]
  if (!nrow(s)) {
    cli::cli_abort("{.val {stadium_id}} is not in {.code nfl_stadiums}.")
  }
  s <- s[nrow(s), ] # current era for ids with several buildings
  st <- stadium_station_list(s)
  out <- meta[match(st$icao, meta$icao), ]
  out$icao <- st$icao
  tibble::add_column(out, stadium_id = s$stadium_id, role = st$role,
                     dist_mi = st$dist_mi, .before = 1)
}

# Stations for one nfl_stadiums row, in the order they are tried.
stadium_station_list <- function(s) {
  if (is.na(s$primary_station)) {
    return(tibble::tibble(icao = character(), role = character(),
                          dist_mi = numeric()))
  }
  b <- if (is.na(s$backup_stations)) character() else
    strsplit(s$backup_stations, ",")[[1]]
  bd <- if (is.na(s$backup_dist_mi)) numeric() else
    as.numeric(strsplit(s$backup_dist_mi, ",")[[1]])
  tibble::tibble(
    icao = c(s$primary_station, b),
    role = c("primary", rep("backup", length(b))),
    dist_mi = c(s$primary_dist_mi, bd)
  )
}
