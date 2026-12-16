# Investigate nflverse play-by-play `time_of_day`: format, time zone and
# coverage by season, and how well a clock-based estimate reproduces it.
#
# Downloads play_by_play_{season}.rds from the nflverse-data releases into
# data-raw/cache/pbp/ (nflreadr is not required) and writes
#   data-raw/cache/time_alignment_games.csv   one row per game
#   data-raw/cache/time_alignment_formats.csv format counts per season
# The findings are written up by hand in inst/validation/time_alignment.md.
#
# Rerun: Rscript data-raw/04_time_alignment.R

pbp_dir <- file.path("data-raw", "cache", "pbp")
dir.create(pbp_dir, showWarnings = FALSE, recursive = TRUE)
seasons <- 1999:2026

games <- read.csv(file.path("data-raw", "cache", "games.csv"),
                  stringsAsFactors = FALSE)
# nflverse schedule gametime is the scheduled kickoff in US Eastern time
games$sched_kick_utc <- as.POSIXct(
  paste(games$gameday, games$gametime), format = "%Y-%m-%d %H:%M",
  tz = "America/New_York")
attr(games$sched_kick_utc, "tzone") <- "UTC"

get_pbp <- function(season) {
  f <- file.path(pbp_dir, sprintf("play_by_play_%d.rds", season))
  if (!file.exists(f)) {
    u <- sprintf(paste0("https://github.com/nflverse/nflverse-data/releases/",
                        "download/pbp/play_by_play_%d.rds"), season)
    ok <- tryCatch({
      download.file(u, f, mode = "wb", quiet = TRUE); TRUE
    }, error = function(e) FALSE)
    Sys.sleep(1)
    if (!ok) return(NULL)
  }
  p <- readRDS(f)
  as.data.frame(p[, c("game_id", "play_id", "season", "game_date", "qtr",
                      "game_seconds_remaining", "time_of_day", "start_time",
                      "end_clock_time", "play_type", "desc")])
}

tod_format <- function(x) {
  ifelse(is.na(x), NA,
  ifelse(grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}(\\.\\d+)?Z$", x),
         "iso_utc_z",
  ifelse(grepl("^\\d{2}:\\d{2}:\\d{2}$", x), "hh:mm:ss", "other")))
}

parse_iso <- function(x) {
  as.POSIXct(sub("Z$", "", x), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
}

parse_start_time <- function(x) {
  # e.g. "9/10/23, 13:02:43" (US Eastern)
  as.POSIXct(x, format = "%m/%d/%y, %H:%M:%S", tz = "America/New_York")
}

fmt_rows <- list()
game_rows <- list()
# Part 1 is slow; set NFLW_PART1=1 to rerun it when its outputs exist.
run_part1 <- Sys.getenv("NFLW_PART1") == "1" ||
  !file.exists(file.path("data-raw", "cache", "time_alignment_games.csv"))
for (s in if (run_part1) seasons else integer()) {
  p <- get_pbp(s)
  if (is.null(p)) next
  message("season ", s, ": ", nrow(p), " rows")
  real <- !is.na(p$play_type) # excludes GAME / END QUARTER / END GAME rows
  fm <- tod_format(p$time_of_day)
  fmt_rows[[length(fmt_rows) + 1]] <- data.frame(
    season = s, n_rows = nrow(p), n_real = sum(real),
    real_with_tod = sum(real & !is.na(p$time_of_day)),
    iso_utc_z = sum(fm == "iso_utc_z", na.rm = TRUE),
    hhmmss = sum(fm == "hh:mm:ss", na.rm = TRUE),
    other = sum(fm == "other", na.rm = TRUE),
    other_example = if (any(fm == "other", na.rm = TRUE))
      p$time_of_day[which(fm == "other")[1]] else NA,
    start_time_example = p$start_time[which(!is.na(p$start_time))[1]],
    stringsAsFactors = FALSE)

  p$tod <- parse_iso(p$time_of_day)
  p$start <- parse_start_time(p$start_time)
  sp <- split(p, p$game_id)
  game_rows[[length(game_rows) + 1]] <- do.call(rbind, lapply(sp, function(g) {
    g <- g[order(g$play_id), ]
    r <- !is.na(g$play_type)
    t <- g$tod[r & !is.na(g$tod)]
    dt <- as.numeric(diff(t), units = "secs")
    gs <- g$game_seconds_remaining[r & !is.na(g$tod)]
    data.frame(
      game_id = g$game_id[1], season = s, n_real = sum(r),
      n_tod = sum(r & !is.na(g$tod)),
      first_tod_utc = if (length(t)) format(min(t), "%Y-%m-%d %H:%M:%S") else NA,
      last_tod_utc = if (length(t)) format(max(t), "%Y-%m-%d %H:%M:%S") else NA,
      start_time_utc = format(g$start[1], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      n_backwards = sum(dt < 0),
      max_gap_min = if (length(dt)) max(dt) / 60 else NA,
      # real minutes per game-clock minute, regulation only
      clock_used_min = if (length(gs)) (max(gs) - min(gs)) / 60 else NA,
      stringsAsFactors = FALSE)
  }))
  rm(p, sp)
  gc()
}
if (run_part1) {
fmts <- do.call(rbind, fmt_rows)
gm <- do.call(rbind, game_rows)
i <- match(gm$game_id, games$game_id)
gm$sched_kick_utc <- format(games$sched_kick_utc[i], "%Y-%m-%d %H:%M:%S",
                            tz = "UTC")
gm$gameday <- games$gameday[i]
gm$stadium_id <- games$stadium_id[i]
gm$roof <- games$roof[i]
write.csv(fmts, file.path("data-raw", "cache", "time_alignment_formats.csv"),
          row.names = FALSE)
write.csv(gm, file.path("data-raw", "cache", "time_alignment_games.csv"),
          row.names = FALSE)
}
message("part 1 done")

# ---------------------------------------------------------------------------
# Part 2: evaluate the package's snap-time rules (R/time.R) on every season
# and build the kickoff reference table bundled in R/sysdata.rda.
# ---------------------------------------------------------------------------
source("R/time.R")
seeds <- read.csv("data-raw/venue_seeds.csv", fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE, na.strings = "")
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
stadium_tz <- tapply(unname(state_tz[seeds$state]), seeds$stadium_id,
                     function(x) x[1])

kick <- games[as.Date(games$gameday) >= as.Date("1999-12-01"),
              c("game_id", "season", "gameday", "weekday", "gametime",
                "sched_kick_utc")]
kick$kickoff_source <- ifelse(is.na(kick$sched_kick_utc), NA,
                              "nflverse schedule gametime (US Eastern)")

status_rows <- list()
est_rows <- list()
for (s in 2000:2026) {
  f <- file.path(pbp_dir, sprintf("play_by_play_%d.rds", s))
  if (!file.exists(f)) next
  p <- as.data.frame(readRDS(f))
  p <- p[, c("game_id", "play_id", "season", "game_date", "qtr",
             "game_seconds_remaining", "quarter_seconds_remaining",
             "time_of_day", "stadium_id", "play_type")]
  tz <- unname(stadium_tz[p$stadium_id])
  ko <- kick$sched_kick_utc[match(p$game_id, kick$game_id)]
  st <- snap_times(p, tz, ko)
  p <- cbind(p, st)
  g <- p[!duplicated(p$game_id), ]
  status_rows[[length(status_rows) + 1]] <- data.frame(
    game_id = g$game_id, season = s, status = g$time_status,
    weekday = kick$weekday[match(g$game_id, kick$game_id)],
    gametime = kick$gametime[match(g$game_id, kick$game_id)],
    stringsAsFactors = FALSE)
  real <- !is.na(p$play_type)
  est_rows[[length(est_rows) + 1]] <- data.frame(
    season = s, plays = sum(real),
    read_directly = sum(real & !p$time_estimated, na.rm = TRUE),
    estimated = sum(real & p$time_estimated, na.rm = TRUE),
    no_time = sum(real & is.na(p$snap_time_utc)))
}
stat <- do.call(rbind, status_rows)
est <- do.call(rbind, est_rows)
st_tab <- as.data.frame.matrix(table(stat$season, stat$status))
st_tab <- cbind(season = rownames(st_tab), st_tab)
write.csv(st_tab, file.path("data-raw", "cache", "time_status_by_season.csv"),
          row.names = FALSE)
write.csv(est, file.path("data-raw", "cache", "time_estimated_by_season.csv"),
          row.names = FALSE)
write.csv(stat, file.path("data-raw", "cache", "time_status_games.csv"),
          row.names = FALSE)

# Schedule AM/PM errors: Monday games listed at 09:00 ET.
mon9 <- stat[stat$weekday == "Monday" & grepl("^09:", stat$gametime), ]
message("Monday 09:00 games by status:")
print(table(mon9$season, mon9$status))

# --- kickoff reference table (bundled as internal data) ---------------------
# Scheduled kickoff from the nflverse schedule, corrected for the AM/PM
# errors that play times confirm:
#   * time_status "schedule_off_12h": the plays are 12 h from the listed time
#     (2001-2005 night games listed at 09:00, 2017-2018 London games listed
#     at 21:30). Shifted by 12 h towards the plays.
#   * 2000 night games listed at 09:00 have no play times to check. Every
#     2001-2005 09:00 game with play times was 12 h off (see the Monday
#     table above), so they are moved to 21:00 ET by the same rule.
kick$kickoff_utc <- kick$sched_kick_utc
fix <- stat$game_id[stat$status == "schedule_off_12h"]
fi <- match(fix, kick$game_id)
gm_first <- read.csv(file.path("data-raw", "cache", "time_alignment_games.csv"),
                     stringsAsFactors = FALSE)
sgn <- ifelse(as.integer(substr(kick$gametime[fi], 1, 2)) < 12, 1, -1)
kick$kickoff_utc[fi] <- kick$kickoff_utc[fi] + sgn * 12 * 3600
kick$kickoff_source[fi] <- paste0(
  "nflverse schedule gametime ", ifelse(sgn > 0, "+", "-"),
  "12 h (play times show an AM/PM error)")
r2000 <- which(kick$season == 2000 & grepl("^09:", kick$gametime))
kick$kickoff_utc[r2000] <- kick$kickoff_utc[r2000] + 12 * 3600
kick$kickoff_source[r2000] <- paste(
  "nflverse schedule gametime +12 h (09:00 listing; same AM/PM error as",
  "every checkable 2001-2005 09:00 game)")
# Only games already played: schedule times of future games can still move
# (flexible scheduling), which would make the check against plays wrong.
game_kickoffs <- kick[!is.na(kick$kickoff_utc) &
                        as.Date(kick$gameday) < Sys.Date(),
                      c("game_id", "kickoff_utc", "kickoff_source")]
game_kickoffs$kickoff_utc <- format(game_kickoffs$kickoff_utc,
                                    "%Y-%m-%d %H:%M:%S", tz = "UTC")
write.csv(game_kickoffs, file.path("data-raw", "cache", "game_kickoffs.csv"),
          row.names = FALSE)
message("kickoffs: ", nrow(game_kickoffs), "; corrected ", length(fi),
        " confirmed + ", length(r2000), " (2000) AM/PM errors")
