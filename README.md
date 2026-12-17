# nflweatheR

Weather at the moment of each NFL snap.

nflverse play-by-play data has, at best, one temperature and one wind
reading per game. `nflweatheR` adds the weather observed in the **minute of
each snap**, taken from the nearest suitable airport weather station
(NOAA's 1-minute ASOS records, served by the
[Iowa Environmental Mesonet](https://mesonet.agron.iastate.edu/)).

## Installation

```r
# install.packages("remotes")
remotes::install_local("path/to/nflweatheR")
```

## Usage

```r
library(nflweatheR)

pbp <- nflreadr::load_pbp(2023)
pbp <- add_weather(pbp)
```

Your data keeps all its rows, its row order and its columns. New columns
are added at the end:

- **Weather:** `temp_f`, `dewpoint_f`, `rel_humidity_pct`, `wind_chill_f`,
  `wind_speed_mph`, `wind_dir_deg`, `wind_gust_mph`, `wind_gust_dir_deg`,
  `precip_type`, `precip_in`, `visibility_mi`, `pressure_inhg`
- **Venue and station:** `stadium_orientation_deg`, `wx_station`,
  `wx_station_dist_mi`
- **Bookkeeping:** `wx_obs_time_utc`, `wx_time_offset_min`, `wx_source`,
  `wx_exposed`, `wx_time_estimated`, `wx_qc`

`add_weather(pbp, extra = TRUE)` also adds rainfall over the previous 15
and 60 minutes, and the wind relative to the field.

For a minute-by-minute weather series covering a whole game:

```r
sched <- nflreadr::load_schedules(2023)
get_game_weather(sched[sched$game_id == "2023_15_DEN_DET", ])
```

## Quality control

Airport sensors sometimes fail: an anemometer reading 120 mph while its
gusts read 7 mph, a thermometer reading 3 F for one minute in the middle
of a 63 F afternoon, or "snow" at 85 F. By default (`qc = TRUE`) these
values are removed before matching, and the field falls back to the
nearest good minute within `max_offset_min`. If a station fails for most
of a game, the game moves to the venue's backup station.

Each check tests a physical limit. Real fast changes, such as a front
dropping the temperature 20 F in a few minutes, a rain-cooled dip or a
wind dying off, are never removed.

| `wx_qc` value | Removed when | Removes |
|---|---|---|
| `wind_avg_above_gust` | The 2-minute average wind is more than 3 kt above the peak gust of the two minutes it averages | All wind fields of that minute |
| `temp_spike`, `dewpoint_spike` | One reading is more than 10 F away from both neighbouring readings, in the same direction | That reading |
| `temp_unreliable`, `dewpoint_unreliable` | 10 or more such spikes occur in one game's window (a failing sensor) | The field for the whole game window |
| `dewpoint_above_temp` | The dew point is more than 1 F above the temperature | Both values |
| `snow_too_warm` | Snow is reported at a wet-bulb temperature above 37.4 F (3 C) | The snow type becomes `"unknown"` |

`wx_qc` lists the checks that failed at the snap minute, separated by `;`
(`"none"` if all passed). It is `NA` where no observation exists. To get
the data exactly as the source serves it:

```r
add_weather(pbp, qc = FALSE)
```

The thresholds were calibrated on 932,602 station-minutes from 2016-2025.
The evidence for each, including what is deliberately kept, is in
`inst/validation/qc_check.md`.

## What is covered

- US stadiums open to the weather, including retractable roofs, for games
  from 2000 on.
- Domes, international games and games before 2000 keep their rows with
  `NA` weather.
- Under a closed roof, `wx_exposed` is `FALSE`. Use `indoor = "na"` to blank
  the weather for those plays instead.

The stadiums, their field orientations and their weather stations are in the
bundled `nfl_stadiums` table. The stations themselves are listed by
`asos_stations()`.

## Good to know

- **Snap times** come from nflverse's `time_of_day`, which is only reliably
  UTC from 2005. Earlier seasons and bad timestamps are corrected, and
  missing times are estimated. Estimated times are flagged in
  `wx_time_estimated`.
- **Downloads** are cached on disk (`nflweather_cache_dir()`; clear them with
  `nflweather_cache_clear()`). The first run of a season takes about 5
  minutes. Data appears about a day after a game.
- **Known caveats** are listed in `inst/TODO_verify.md`. How the data was
  checked is in `inst/validation/`.

## Data sources

- NOAA NCEI, ASOS 1-minute data (DSI-6405, DSI-6406)
- Iowa Environmental Mesonet, Iowa State University
- OpenStreetMap contributors (field geometry)
- nflverse (schedules and play-by-play)

See `citation("nflweatheR")`.

## License

MIT
