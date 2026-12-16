# Time alignment: snap times from nflverse `time_of_day`

Data: nflverse play-by-play releases for 1999-2026 (2026 through week 15),
plus the nflverse schedule (`games.csv`). Script:
`data-raw/04_time_alignment.R`. Code: `R/time.R`.

## What `time_of_day` is

The spec assumed `time_of_day` is the UTC time of the snap. The data show
that this holds only from 2005 on:

| Seasons | Format | Clock | Evidence |
|---|---|---|---|
| 1999-2000 | empty for every play | none | |
| 2001-2002 | `HH:MM:SS` | **stadium local time** | First snap within 15 min of the scheduled kickoff: 89-91% when read as local time, 48% when read as US Eastern, 0% when read as UTC |
| 2003-2004 | `2003-09-07T13:06:08Z` | **stadium local time, despite the `Z`** | Read as local: 90%. Read as UTC: 0% (median 297 min before kickoff) |
| 2005 on | `2005-09-11T20:18:49Z` | UTC | Read as UTC: 90% (2005), 98-100% (2006 on). The misfits are schedule errors (below) |

* It is the time of the snap. On the opening kickoff it equals the actual
  kickoff time in `start_time` (US Eastern, `"9/10/23, 13:02:43"`).
  `end_clock_time` is the end of the play.
* `start_time` in 2003-2004 is the local clock minus 4 h (the local time
  was taken as UTC and converted to Eastern). In 2001-2002 it is the
  scheduled kickoff.
* Coverage of plays with a `time_of_day`: 80% (2001), 88% (2002),
  94-97% (2003-2014), 98-100% (2015 on).

## Problems found and how they are handled

1. **Single corrupt plays.** In 2003-2016 especially, single plays are hours
   off their neighbours, often by exactly 20 h. Two checks catch them. First,
   a play is dropped if the first snap it implies (its time minus the
   game-clock model below) is more than 50 min from the game's median. Then
   a play is dropped if it is more than 15 min from the running median of 9
   plays.
2. **Whole games shifted by whole hours** (1-3 h, 0-8 games per season). The
   earliest clean play is compared with the scheduled kickoff. If the
   difference is h hours and the remainder is between -20 and +60 min, the
   game is shifted by -h hours. Status: `shifted_<h>h`. These times are
   marked `wx_time_estimated = TRUE`.
3. **Schedule AM/PM errors.** The nflverse schedule lists 2001-2005 Monday,
   Thursday and Saturday night games at 09:00 ET (the plays show 21:00).
   2017-2018 London games are listed at 21:30 ET (the plays show 09:30). In
   these games the play times are kept (status `schedule_off_12h`), and the
   bundled kickoff table is corrected. The 17 night games in 2000 listed at
   09:00 have no play times to check. They were moved to 21:00 ET because
   every checkable 09:00 game in 2001-2005 had the same error (78 of 78 with
   play times).
4. **Conflicts.** If plays and schedule disagree in any other way, the snap
   time is `NA` and the game gets no weather. After the rules above this is
   one game: `2003_07_KC_OAK`.
5. **Local midnight** (2001-2002 `HH:MM:SS`): a time more than 12 h before
   the game's median time is moved to the next day.

## Filling missing snap times

* **Between plays with times:** linear interpolation on `play_id`. Test on
  2023: 20% of the known times were hidden at random. The median error was
  0.18 min (p90 1.55, p99 3.97). With blocks of 10 consecutive plays hidden,
  the median error was 0.75 min (p90 1.87).
* **Before the first or after the last play with a time,** and for games with
  no times at all: a game-clock model. Real time per game-clock minute is
  2.786 min, plus 17.8 min for halftime and 16.1 min before overtime. It was
  fitted to 2008-2025 plays with times. Median error 4.4 min, p90 about
  12 min.
* **Games with no times** (all of 2000, nine 2001 games): bundled scheduled
  kickoff + 2.6 min (the median delay from scheduled to actual kickoff,
  2005-2026) + the clock model. Status: `estimated_from_kickoff`.
* **1999 season games played in January 2000:** the schedule has no
  kickoff times for 1999 and the plays have none, so they get `NA`.

Every estimated time is marked `wx_time_estimated = TRUE`.

## Result

Share of plays (excluding non-plays) whose snap time is read directly:

| Season | Direct |
|---|---|
| 2000 | 0% (all from kickoff + clock model) |
| 2001 | 79.3% |
| 2002 | 87.5% |
| 2003-2005 | 94.0-94.3% |
| 2006-2014 | 94.1-97.5% |
| 2015-2019 | 97.9-99.0% |
| 2020-2026 | 99.6-100% |

The rest are estimated. Per-season counts of game statuses are in
`data-raw/cache/time_status_by_season.csv`; the table builds from the script.

## Matching minute

The snap is matched to the ASOS observation for the snap's UTC minute,
truncated (17:02:43 → 17:02). The `wx_time_offset_min` column records any
offset used when that minute is missing.
