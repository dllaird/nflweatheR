# Items to verify

Values that could not be confirmed from documentation or data are left `NA`
or flagged here. Each entry says what is uncertain, what was checked, and
what would settle it.

## Data-source questions

### 1. Units of the ASOS extinction coefficient (`vis1_coeff`) — OPEN
* NCEI DSI-6405 docs (`asos-1min-pg1_documentation.pdf`, Nov 2022; and
  `td6405.txt`) give no units. `td6405.txt` refers to the obsolete TD-3285
  documentation, which is no longer online at NCEI.
* The ASOS User's Guide (NWS, March 1998, section 4.2) describes the day
  (contrast threshold) and night (illuminance threshold) equations but gives
  no units.
* Rasmussen et al. (1999, J. Appl. Meteor. 38:1542, section 6c) give the ASOS
  constants (Koschmieder with epsilon = 0.055 by day; simplified Allard's
  law with I0 = 25 cd and C_DB = 0.084 mi^-1 at night).
* **Empirical check** (`data-raw/checks/visibility_units_check.py`): the 10-minute harmonic mean of 1-minute visibilities
  was compared with METAR visibility < 10 mi at KGRB, KBUF, KORD and KMSP on
  snowy days (106 hourly reports).
  * Read as **km^-1**: median calculated/METAR ratio is 1.10 by day and 1.30 at
    night. METAR rounds *down* to a reportable value, so a ratio slightly
    above 1 is expected.
  * Read as **mi^-1**: the ratio is about 1.6 times larger (1.57 at KGRB by day).
* Current default: `coeff_units = "per_km"`. The raw coefficient is always
  available (`extra = TRUE` gives `visibility_coeff`).
* To settle it: an NWS/FAA ASOS algorithm specification, or a larger
  comparison across stations.

### 2. Precipitation semantics (`precip`) — RESOLVED
* The documentation disagreed: the NCEI 2022 page-2 doc says "1-minute
  Precipitation Amount (Inches)", while `td6406.txt` gives a 15-minute
  accumulation period.
* Data check (`inst/validation/precip_check.md`): in 1,140 wet hours at 7
  stations from 2003 to 2023, hourly sums of the 1-minute values equal METAR
  `p01i` (median ratio 1.00, correlation >= 0.999). So the value is the
  amount in that minute, in decimal inches.
* KBUF January 2005: IEM now serves `precip = M` (missing) for the whole
  month, not the 0.00 seen in the earlier download. It becomes `NA`.

### 3. Precipitation identifier codes outside the documented set
* Documented: `NP`, `R`, `S` with `-`/`+`. Seen in IEM data: `P` (decoded as
  "precip (type unknown)"), `?0`-`?3`, `P?`, `--`, `0` (decoded as "unknown"),
  and `M` (missing).
* The `?n` codes look like field misalignment in the raw records. This has
  not been confirmed.
* Neither IEM's download page nor `td6406.txt` defines these codes. IEM's
  parser (`parse_ncei_asos1minute.py`) reads 0-based columns 31-33 of the raw
  page-2 line, strips them and keeps the **first two characters**, so a
  longer raw code would arrive truncated.
* In 2023 data, `?0`-`?3` and `P?` make up about 5% of minutes and occur
  mostly when the METAR reports no precipitation (validation report,
  section D). They are decoded as "unknown", not as precipitation.
* To settle it: read raw NCEI page-2 files for minutes with these codes.
* Snow codes at a wet-bulb temperature above 3 C (37.4 F) are recoded to
  "unknown" by the `snow_too_warm` check (`inst/validation/qc_check.md`).
  False snow codes in the 35-37.4 F band are deliberately kept. METAR
  showed no snow in the four such windows checked, but real wet snow also
  falls there.

### 14. Quality-control thresholds
The checks (`R/qc.R`, `inst/validation/qc_check.md`) only remove values
that cannot be physically real. Open points:
* Multi-minute faults are not caught. Example: KDVT 2023-12-17 swings
  86-99 F in 5-minute cycles.
* The wind check needs the gust. A faulty minute with no gust reported is
  kept.
* To revisit: a cross-station check (primary vs backup) would catch slow
  sensor drift, which no single-station rule can.

### 12. Matching minute vs averaging window
The snap is matched to the observation labelled with the snap's UTC
minute, truncated (the spec's rule). ASOS wind is a 2-minute average. If the
label is the **end** of the averaging period, which is the usual convention
but was not found stated in the DSI-6405 documentation, the observation one
minute later would cover the snap better. The difference is at most one
minute. To settle it, find the timestamp convention in an ASOS or NCEI
specification.

### 13. nflverse play times
`time_of_day` is the stadium's local clock in 2001-2004 (despite the `Z`
suffix in 2003-2004), and some games are shifted by whole hours. These are
corrected from the data (`inst/validation/time_alignment.md`). One game,
`2003_07_KC_OAK`, could not be reconciled with its schedule and gets `NA`.
The 2000 night games listed at 09:00 ET were moved to 21:00 ET, by the rule
that held for every checkable 2001-2005 game.

## Package scope (decided 2026-12-15)

`nfl_stadiums` covers US venues that are open to the weather (outdoors,
retractable roof, or SoFi's open-sided canopy) for games played on or after
2000-01-01. International venues, permanently enclosed domes and games before
2000-01-01 are out of scope: `add_weather()` keeps those rows and returns
`NA` weather for them.

## Schedule / play-by-play data issues (nflverse)

### 4. 2025 international games carry the home team's stadium_id — CORRECTED
nflverse schedules and pbp `stadium_id` / `game_stadium` / `roof` for these
games point to the designated home team's US stadium. Without a correction
they would get US weather. The bundled `game_venue_overrides` table maps them
to their real (out-of-scope) venue, so they get `NA`:
`2025_01_KC_LAC` (Sao Paulo), `2025_04_MIN_PIT` (Dublin), `2025_05_MIN_CLE`,
`2025_06_DEN_NYJ` (Tottenham), `2025_07_LA_JAX` (Wembley), `2025_10_ATL_IND`
(Berlin), `2025_11_WAS_MIA` (Madrid), and `2026_05_PHI_JAX` (Tottenham, but
stadium_id JAX00). `DUB00` and `BER00` are not nflverse IDs.

### 5. stadium_id BUF00 used for two different buildings
nflverse uses `BUF00` both for the 1973 stadium (through 2025) and for the new
Highmark Stadium (2026). They are split by season in `nfl_stadiums`.

### 6. SoFi Stadium (LAX01) roof
nflverse labels it `dome`; it has a fixed translucent canopy with open sides.
It is in scope (`roof_type = "canopy"`). Weather is attached, with
`wx_exposed = FALSE` because the field is under a roof; `indoor = "na"` blanks
it.

## Stadium table (`nfl_stadiums`)

### 8. Venues with `orientation_deg = NA`
No usable OSM `leisure=pitch` polygon:
* **Retractable roofs with no pitch mapped in OSM:** ATL97 Mercedes-Benz,
  IND00 Lucas Oil, LAX01 SoFi (canopy).
* **Demolished or rebuilt before OSM history (Sept 2012):** BOS99 Foxboro,
  DAL99 Texas Stadium, DEN99 Mile High, NYC00 Giants Stadium, PHI99 Veterans,
  PIT99 Three Rivers. Current OSM near these sites shows the replacement
  stadium, so it was deliberately not used.
* **Pitch present but not a football field:** OAK00 Oakland Coliseum (the
  mapped pitch is about square: baseball configuration).
For these, `lat`/`lon` are the Wikipedia article coordinates
(`coord_source = wikipedia:...`): building-level, good enough for station
distance but not for orientation. To settle it: map the field in OSM, or take
a bearing from aerial imagery.

### 9. OSM pitches far (> 150 m) from the venue's Wikipedia coordinates
* HOU00 NRG/Reliant (369 m) and PHO00 State Farm (282 m). State Farm has a
  roll-out grass tray; the mapped pitch may be the tray in its outdoor
  position, or a practice field. Check the OSM ways in `orientation_source`.

### 10. Orientation taken from a soccer pitch
LAX97 (Dignity Health Sports Park) and MIA00 (football-sized, 112 x 52 m, but
tagged `soccer`). This assumes the NFL field used the same long axis.

### 11. Station picks to review
* **> 15 mi:** DEN99 Mile High -> KDEN 20.2 mi; PHO00 State Farm -> KDVT
  15.2 mi (KPHX 15.7). DEN00 -> KAPA is 15.0 mi (not flagged).
* **Water / coastline** (`review_flag`): judgement made by hand from
  geography, not computed. Notable: Soldier Field is lakefront, but its
  nearest station with data is inland KMDW (8.8 mi); Cleveland uses lakefront
  KBKL (1.2 mi); Giants Stadium uses KNYC (Central Park, across the Hudson)
  because KTEB's 1-minute coverage before 2010 is under 50%.
* **No US station with 1-minute data:** CHI99 (Champaign 2002; KCMI has no
  NCEI files for 2002). Its games get `NA`.
* **Selection rule** (accepted 2026-12-15): nearest HAS1MIN station with
  >= 50% of the venue era's in-scope game months covered by NCEI page-1 and
  page-2 files; other stations within 40 mi are backups, nearest first.
