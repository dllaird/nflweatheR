# Precipitation semantics check

Script: `data-raw/checks/precip_check.R` (data from IEM; rerunnable).

## Question

The documentation disagrees about what the 1-minute `precip` value is:

* NCEI page-2 documentation (Nov 2022): "1-minute Precipitation Amount
  (Inches)".
* `td6406.txt`: "Precip amt (hundreths of inches)", with an accumulation
  period of **15 minutes**.

If `precip` were a running 15-minute total, summing it over an hour would
give about 15 times the hourly amount.

## Method

For 7 stations used by nflweatheR (KPIT, KBUF, KGRB, KPHL, KBNA, KTPA,
KSEA) and 6 months (Nov 2003, Jan 2005, Oct 2008, Nov 2013, Oct 2018,
Nov 2023):

1. The routine METARs and their one-hour precipitation `p01i` were
   downloaded from IEM `asos.py` (`report_type=3`). `T` (trace) was counted
   as 0.001 in.
2. The 1-minute `precip` was summed over the minutes after the previous
   routine METAR, up to and including the current one.
3. Only hours where 55 or more minutes had a 1-minute value are compared.

## Result

16,513 hours with complete 1-minute data; 1,140 wet hours (`p01i` >= 0.02 in).

| Year | Wet hours | Median ratio (1-min sum / p01i) | p10 | p90 | Wet hours with 1-min sum = 0 | Correlation |
|---|---|---|---|---|---|---|
| 2003 | 91 | 1.00 | 1.00 | 1.00 | 0 | 1.000 |
| 2005 | 105 | 1.00 | 1.00 | 1.00 | 0 | 1.000 |
| 2008 | 184 | 1.00 | 1.00 | 1.00 | 0 | 1.000 |
| 2013 | 289 | 1.00 | 1.00 | 1.00 | 0 | 1.000 |
| 2018 | 297 | 1.00 | 1.00 | 1.00 | 0 | 1.000 |
| 2023 | 174 | 1.00 | 1.00 | 1.00 | 0 | 0.999 |

* Dry hours (`p01i` = 0): 13,311. In 180 of them (1.4%) the 1-minute sum is
  above zero, at most 0.11 in.
* Largest single-minute value in a wet hour: 0.23 in.

## Conclusion

The 1-minute `precip` is the **amount that fell in that minute, in decimal
inches**, as the 2022 NCEI documentation says. The "15-minute accumulation"
in `td6406.txt` doesn't describe these values. So:

* `precip_in` is the precipitation in the snap minute.
* `precip_15min_in` and `precip_60min_in` (`extra = TRUE`) are sums of the
  1-minute amounts over the 15 and 60 minutes ending at the snap minute.

## Missing precipitation

KBUF January 2005 has `precip = M` (missing) for every minute; no minute
was complete, so none of its hours are compared. An earlier download had
shown `0.00` for this month while `ptype` reported rain and snow. As served
now, the value is missing and nflweatheR returns `NA`. A precipitation
amount is therefore `NA` whenever the archive has none. The precipitation
identifier (`precip_type`) is a separate sensor and may still be present.
