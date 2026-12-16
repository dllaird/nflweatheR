# Precipitation semantics check (spec milestone 5).
#
# Question: is the 1-minute `precip` value the amount that fell in that
# minute (NCEI 2022 page-2 documentation), or a 15-minute accumulation
# (td6406.txt)?
#
# Method: for each station-month below, sum the 1-minute `precip` between
# consecutive routine METARs and compare with the METAR one-hour
# accumulation `p01i` (both from IEM). If `precip` is a per-minute amount,
# the sums match p01i; if it were a running 15-minute total, they would be
# about 15 times larger.
#
# Output: data-raw/cache/precip_check_hours.csv and the summary printed at
# the end (copied into inst/validation/precip_check.md).
# Rerun: Rscript data-raw/checks/precip_check.R

library(httr2)
ua <- "nflweatheR-data-raw/0.0.1 (R package build script)"
dir <- file.path("data-raw", "cache", "precip_check")
dir.create(dir, showWarnings = FALSE, recursive = TRUE)

stations <- c("PIT", "BUF", "GRB", "PHL", "BNA", "TPA", "SEA")
months <- c("2003-11", "2005-01", "2008-10", "2013-11", "2018-10", "2023-11")

get <- function(url, query, file) {
  f <- file.path(dir, file)
  if (!file.exists(f)) {
    Sys.sleep(1)
    req <- request(url) |> req_url_query(!!!query) |> req_user_agent(ua) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE, backoff = function(i) 5 * i) |> req_timeout(300)
    writeLines(resp_body_string(req_perform(req)), f)
  }
  read.csv(f, stringsAsFactors = FALSE, check.names = FALSE,
           na.strings = c("M", ""), colClasses = "character")
}

rows <- list()
for (st in stations) for (m in months) {
  s <- as.POSIXct(paste0(m, "-01 00:00"), tz = "UTC")
  e <- seq(s, by = "1 month", length.out = 2)[2]
  iso <- function(x) format(x, "%Y-%m-%dT%H:%MZ", tz = "UTC")
  metar <- get("https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py",
               list(station = st, data = "p01i", sts = iso(s), ets = iso(e),
                    tz = "Etc/UTC", format = "onlycomma", latlon = "no",
                    missing = "M", trace = "T", report_type = "3"),
               sprintf("metar_%s_%s.csv", st, m))
  one <- get("https://mesonet.agron.iastate.edu/cgi-bin/request/asos1min.py",
             list(station = st, vars = "precip", vars = "ptype",
                  sts = iso(s), ets = iso(e), sample = "1min",
                  what = "download", tz = "UTC", delim = "comma"),
             sprintf("onemin_%s_%s.csv", st, m))
  if (!nrow(one) || !nrow(metar)) next
  mt <- as.POSIXct(metar$valid, format = "%Y-%m-%d %H:%M", tz = "UTC")
  p01 <- ifelse(metar$p01i == "T", 0.001, suppressWarnings(
    as.numeric(metar$p01i)))
  ot <- as.numeric(as.POSIXct(one[["valid(UTC)"]], format = "%Y-%m-%d %H:%M",
                              tz = "UTC"))
  op <- suppressWarnings(as.numeric(one$precip))
  o <- order(mt)
  mt <- mt[o]
  p01 <- p01[o]
  for (i in seq_along(mt)[-1]) {
    gap <- as.numeric(mt[i] - mt[i - 1], units = "mins")
    if (gap < 50 || gap > 70 || is.na(p01[i])) next
    k <- ot > as.numeric(mt[i - 1]) & ot <= as.numeric(mt[i])
    rows[[length(rows) + 1]] <- data.frame(
      station = st, month = m, metar_time = format(mt[i]),
      p01i = p01[i], minutes = sum(k), minutes_ok = sum(k & !is.na(op)),
      sum_1min = sum(op[k], na.rm = TRUE),
      max_1min = if (any(k & !is.na(op))) max(op[k], na.rm = TRUE) else NA,
      ptype_wet = sum(k & grepl("^[RSP][-+]?$", one$ptype)))
  }
}
h <- do.call(rbind, rows)
write.csv(h, file.path("data-raw", "cache", "precip_check_hours.csv"),
          row.names = FALSE)

full <- h[h$minutes_ok >= 55, ]
wet <- full[full$p01i >= 0.02, ]
cat("hours with complete 1-min data:", nrow(full), "\n")
cat("wet hours (p01i >= 0.02):", nrow(wet), "\n\n")
summ <- do.call(rbind, lapply(split(wet, substr(wet$month, 1, 4)), function(w)
  data.frame(year = substr(w$month[1], 1, 4), wet_hours = nrow(w),
             median_ratio = round(median(w$sum_1min / w$p01i), 2),
             p10 = round(quantile(w$sum_1min / w$p01i, 0.1), 2),
             p90 = round(quantile(w$sum_1min / w$p01i, 0.9), 2),
             zero_1min = sum(w$sum_1min == 0),
             cor = round(cor(w$sum_1min, w$p01i), 3))))
print(summ, row.names = FALSE)
cat("\nby station (all years):\n")
print(do.call(rbind, lapply(split(wet, wet$station), function(w)
  data.frame(station = w$station[1], wet_hours = nrow(w),
             median_ratio = round(median(w$sum_1min / w$p01i), 2),
             zero_1min = sum(w$sum_1min == 0)))), row.names = FALSE)
dry <- full[full$p01i == 0, ]
cat("\ndry hours (p01i = 0):", nrow(dry), "; with 1-min sum > 0:",
    sum(dry$sum_1min > 0), "; max sum:", max(dry$sum_1min), "\n")
cat("max single-minute value in wet hours:", max(wet$max_1min, na.rm = TRUE),
    "\n")
zero_wet <- wet[wet$sum_1min == 0, ]
cat("\nwet hours with zero 1-min precip, by station-month:\n")
print(table(paste(zero_wet$station, zero_wet$month)))
