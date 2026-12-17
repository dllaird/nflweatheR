# Calibration of the quality-control checks in R/qc.R.
#
# Runs every cached IEM window from the 2016-2025 build through qc_raw()
# and reports, for each check, how often it fires and the gap between
# real weather and sensor faults that its threshold sits in. Writes the
# flagged minutes with their neighbours for manual review.
#
# Needs data-raw/cache/iem (filled by inst/validation/validate.R). No
# network. Output: data-raw/cache/qc_calibration.txt and
# data-raw/cache/qc_flagged_minutes.csv; the summary is copied into
# inst/validation/qc_check.md.
# Rerun: Rscript data-raw/checks/qc_calibration.R

pkgload::load_all(".", quiet = TRUE)
files <- list.files(file.path("data-raw", "cache", "iem"), "\\.rds$",
                    full.names = TRUE)
out_txt <- file.path("data-raw", "cache", "qc_calibration.txt")
sink(out_txt)

rows <- list()
for (f in files) {
  obs <- readRDS(f)
  if (!nrow(obs)) next
  t <- as.numeric(obs$obs_time_utc)
  mins <- seq(min(t), max(t), by = 60)
  i <- match(mins, t)
  raw <- lapply(stats::setNames(nm = iem_vars), function(v) obs[[v]][i])
  q <- qc_raw(raw)
  n <- length(mins)
  gmax <- suppressWarnings(pmax(raw$gust_sknt, c(NA, raw$gust_sknt[-n]),
                                na.rm = TRUE))
  # spike size: the smaller same-direction departure from the neighbours
  spike_size <- function(v) {
    nb <- function(dir) {
      o <- rep(NA_real_, n)
      for (k in 1:3) {
        j <- seq_len(n) + dir * k
        ok <- j >= 1 & j <= n & is.na(o)
        o[ok] <- v[j[ok]]
      }
      o
    }
    a <- v - nb(-1)
    b <- v - nb(1)
    ifelse(!is.na(a) & !is.na(b) & sign(a) == sign(b),
           pmin(abs(a), abs(b)), 0)
  }
  rows[[f]] <- data.frame(
    window = sub("\\.rds$", "", basename(f)), t = mins, has = !is.na(i),
    sknt = raw$sknt, gust = raw$gust_sknt, wind_excess = raw$sknt - gmax,
    tmpf = raw$tmpf, dwpf = raw$dwpf, ptype = raw$ptype,
    temp_spike_size = spike_size(raw$tmpf),
    dew_spike_size = spike_size(raw$dwpf),
    wet_bulb = wet_bulb_f(raw$tmpf, raw$dwpf), flags = q$flags,
    stringsAsFactors = FALSE)
}
d <- do.call(rbind, rows)
d <- d[d$has, ]
cat("Windows:", length(rows), " station-minutes:", nrow(d), "\n\n")

tab <- function(x, br) print(table(cut(x, br)))
cat("== Wind: 2-min average minus peak gust of this and the previous minute (kt)\n")
tab(d$wind_excess, c(-Inf, 0, 1, 2, 3, 5, 10, 20, Inf))
cat("\n== Temperature: one-minute spike size (F)\n")
tab(d$temp_spike_size, c(-1, 0, 1, 2, 4, 6, 8, 10, 15, 20, Inf))
cat("\n== Dew point: one-minute spike size (F)\n")
tab(d$dew_spike_size, c(-1, 0, 1, 2, 4, 6, 8, 10, 15, 20, Inf))
snow <- grepl("^S", toupper(trimws(d$ptype)))
cat("\n== Snow minutes by wet-bulb temperature (F)\n")
tab(d$wet_bulb[snow], c(-Inf, 32, 34, 35, 36, 37.4, 39, 41, 45, 60, Inf))

spk <- function(fl) {
  x <- table(d$window[grepl(fl, d$flags, fixed = TRUE)])
  paste(sprintf("%d window(s) with %s", as.vector(table(x)), names(table(x))),
        collapse = "; ")
}
cat("\n== One-minute spikes per window (temperature):", spk("temp_spike"), "\n")
cat("== One-minute spikes per window (dew point):", spk("dewpoint_spike"), "\n")
cat("\n== Minutes flagged by each check\n")
checks <- c("wind_avg_above_gust", "temp_spike", "dewpoint_spike",
            "temp_unreliable", "dewpoint_unreliable",
            "dewpoint_above_temp", "snow_too_warm")
for (ck in checks) {
  k <- grepl(ck, d$flags, fixed = TRUE)
  st <- sort(table(sub("_.*", "", d$window[k])), decreasing = TRUE)
  cat(sprintf("%-20s %6d minutes, %4d windows; stations: %s\n", ck, sum(k),
              length(unique(d$window[k])),
              paste(sprintf("%s %d", names(st), st)[seq_len(min(8, length(st)))],
                    collapse = ", ")))
}
sink()

# Flagged temperature / dew point minutes with +-3 minutes of context, for
# manual review.
k <- which(grepl("spike", d$flags))
ctx <- vapply(k, function(i) {
  w <- max(1, i - 3):min(nrow(d), i + 3)
  w <- w[d$window[w] == d$window[i] & abs(d$t[w] - d$t[i]) <= 180]
  fld <- if (grepl("temp_spike", d$flags[i])) "tmpf" else "dwpf"
  paste(ifelse(w == i, paste0("[", d[[fld]][w], "]"), d[[fld]][w]),
        collapse = " ")
}, character(1))
utils::write.csv(
  data.frame(window = d$window[k],
             time_utc = format(as.POSIXct(d$t[k], tz = "UTC"), "%Y-%m-%d %H:%M"),
             flags = d$flags[k], context = ctx),
  file.path("data-raw", "cache", "qc_flagged_minutes.csv"), row.names = FALSE)
cat(readLines(out_txt), sep = "\n")
