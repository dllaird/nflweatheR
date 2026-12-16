# Build a station-month inventory of NCEI 1-minute ASOS files.
#
# Source: NCEI directory listings
#   2000-2021: https://www.ncei.noaa.gov/pub/data/asos-onemin/640[56]-YYYY/
#              (one listing per year, files 6405[0|6]0KXXXYYYYMM.dat)
#   2022+    : https://www.ncei.noaa.gov/data/automated-surface-observing-
#              system-one-minute-pg[12]/access/YYYY/MM/
#              (files asos-1min-pg[12]-KXXX-YYYYMM.dat)
# IEM's asos1min service is loaded from these same files, so a station-month
# with no NCEI file has no IEM 1-minute data (checked for KBUF 2024-01).
#
# Output: data-raw/cache/ncei_1min_inventory.csv
#   station4, year, month, pg1 (lgl), pg2 (lgl)
#
# Rerun: Rscript data-raw/01_ncei_inventory.R   (about 150 requests, ~1 req/s)

library(httr2)

out_dir <- file.path("data-raw", "cache")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
ua <- "nflweatheR-data-raw/0.0.1 (R package build script)"

get_listing <- function(url) {
  Sys.sleep(1)
  resp <- request(url) |>
    req_user_agent(ua) |>
    req_retry(max_tries = 4, backoff = function(i) 5 * i) |>
    req_error(is_error = function(r) FALSE) |>
    req_perform()
  if (resp_status(resp) != 200) {
    message("  ", resp_status(resp), " ", url)
    return(character())
  }
  html <- resp_body_string(resp)
  m <- regmatches(html, gregexpr('href="[^"]+\\.dat"', html))[[1]]
  gsub('^href="|"$', "", m)
}

rows <- list()
last_pub_year <- 2021 # pub/640x-2022 stops mid-year; use access/ from 2022
this_year <- as.integer(format(Sys.Date(), "%Y"))

for (yr in 2000:last_pub_year) {
  for (pg in c("6405", "6406")) {
    url <- sprintf("https://www.ncei.noaa.gov/pub/data/asos-onemin/%s-%d/",
                   pg, yr)
    message(url)
    f <- get_listing(url)
    # 64050KGRB201001.dat / 64060KGRB201001.dat
    m <- regmatches(f, regexec("^640[56]0(\\w{4})(\\d{4})(\\d{2})\\.dat$", f))
    m <- do.call(rbind, m[lengths(m) == 4])
    if (is.null(m)) next
    rows[[length(rows) + 1]] <- data.frame(
      station4 = m[, 2], year = as.integer(m[, 3]), month = as.integer(m[, 4]),
      page = if (pg == "6405") 1L else 2L
    )
  }
}

for (yr in (last_pub_year + 1):this_year) {
  for (mo in 1:12) {
    if (as.Date(sprintf("%d-%02d-01", yr, mo)) > Sys.Date()) break
    for (pg in 1:2) {
      url <- sprintf(paste0(
        "https://www.ncei.noaa.gov/data/automated-surface-observing-system-",
        "one-minute-pg%d/access/%d/%02d/"), pg, yr, mo)
      message(url)
      f <- get_listing(url)
      m <- regmatches(f, regexec(
        "^asos-1min-pg[12]-(\\w{4})-(\\d{4})(\\d{2})\\.dat$", f))
      m <- do.call(rbind, m[lengths(m) == 4])
      if (is.null(m)) next
      rows[[length(rows) + 1]] <- data.frame(
        station4 = m[, 2], year = as.integer(m[, 3]),
        month = as.integer(m[, 4]), page = pg
      )
    }
  }
}

inv <- do.call(rbind, rows)
inv <- unique(inv)
inv$key <- paste(inv$station4, inv$year, inv$month)
keys <- unique(inv[c("station4", "year", "month", "key")])
keys$pg1 <- keys$key %in% inv$key[inv$page == 1]
keys$pg2 <- keys$key %in% inv$key[inv$page == 2]
keys$key <- NULL
keys <- keys[order(keys$station4, keys$year, keys$month), ]
write.csv(keys, file.path(out_dir, "ncei_1min_inventory.csv"),
          row.names = FALSE)
message("wrote ", nrow(keys), " station-months for ",
        length(unique(keys$station4)), " stations")
