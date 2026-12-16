#' The nflweatheR cache directory
#'
#' IEM downloads are cached as one `.rds` file per station and time window.
#' The default location is `tools::R_user_dir("nflweatheR", "cache")`; set
#' `options(nflweatheR.cache_dir = <path>)` to use another directory.
#'
#' What is cached:
#' * Windows that ended more than 48 hours ago. IEM loads the 1-minute
#'   archive with a delay, so newer data may still change.
#' * Windows with no observations only if they ended more than 60 days ago.
#' * Failed requests are never cached.
#'
#' @return The cache directory path (a character string). It is not created
#'   until something is cached.
#' @seealso [nflweather_cache_clear()]
#' @export
#' @examples
#' nflweather_cache_dir()
nflweather_cache_dir <- function() {
  getOption("nflweatheR.cache_dir",
            tools::R_user_dir("nflweatheR", which = "cache"))
}

#' Delete the nflweatheR cache
#'
#' Removes every cached IEM download from [nflweather_cache_dir()].
#'
#' @return The number of files removed, invisibly.
#' @export
#' @examples
#' \dontrun{
#' nflweather_cache_clear()
#' }
nflweather_cache_clear <- function() {
  dir <- nflweather_cache_dir()
  files <- if (dir.exists(dir)) {
    list.files(dir, pattern = "\\.rds$", full.names = TRUE)
  } else {
    character()
  }
  ok <- file.remove(files)
  cli::cli_inform("Removed {sum(ok)} cached file{?s} from {.path {dir}}.")
  invisible(sum(ok))
}

cache_key <- function(icao, start_utc, end_utc) {
  f <- function(x) format(x, "%Y%m%dT%H%M", tz = "UTC")
  paste0(icao, "_", f(start_utc), "_", f(end_utc), ".rds")
}

cacheable <- function(end_utc, n_rows, now = Sys.time()) {
  age_h <- as.numeric(difftime(now, end_utc, units = "hours"))
  if (n_rows > 0) age_h > 48 else age_h > 24 * 60
}

cache_read <- function(key) {
  f <- file.path(nflweather_cache_dir(), key)
  if (!file.exists(f)) return(NULL)
  tryCatch(readRDS(f), error = function(e) NULL)
}

cache_write <- function(key, value) {
  dir <- nflweather_cache_dir()
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  f <- file.path(dir, key)
  tmp <- tempfile(tmpdir = dir, fileext = ".tmp")
  saveRDS(value, tmp)
  file.rename(tmp, f)
  invisible(f)
}
