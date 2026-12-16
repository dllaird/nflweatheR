# Field-center coordinates, orientation and elevation for every venue.
#
# Inputs : data-raw/venue_seeds.csv (one row per venue era, hand-curated:
#          stadium_id, Wikipedia title, roof type, notes)
# Steps  :
#   1. Seed point  - Wikipedia article coordinates (MediaWiki API,
#                    prop=coordinates). Used only to locate the venue.
#   2. Field       - OpenStreetMap leisure=pitch polygons within 400 m of the
#                    seed, via the Overpass API. For venues demolished after
#                    Sept 2012 the query uses Overpass "attic" data at a date
#                    when the venue still stood. Candidate pitches must be
#                    3,000-15,000 m^2 and not tagged as a baseball/softball
#                    pitch; american_football pitches are preferred, then the
#                    pitch closest to the seed.
#   3. Geometry    - minimum-area bounding rectangle of the pitch polygon
#                    (rotating calipers on the convex hull in a local
#                    equirectangular projection). Field center = rectangle
#                    center; orientation = bearing of the long side, in
#                    [0, 180). Rejected (NA) if the aspect ratio is < 1.25,
#                    because then the long axis is ambiguous.
#   4. Elevation   - Open-Meteo elevation API (Copernicus GLO-90 DEM) at the
#                    field center (or the seed if no pitch was found).
#
# Output : data-raw/cache/venue_geometry.csv
# Rerun  : Rscript data-raw/02_venue_geometry.R   (cached per venue in
#          data-raw/cache/osm/; delete that folder to refetch)

library(httr2)
library(jsonlite)

ua <- "nflweatheR-data-raw/0.0.1 (R package build script)"
cache_dir <- file.path("data-raw", "cache")
osm_dir <- file.path(cache_dir, "osm")
dir.create(osm_dir, showWarnings = FALSE, recursive = TRUE)

seeds <- read.csv("data-raw/venue_seeds.csv", stringsAsFactors = FALSE,
                  fileEncoding = "UTF-8",
                  na.strings = "")

# Demolished venues: date at which the attic query should look (venue still
# standing). Only usable for dates after 2012-09-12 (start of OSM attic data).
attic_dates <- c(
  ATL00 = "2016-06-01T00:00:00Z", # Georgia Dome
  DET99 = "2016-06-01T00:00:00Z", # Pontiac Silverdome
  MIN00 = "2013-06-01T00:00:00Z", # Metrodome
  SFO00 = "2014-06-01T00:00:00Z", # Candlestick Park
  SDG00 = "2019-06-01T00:00:00Z", # San Diego Stadium
  BUF00 = "2025-06-01T00:00:00Z"  # 1973 Highmark Stadium (replaced 2026)
)

# Venues demolished or rebuilt before OSM history begins (Sept 2012). Current
# OSM data near their seed shows the replacement stadium (e.g. Foxboro ->
# Gillette, Giants Stadium -> MetLife, Kingdome -> Lumen Field), so OSM is
# not used for them: Wikipedia coordinates, orientation NA.
no_osm <- c("BOS99", "CIN99", "DAL99", "DEN99", "IND99", "NYC00", "PHI99",
            "PIT99", "SEA98")

# A pitch whose center is farther than this from the Wikipedia seed may not be
# the stadium's field (practice field, roll-out grass tray parked outside).
review_dist_m <- 150

# --- 1. Wikipedia seed coordinates ------------------------------------------
wiki_coords <- function(titles) {
  resp <- request("https://en.wikipedia.org/w/api.php") |>
    req_user_agent(ua) |>
    req_url_query(action = "query", prop = "coordinates", redirects = 1,
                  colimit = "max", coprimary = "primary",
                  format = "json", formatversion = 2,
                  titles = paste(titles, collapse = "|")) |>
    req_retry(max_tries = 3) |>
    req_perform()
  j <- resp_body_json(resp)
  # map requested title -> final title through normalisation and redirects
  final <- stats::setNames(titles, titles)
  for (n in j$query$normalized) final[final == n$from] <- n$to
  for (r in j$query$redirects) final[final == r$from] <- r$to
  pages <- j$query$pages
  out <- lapply(titles, function(t) {
    p <- Filter(function(p) identical(p$title, unname(final[t])), pages)
    if (!length(p) || isTRUE(p[[1]]$missing) || is.null(p[[1]]$coordinates)) {
      return(data.frame(wiki_title = t, wiki_resolved = unname(final[t]),
                        seed_lat = NA_real_, seed_lon = NA_real_))
    }
    co <- p[[1]]$coordinates[[1]]
    data.frame(wiki_title = t, wiki_resolved = unname(final[t]),
               seed_lat = co$lat, seed_lon = co$lon)
  })
  do.call(rbind, out)
}

titles <- unique(seeds$wiki_title)
wc <- do.call(rbind, lapply(split(titles, ceiling(seq_along(titles) / 40)),
                            wiki_coords))
seeds <- merge(seeds, wc, by = "wiki_title", all.x = TRUE, sort = FALSE)

# --- 2. Overpass pitch polygons -----------------------------------------------
overpass <- function(key, lat, lon, date = NA) {
  f <- file.path(osm_dir, paste0(key, ".json"))
  if (file.exists(f)) return(fromJSON(f, simplifyVector = FALSE))
  hdr <- if (is.na(date)) "[out:json][timeout:90];"
         else sprintf('[out:json][timeout:90][date:"%s"];', date)
  q <- sprintf(paste0(hdr,
    '(way["leisure"="pitch"](around:400,%f,%f);',
    'relation["leisure"="pitch"](around:400,%f,%f););out geom tags;'),
    lat, lon, lat, lon)
  # Main instance first, then a public mirror. Few retries: a busy Overpass
  # server blocks clients (HTTP 406) that retry too eagerly.
  endpoints <- c("https://overpass-api.de/api/interpreter",
                 "https://overpass.private.coffee/api/interpreter")
  txt <- NULL
  for (ep in endpoints) {
    Sys.sleep(6)
    txt <- tryCatch({
      resp <- request(ep) |>
        req_user_agent(ua) |>
        req_body_form(data = q) |>
        req_timeout(180) |>
        req_retry(max_tries = 2, backoff = function(i) 60,
                  is_transient = function(r)
                    resp_status(r) %in% c(429, 502, 503, 504)) |>
        req_perform()
      t <- resp_body_string(resp)
      if (!grepl('"elements"', t)) stop("no elements array in response")
      t
    }, error = function(e) {
      message("  ", ep, ": ", conditionMessage(e))
      NULL
    })
    if (!is.null(txt)) break
  }
  # Last resort for current venues: the main OSM API (same data, no history).
  if (is.null(txt) && is.na(date)) {
    txt <- tryCatch(osm_api_pitches(lat, lon), error = function(e) {
      message("  osm api: ", conditionMessage(e))
      NULL
    })
  }
  if (is.null(txt)) stop("all OSM endpoints failed")
  writeLines(txt, f, useBytes = TRUE)
  fromJSON(txt, simplifyVector = FALSE)
}

# Pitches in a ~800 m box from api.openstreetmap.org/api/0.6/map.json,
# reshaped to look like an Overpass "out geom tags" response.
osm_api_pitches <- function(lat, lon, half_m = 400) {
  dlat <- half_m / 111320
  dlon <- half_m / (111320 * cos(lat * pi / 180))
  bbox <- sprintf("%.6f,%.6f,%.6f,%.6f", lon - dlon, lat - dlat,
                  lon + dlon, lat + dlat)
  Sys.sleep(3)
  resp <- request("https://api.openstreetmap.org/api/0.6/map.json") |>
    req_user_agent(ua) |>
    req_url_query(bbox = bbox) |>
    req_timeout(120) |>
    req_perform()
  j <- resp_body_json(resp)
  nodes <- Filter(function(e) e$type == "node", j$elements)
  nid <- vapply(nodes, function(n) as.character(n$id), "")
  nll <- lapply(nodes, function(n) list(lat = n$lat, lon = n$lon))
  names(nll) <- nid
  geom <- function(refs) {
    g <- nll[as.character(unlist(refs))]
    Filter(Negate(is.null), unname(g))
  }
  ways <- Filter(function(e) e$type == "way", j$elements)
  wgeom <- lapply(ways, function(w) geom(w$nodes))
  names(wgeom) <- vapply(ways, function(w) as.character(w$id), "")
  is_pitch <- function(e) identical(e$tags$leisure, "pitch")
  els <- list()
  for (w in Filter(is_pitch, ways)) {
    els[[length(els) + 1]] <- list(type = "way", id = w$id, tags = w$tags,
                                   geometry = wgeom[[as.character(w$id)]])
  }
  rels <- Filter(function(e) e$type == "relation" && is_pitch(e), j$elements)
  for (r in rels) {
    mem <- lapply(Filter(function(m) m$type == "way", r$members), function(m)
      list(type = "way", ref = m$ref, role = m$role,
           geometry = wgeom[[as.character(m$ref)]]))
    els[[length(els) + 1]] <- list(type = "relation", id = r$id, tags = r$tags,
                                   members = mem)
  }
  toJSON(list(source = "api.openstreetmap.org/api/0.6/map.json",
              bbox = bbox, elements = els), auto_unbox = TRUE, digits = NA)
}

element_coords <- function(el) {
  g <- if (el$type == "way") list(el$geometry) else
    lapply(Filter(function(m) identical(m$role, "outer") && !is.null(m$geometry),
                  el$members), function(m) m$geometry)
  pts <- unlist(g, recursive = FALSE)
  if (!length(pts)) return(NULL)
  cbind(lon = vapply(pts, function(p) p$lon, 0),
        lat = vapply(pts, function(p) p$lat, 0))
}

# local equirectangular projection (metres) around lat0/lon0
to_xy <- function(ll, lat0, lon0) {
  r <- 6371008.8
  cbind(x = (ll[, "lon"] - lon0) * pi / 180 * r * cos(lat0 * pi / 180),
        y = (ll[, "lat"] - lat0) * pi / 180 * r)
}
to_ll <- function(x, y, lat0, lon0) {
  r <- 6371008.8
  c(lat = lat0 + y / r * 180 / pi,
    lon = lon0 + x / (r * cos(lat0 * pi / 180)) * 180 / pi)
}

poly_area <- function(xy) {
  n <- nrow(xy); j <- c(2:n, 1)
  abs(sum(xy[, 1] * xy[j, 2] - xy[j, 1] * xy[, 2])) / 2
}

# minimum-area enclosing rectangle via rotating calipers on the convex hull
min_rect <- function(xy) {
  h <- xy[rev(chull(xy)), , drop = FALSE]
  n <- nrow(h)
  best <- NULL
  for (i in seq_len(n)) {
    j <- if (i == n) 1 else i + 1
    th <- atan2(h[j, 2] - h[i, 2], h[j, 1] - h[i, 1])
    u <- c(cos(th), sin(th)); v <- c(-sin(th), cos(th))
    pu <- h %*% u; pv <- h %*% v
    w <- diff(range(pu)); l <- diff(range(pv)); a <- w * l
    if (is.null(best) || a < best$area) {
      cu <- mean(range(pu)); cv <- mean(range(pv))
      best <- list(area = a, w = w, l = l, u = u, v = v,
                   center = cu * u + cv * v)
    }
  }
  long_dir <- if (best$w >= best$l) best$u else best$v
  # bearing: clockwise from north; x = east, y = north
  bearing <- (atan2(long_dir[1], long_dir[2]) * 180 / pi) %% 180
  list(center = best$center, bearing = bearing,
       long_m = max(best$w, best$l), short_m = min(best$w, best$l))
}

pick_pitch <- function(osm, lat0, lon0) {
  els <- osm$elements
  if (!length(els)) return(NULL)
  cands <- lapply(els, function(el) {
    ll <- element_coords(el)
    if (is.null(ll) || nrow(ll) < 4) return(NULL)
    xy <- to_xy(ll, lat0, lon0)
    sport <- el$tags$sport %||% NA_character_
    a <- poly_area(xy)
    mr <- min_rect(xy)
    data.frame(osm_type = el$type, osm_id = as.character(el$id),
               sport = sport, area_m2 = a,
               cx = mr$center[1], cy = mr$center[2],
               bearing = mr$bearing, long_m = mr$long_m, short_m = mr$short_m,
               dist_m = sqrt(sum(mr$center^2)))
  })
  cands <- do.call(rbind, Filter(Negate(is.null), cands))
  if (is.null(cands)) return(NULL)
  bad_sport <- grepl("baseball|softball|tennis|basketball", cands$sport)
  cands <- cands[!bad_sport & cands$area_m2 >= 3000 &
                 cands$area_m2 <= 15000, , drop = FALSE]
  if (!nrow(cands)) return(NULL)
  cands$is_af <- grepl("american_football", cands$sport)
  cands <- cands[order(!cands$is_af, cands$dist_m), , drop = FALSE]
  cands[1, , drop = FALSE]
}

`%||%` <- function(a, b) if (is.null(a)) b else a

res <- vector("list", nrow(seeds))
for (i in seq_len(nrow(seeds))) {
  s <- seeds[i, ]
  message(s$venue_key, " ", s$wiki_title)
  out <- data.frame(venue_key = s$venue_key, lat = NA_real_, lon = NA_real_,
                    coord_source = NA_character_, orientation_deg = NA_real_,
                    orientation_source = NA_character_, pitch_sport = NA,
                    pitch_long_m = NA_real_, pitch_short_m = NA_real_,
                    pitch_dist_from_seed_m = NA_real_)
  if (is.na(s$seed_lat)) {
    res[[i]] <- out
    next
  }
  date <- if (s$venue_key %in% names(attic_dates)) attic_dates[[s$venue_key]]
          else NA
  osm <- if (s$venue_key %in% no_osm) NULL else
    tryCatch(overpass(s$venue_key, s$seed_lat, s$seed_lon, date),
             error = function(e) {
               message("  overpass failed: ", conditionMessage(e))
               NULL
             })
  p <- if (!is.null(osm)) pick_pitch(osm, s$seed_lat, s$seed_lon) else NULL
  if (is.null(p)) {
    out$lat <- s$seed_lat
    out$lon <- s$seed_lon
    out$coord_source <- paste0("wikipedia:", s$wiki_resolved)
  } else {
    ll <- to_ll(p$cx, p$cy, s$seed_lat, s$seed_lon)
    out$lat <- round(ll[["lat"]], 6)
    out$lon <- round(ll[["lon"]], 6)
    tag <- paste0("osm:", p$osm_type, "/", p$osm_id,
                  if (!is.na(date)) paste0("@", substr(date, 1, 10)) else "")
    out$coord_source <- tag
    out$pitch_sport <- p$sport
    out$pitch_long_m <- round(p$long_m, 1)
    out$pitch_short_m <- round(p$short_m, 1)
    out$pitch_dist_from_seed_m <- round(p$dist_m)
    if (p$long_m / p$short_m >= 1.25) {
      out$orientation_deg <- round(p$bearing, 1)
      out$orientation_source <- tag
    }
  }
  res[[i]] <- out
}
geo <- do.call(rbind, res)
geo$pitch_review <- !is.na(geo$pitch_dist_from_seed_m) &
  geo$pitch_dist_from_seed_m > review_dist_m

# --- 4. Elevation (Open-Meteo, Copernicus GLO-90) -----------------------------
ok <- !is.na(geo$lat)
resp <- request("https://api.open-meteo.com/v1/elevation") |>
  req_user_agent(ua) |>
  req_url_query(latitude = paste(geo$lat[ok], collapse = ","),
                longitude = paste(geo$lon[ok], collapse = ",")) |>
  req_retry(max_tries = 3) |>
  req_perform()
elev_m <- unlist(resp_body_json(resp)$elevation)
geo$elevation_ft <- NA_real_
geo$elevation_ft[ok] <- round(elev_m / 0.3048)
geo$elevation_source <- ifelse(ok, "open-meteo:copernicus-glo90", NA)

geo <- merge(seeds[c("venue_key", "wiki_title", "wiki_resolved", "seed_lat",
                     "seed_lon")], geo, by = "venue_key")
write.csv(geo, file.path(cache_dir, "venue_geometry.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("wrote ", nrow(geo), " venues; ",
        sum(!is.na(geo$orientation_deg)), " with OSM orientation")
