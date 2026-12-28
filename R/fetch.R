# fetch.R
# Downloads from the four public sources. Each function returns plain data
# frames with times in UTC and temperatures in degrees Celsius rounded to 0.1,
# and keeps nothing else.
#
#   Airports (ASOS/AWOS)  Iowa Environmental Mesonet, asos.py
#   Kingston (USCRN)      NOAA NCEI, hourly02 yearly files
#   Narragansett (SCAN)   USDA NRCS, AWDB REST API
#   Daily stations, and official daily values for cross-checks: RCC-ACIS

IEM_URL <- "https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py"
USCRN_URL <- "https://www.ncei.noaa.gov/pub/data/uscrn/products/hourly02"
AWDB_URL <- "https://wcc.sc.egov.usda.gov/awdbRestApi/services/v1"
ACIS_URL <- "https://data.rcc-acis.org"

# ---------------------------------------------------------------------------
# Airports: every report with a temperature, routine and special
# ---------------------------------------------------------------------------

# One request can cover several stations, and should: the service limits how
# often one address may ask (a burst of requests two seconds apart was refused
# on 2026-12-23, followed by a few minutes without any answer). So ask for
# every airport at once, and pause between requests.
# `from` and `to` are UTC times.
# Returns station, time (UTC, the time of the report) and temp_c.
fetch_iem <- function(stations, from, to) {
  url <- paste0(IEM_URL, "?", paste0("station=", stations, collapse = "&"),
                "&data=tmpf",
                "&sts=", format(from, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                "&ets=", format(to, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                "&tz=Etc%2FUTC&format=onlycomma&latlon=no&elev=no&missing=M&trace=T&direct=no",
                "&report_type=3&report_type=4")
  txt <- http_get(url)
  Sys.sleep(getOption("chill.iem_pause", 5))
  parse_iem(txt)
}

parse_iem <- function(txt) {
  empty <- data.frame(station = character(0), time = as.POSIXct(character(0), tz = "UTC"),
                      temp_c = numeric(0), stringsAsFactors = FALSE)
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines)) & !startsWith(lines, "#")]
  if (length(lines) < 2) return(empty)
  df <- utils::read.csv(text = paste(lines, collapse = "\n"), stringsAsFactors = FALSE,
                        na.strings = c("M", ""), colClasses = "character")
  need <- c("station", "valid", "tmpf")
  if (!all(need %in% names(df))) stop("Unexpected columns from the Iowa Environmental Mesonet: ",
                                      paste(names(df), collapse = ", "))
  out <- data.frame(station = df$station,
                    time = as.POSIXct(df$valid, tz = "UTC", format = "%Y-%m-%d %H:%M"),
                    temp_c = round_c(f_to_c(suppressWarnings(as.numeric(df$tmpf)))),
                    stringsAsFactors = FALSE)
  out[!is.na(out$time) & !is.na(out$temp_c), ]
}

# Reduce reports to one value per hour-ending stamp of `grid`. A report belongs
# to the hour H when it falls in (H - 40 min, H + 20 min]. Among those, the one
# closest to H - 6 min wins, which is where the routine hourly report sits.
reports_to_hourly <- function(time, temp_c, grid) {
  out <- rep(NA_real_, length(grid))
  if (length(time) == 0 || length(grid) == 0) return(out)
  secs <- as.numeric(time)
  hour <- ceiling((secs - 20 * 60) / 3600) * 3600
  score <- abs(secs - (hour - 6 * 60))
  ord <- order(hour, score)
  keep <- ord[!duplicated(hour[ord])]
  pos <- match(hour[keep], as.numeric(grid))
  out[pos[!is.na(pos)]] <- temp_c[keep][!is.na(pos)]
  out
}

# ---------------------------------------------------------------------------
# Kingston: U.S. Climate Reference Network, one text file per station and year
# ---------------------------------------------------------------------------

# Returns time (UTC, end of the hour), t_calc (mean of the last 5 minutes),
# t_avg (mean of the hour), t_max and t_min (extremes within the hour).
# With options(chill.cache_dir = FOLDER) a file that was downloaded once in a
# run is read from that folder the next time (the validation asks for the same
# years in several places).
fetch_uscrn <- function(station_file, years) {
  cache <- getOption("chill.cache_dir", "")
  parts <- lapply(years, function(y) {
    name <- sprintf("CRNH0203-%d-%s.txt", y, station_file)
    kept <- if (nzchar(cache)) file.path(cache, name) else ""
    if (nzchar(kept) && file.exists(kept)) return(parse_uscrn(paste(readLines(kept, warn = FALSE), collapse = "\n")))
    # NCEI at times accepts the connection and then sends nothing (18 times during the history build
    # of 2026-12-23, each costing the full three minutes), and answers at once on the next try.
    # A new year's file appears with the year's first data, so in early January the newest one may not be there
    # yet: that is "no data so far". Anything else (a stalled server, an older file that is suddenly missing) is a
    # failed download and stops here, so that it is never taken for "no data" and filled in from other stations.
    txt <- tryCatch(http_get(sprintf("%s/%d/%s", USCRN_URL, y, name), timeout = min(60, getOption("chill.timeout", 180))), http_not_found = function(e) {
      if (y < max(years)) stop(e)
      log_msg("  no USCRN file yet for ", station_file, " ", y); NULL })
    if (is.null(txt)) return(NULL)
    if (nzchar(kept)) writeLines(txt, kept, useBytes = TRUE)
    parse_uscrn(txt)
  })
  do.call(rbind, parts)
}

parse_uscrn <- function(txt) {
  df <- utils::read.table(text = txt, header = FALSE, colClasses = "character", fill = TRUE,
                          comment.char = "", quote = "")
  if (ncol(df) < 12) stop("Unexpected USCRN layout: ", ncol(df), " columns")
  num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[!is.na(v) & v <= -9000] <- NA; v }
  out <- data.frame(
    time = as.POSIXct(paste(df[[2]], sprintf("%04d", as.integer(df[[3]]))), tz = "UTC", format = "%Y%m%d %H%M"),
    t_calc = round_c(num(df[[9]])), t_avg = round_c(num(df[[10]])),
    t_max = round_c(num(df[[11]])), t_min = round_c(num(df[[12]])),
    stringsAsFactors = FALSE)
  out[!is.na(out$time), ]
}

# ---------------------------------------------------------------------------
# Narragansett: USDA NRCS SCAN through the AWDB REST API
# ---------------------------------------------------------------------------

# Station facts, including the offset of its clock from UTC (dataTimeZone).
fetch_awdb_station <- function(triplet) {
  txt <- http_get(paste0(AWDB_URL, "/stations?stationTriplets=", url_encode(triplet),
                         "&returnStationElements=false&activeOnly=false"))
  st <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (length(st) == 0) stop("AWDB does not know station ", triplet)
  st[[1]]
}

# The site's clock: the service reports dataTimeZone -5 for it (read
# 2026-12-23), Eastern Standard Time all year.
SCAN_CLOCK <- -5

# Hourly air temperature observed on the hour. `from` and `to` are UTC times.
# Returns time (UTC) and temp_c. Few tries: the service is at times out of
# reach from GitHub's servers for many minutes, and the next run asks again.
fetch_awdb_hourly <- function(triplet, from, to, tz_hours = SCAN_CLOCK) {
  loc <- function(t) format(as.POSIXct(t, tz = "UTC") + tz_hours * 3600, "%Y-%m-%d %H:%M", tz = "UTC")
  url <- paste0(AWDB_URL, "/data?stationTriplets=", url_encode(triplet),
                "&elements=TOBS&duration=HOURLY",
                "&beginDate=", url_encode(loc(from)), "&endDate=", url_encode(loc(to)),
                "&periodRef=END&returnFlags=false")
  parse_awdb(http_get(url, tries = min(3, getOption("chill.tries", 5))), tz_hours)
}

parse_awdb <- function(txt, tz_hours = -5) {
  empty <- data.frame(time = as.POSIXct(character(0), tz = "UTC"), temp_c = numeric(0))
  js <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (length(js) == 0 || length(js[[1]]$data) == 0) return(empty)
  d <- js[[1]]$data[[1]]
  unit <- toupper(if (is.null(d$stationElement$storedUnitCode)) "DEGF" else d$stationElement$storedUnitCode)
  vals <- d$values
  if (length(vals) == 0) return(empty)
  date <- vapply(vals, function(v) if (is.null(v$date)) NA_character_ else as.character(v$date), "")
  value <- vapply(vals, function(v) if (is.null(v$value)) NA_real_ else as.numeric(v$value), 0)
  local <- as.POSIXct(substr(date, 1, 16), tz = "UTC", format = "%Y-%m-%d %H:%M")
  temp <- if (grepl("C", unit) && !grepl("F", unit)) value else f_to_c(value)
  out <- data.frame(time = local - tz_hours * 3600, temp_c = round_c(temp))
  out[!is.na(out$time) & !is.na(out$temp_c), ]
}

# ---------------------------------------------------------------------------
# RCC-ACIS: daily highs and lows
# ---------------------------------------------------------------------------

# Daily maximum, minimum and the hour of observation where the station reports
# one. Temperatures come back in whole degrees Fahrenheit, as observed.
# Returns date, tmax_f, tmin_f, obs_hour (NA when unknown).
fetch_acis_daily <- function(sid, from_day, to_day) {
  params <- sprintf('{"sid":"%s","sdate":"%s","edate":"%s","elems":[{"name":"maxt","add":"t"},{"name":"mint","add":"t"}],"meta":["name","sids","ll","elev","valid_daterange"]}',
                    sid, as.character(from_day), as.character(to_day))
  parse_acis_daily(http_get(paste0(ACIS_URL, "/StnData"), post_json = params))
}

parse_acis_daily <- function(txt) {
  js <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (!is.null(js$error)) stop("RCC-ACIS error: ", js$error)
  rows <- js$data
  one <- function(cell, part) {
    # a cell is either "47" or ["47", 7] when the time of observation was asked for
    v <- if (is.list(cell) || length(cell) > 1) cell[[part]] else if (part == 1) cell else NA
    suppressWarnings(as.numeric(if (is.null(v)) NA else v))
  }
  out <- data.frame(
    date = as.Date(vapply(rows, function(r) as.character(r[[1]]), "")),
    tmax_f = vapply(rows, function(r) one(r[[2]], 1), 0),
    tmin_f = vapply(rows, function(r) one(r[[3]], 1), 0),
    obs_hour_max = vapply(rows, function(r) one(r[[2]], 2), 0),
    obs_hour_min = vapply(rows, function(r) one(r[[3]], 2), 0))
  attr(out, "meta") <- js$meta
  out
}
