# probe.R
# A contact with each data source: download a few days, show what comes back
# and keep small raw samples. Nothing here is published to growers.
# Usage: Rscript scripts/probe.R OUT_DIR [section ...]
#
# What the first run (2026-12-23) settled is not asked again: the airport
# service refuses bursts of requests, so this script asks it four times only,
# twenty seconds apart; Kingston's yearly files exist from 2002 on.

# Sections: airports kingston scan daily official. Name some after OUT_DIR, or
# list them on the first line of scripts/probe.sections, to run only those.
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else "out"
picked <- args[-1]
if (!length(picked) && file.exists("scripts/probe.sections")) picked <- strsplit(trimws(readLines("scripts/probe.sections", n = 1, warn = FALSE)), "[ ,]+")[[1]]
want <- function(name) !length(picked) || "all" %in% picked || name %in% picked
dir.create(out, showWarnings = FALSE, recursive = TRUE)
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R")) source(file.path("R", f))
options(chill.tries = 3, chill.pause = 5, chill.pause_429 = 45, chill.timeout = 90, chill.iem_pause = 20)

st <- load_stations()
now <- Sys.time()
today <- est_today(now)
t_start <- Sys.time()
section <- function(x) {
  cat("\n==================== ", x, " ====================  [", round(as.numeric(Sys.time() - t_start, units = "secs")), " s]\n", sep = "")
  flush(stdout())
}
save_text <- function(name, txt) writeLines(txt, file.path(out, name), useBytes = TRUE)
attempt <- function(label, expr) {
  t0 <- Sys.time()
  res <- tryCatch(expr, error = function(e) { cat("FAILED: ", label, ": ", conditionMessage(e), "\n", sep = ""); NULL })
  dt <- as.numeric(Sys.time() - t0, units = "secs")
  if (dt > 5) cat("  (", label, " took ", round(dt), " s)\n", sep = "")
  flush(stdout())
  res
}
# Share of the hours of each month that have a value, as text.
by_month <- function(grid, value) {
  m <- format(est_day(grid), "%Y-%m")
  share <- tapply(!is.na(value), m, mean)
  paste0(names(share), " ", sprintf("%3.0f%%", 100 * share), collapse = "  ")
}

cat("R: ", R.version.string, "\n", sep = "")
cat("Now: ", format(now, "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC; today in EST: ", as.character(today), "\n", sep = "")
grid <- hour_grid(today - 4, today - 1)
from <- grid[1] - 3600; to <- now

# ---------------------------------------------------------------- airports
if (want("airports")) {
section("Iowa Environmental Mesonet: airports, the last four days")
asos <- st[st$network == "ASOS", ]
obs <- attempt("IEM all stations", fetch_iem(asos$source_id, from, to))
if (!is.null(obs)) {
  save_text("iem_sample.csv", c("station,time_utc,temp_c", sprintf("%s,%s,%.1f", obs$station, format(obs$time, "%Y-%m-%d %H:%M"), obs$temp_c)))
  cat("hourly values kept (of ", length(grid), " hours), most common minute of the report, last report:\n", sep = "")
  for (s in asos$source_id) {
    o <- obs[obs$station == s, ]
    h <- reports_to_hourly(o$time, o$temp_c, grid)
    m <- if (nrow(o)) names(sort(table(format(o$time, "%M")), decreasing = TRUE))[1] else "-"
    cat(sprintf("  %-4s reports %4d  hours %3d  missing %3d  minute :%s  last %s\n", s, nrow(o), sum(!is.na(h)), sum(is.na(h)), m,
                if (nrow(o)) format(max(o$time), "%m-%d %H:%M") else "none"))
  }
}

section("Iowa Environmental Mesonet: how far back each airport goes")
for (y in c(2005, 2015)) {
  g <- hour_grid(as.Date(sprintf("%d-12-01", y)), as.Date(sprintf("%d-12-07", y)))
  r <- attempt(paste("IEM", y), fetch_iem(asos$source_id, g[1] - 3600, g[length(g)] + 1800))
  if (is.null(r)) next
  cat("first week of December ", y, ", hours with a value (of ", length(g), "):\n ", sep = "")
  for (s in asos$source_id) { o <- r[r$station == s, ]; cat(sprintf(" %s %d", s, sum(!is.na(reports_to_hourly(o$time, o$temp_c, g))))) }
  cat("\n")
}

section("Iowa Environmental Mesonet: Newport and Quonset over the last 13 months")
g13 <- hour_grid(today - 400, today - 1)
r <- attempt("IEM Newport and Quonset", fetch_iem(c("UUU", "OQU"), g13[1] - 3600, now))
if (!is.null(r)) for (s in c("UUU", "OQU")) {
  o <- r[r$station == s, ]
  cat(s, ": ", nrow(o), " reports with a temperature; first ", if (nrow(o)) format(min(o$time), "%Y-%m-%d %H:%M") else "none",
      "; last ", if (nrow(o)) format(max(o$time), "%Y-%m-%d %H:%M") else "none", " UTC\n", sep = "")
  cat("  share of hours with a value, by month:\n  ", by_month(g13, reports_to_hourly(o$time, o$temp_c, g13)), "\n", sep = "")
  if (nrow(o)) cat("  share of values that are whole degrees C: ", round(mean(abs(o$temp_c - round(o$temp_c)) < 1e-9), 2), "\n", sep = "")
}
}

# ---------------------------------------------------------------- Kingston
if (want("kingston")) {
section("NCEI: Kingston, U.S. Climate Reference Network")
yr <- as.integer(format(today, "%Y"))
for (f in c(st$source_id[st$network == "USCRN"], st$backup_source_id[st$network == "USCRN"])) {
  a <- attempt(paste("USCRN", f), fetch_uscrn(f, yr))
  if (is.null(a)) next
  ok <- a[!is.na(a$t_calc), ]
  cat(f, ": hours with T_CALC ", nrow(ok), "  first ", format(min(ok$time)), "  last ", format(max(ok$time)), " UTC\n", sep = "")
  g <- match(as.numeric(grid), as.numeric(a$time))
  cat("  of the last ", length(grid), " grid hours, T_CALC present: ", sum(!is.na(a$t_calc[g])), "\n", sep = "")
}
}

# ---------------------------------------------------------------- SCAN
if (want("scan")) {
section("NRCS AWDB: Narragansett Tribal SCAN site")
trip <- st$source_id[st$network == "SCAN"]
url <- paste0(AWDB_URL, "/stations?stationTriplets=", url_encode(trip), "&returnStationElements=true&activeOnly=false")
cat(url, "\n")
txt <- attempt("AWDB station", http_get(url))
if (!is.null(txt)) {
  save_text("awdb_station.json", txt)
  s <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (length(s)) {
    s1 <- s[[1]]
    cat("name: ", s1$name, "  dataTimeZone: ", format(s1$dataTimeZone), "  lat/lon: ", s1$latitude, " ", s1$longitude,
        "  elevation: ", format(s1$elevation), "  begin: ", s1$beginDate, "  end: ", s1$endDate, "\n", sep = "")
    cat("temperature elements (code / duration / unit / precision / begin):\n")
    for (e in s1$stationElements) if (grepl("^T", e$elementCode) && e$durationName %in% c("HOURLY", "DAILY"))
      cat("  ", e$elementCode, " / ", e$durationName, " / ", format(e$storedUnitCode), " / ", format(e$dataPrecision), " / ", format(e$beginDate), "\n", sep = "")
  } else cat("empty answer\n")
}
loc <- function(t) format(as.POSIXct(t, tz = "UTC") - 5 * 3600, "%Y-%m-%d %H:%M", tz = "UTC")
asks <- list(c("TOBS", "HOURLY", "END", 0), c("TOBS", "HOURLY", "START", 0), c("TMAX,TMIN,TAVG", "HOURLY", "END", 0), c("TMAX,TMIN,TAVG,TOBS", "DAILY", "END", 6))
for (k in seq_along(asks)) {
  a <- asks[[k]]
  url <- paste0(AWDB_URL, "/data?stationTriplets=", url_encode(trip), "&elements=", url_encode(a[1]), "&duration=", a[2],
                "&beginDate=", url_encode(loc(from - as.numeric(a[4]) * 86400)), "&endDate=", url_encode(loc(to)),
                "&periodRef=", a[3], "&returnFlags=true")
  cat(url, "\n")
  txt <- attempt(paste("AWDB", a[2], a[1]), http_get(url))
  if (is.null(txt)) next
  cat("bytes: ", nchar(txt), "  start: ", substr(txt, 1, 500), "\n  end: ", substr(txt, max(1, nchar(txt) - 300), nchar(txt)), "\n", sep = "")
  if (k == 1) save_text("awdb_hourly_tobs.json", txt)
}
cat("\nthrough the tracker's own reader:\n")
a <- attempt("AWDB hourly", fetch_awdb_hourly(trip, from, to, -5))
if (!is.null(a)) {
  cat("hours parsed: ", nrow(a), "\n", sep = ""); if (nrow(a)) print(tail(a, 4), row.names = FALSE)
  cat("of the last ", length(grid), " grid hours present: ", sum(!is.na(match(as.numeric(grid), as.numeric(a$time)))), "\n", sep = "")
  if (nrow(a)) cat("minutes of the stamps: ", paste(names(table(format(a$time, "%M"))), collapse = " "), "\n", sep = "")
}
cat("\nthe whole record, by month:\n")
t0 <- Sys.time()
gall <- hour_grid(as.Date("2018-08-01"), today - 1)
options(chill.timeout = 300)
a <- attempt("AWDB whole record", fetch_awdb_hourly(trip, gall[1] - 3600, now, -5))
options(chill.timeout = 90)
if (!is.null(a)) {
  cat("hours parsed: ", nrow(a), " in ", round(as.numeric(Sys.time() - t0, units = "secs")), " s; first ", if (nrow(a)) format(min(a$time)) else "none", "\n", sep = "")
  v <- rep(NA_real_, length(gall)); p <- match(as.numeric(a$time), as.numeric(gall)); v[p[!is.na(p)]] <- a$temp_c[!is.na(p)]
  yr_of <- format(est_day(gall), "%Y")
  for (y in unique(yr_of)) cat("  ", by_month(gall[yr_of == y], v[yr_of == y]), "\n", sep = "")
  if (nrow(a)) cat("temperature range in the record: ", min(a$temp_c), " to ", max(a$temp_c), " C\n", sep = "")
}
}

# ---------------------------------------------------------------- ACIS
if (want("daily")) {
section("RCC-ACIS: daily stations, and the hour at which they are read, year by year")
for (sid in st$source_id[st$network == "COOP"]) {
  r <- attempt(paste("ACIS", sid), {
    d <- fetch_acis_daily(sid, as.Date("2004-08-01"), today)
    cat(sid, " ", attr(d, "meta")$name, ": ", nrow(d), " days asked, ", sum(!is.na(d$tmax_f) & !is.na(d$tmin_f)), " with both values\n", sep = "")
    cat("  other names of this record: ", paste(unlist(attr(d, "meta")$sids), collapse = "; "), "\n", sep = "")
    have <- !is.na(d$tmax_f)
    tab <- table(year = format(d$date[have], "%Y"), hour = d$obs_hour_max[have], useNA = "ifany")
    cat("  days with a high, by year (rows) and hour of reading (columns):\n"); print(tab)
    recent <- d[d$date >= today - 120 & have, ]
    runs <- rle(as.character(recent$obs_hour_max)); ends <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1
    cat("  hour of reading over the last 120 days: ", paste0(format(recent$date[starts], "%b %d"), " to ", format(recent$date[ends], "%b %d"), " at ", runs$values, collapse = "; "), "\n", sep = "")
    save_text(paste0("acis_recent_", sid, ".csv"), c("date,tmax_f,tmin_f,hour_max,hour_min", sprintf("%s,%s,%s,%s,%s", recent$date, recent$tmax_f, recent$tmin_f, recent$obs_hour_max, recent$obs_hour_min)))
    TRUE })
}
}

if (want("official")) {
section("RCC-ACIS: official daily values for the hourly stations (cross-check source)")
for (sid in st$acis_sid[st$kind == "hourly" & !is.na(st$acis_sid)]) {
  r <- attempt(paste("ACIS", sid), {
    d <- fetch_acis_daily(sid, today - 40, today - 1)
    oh <- c(d$obs_hour_max, d$obs_hour_min)
    cat(sprintf("  %-12s %-34s read at hour %-9s last 6 days: %s\n", sid, substr(attr(d, "meta")$name, 1, 34), paste(sort(unique(oh)), collapse = ","),
                paste0(ifelse(is.na(d$tmax_f), "M", d$tmax_f), "/", ifelse(is.na(d$tmin_f), "M", d$tmin_f))[(nrow(d) - 5):nrow(d)] |> paste(collapse = "  ")))
    cat("               other names of this record: ", paste(unlist(attr(d, "meta")$sids), collapse = "; "), "\n", sep = "")
    save_text(paste0("acis_official_", gsub("[^A-Za-z0-9]", "", sid), ".csv"), c("date,tmax_f,tmin_f,hour_max,hour_min", sprintf("%s,%s,%s,%s,%s", d$date, d$tmax_f, d$tmin_f, d$obs_hour_max, d$obs_hour_min)))
    TRUE })
}
}

section("done")
cat("finished ", format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC\n", sep = "")
