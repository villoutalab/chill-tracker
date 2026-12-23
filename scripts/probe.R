# probe.R
# A first contact with each data source: download a few days, show what comes
# back and keep small raw samples. Nothing here is published to growers.
# Usage: Rscript scripts/probe.R OUT_DIR

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else "out"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R")) source(file.path("R", f))

st <- load_stations()
now <- Sys.time()
today <- est_today(now)
section <- function(x) cat("\n==================== ", x, " ====================\n", sep = "")
save_text <- function(name, txt) writeLines(txt, file.path(out, name), useBytes = TRUE)
attempt <- function(label, expr) tryCatch(expr, error = function(e) { cat("FAILED: ", label, ": ", conditionMessage(e), "\n", sep = ""); NULL })

cat("R: ", R.version.string, "\n", sep = "")
cat("Now: ", format(now, "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC; today in EST: ", as.character(today), "\n", sep = "")
grid <- hour_grid(today - 4, today - 1)
from <- grid[1] - 3600; to <- now

# ---------------------------------------------------------------- airports
section("Iowa Environmental Mesonet: airports")
asos <- st[st$network == "ASOS", ]
url <- paste0(IEM_URL, "?", paste0("station=", asos$source_id, collapse = "&"), "&data=tmpf",
              "&sts=", format(from, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "&ets=", format(to, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
              "&tz=Etc%2FUTC&format=onlycomma&latlon=no&elev=no&missing=M&trace=T&direct=no&report_type=3&report_type=4")
cat(url, "\n")
txt <- attempt("IEM all stations", http_get(url))
if (!is.null(txt)) {
  save_text("iem_sample.csv", txt)
  cat("bytes: ", nchar(txt), "\nfirst lines:\n", sep = ""); cat(head(strsplit(txt, "\n")[[1]], 6), sep = "\n")
  obs <- parse_iem(txt)
  cat("\nreports with a temperature, by station:\n"); print(table(obs$station))
  cat("\nminute of the hour of the reports, by station (top 4):\n")
  for (s in asos$source_id) {
    m <- as.integer(format(obs$time[obs$station == s], "%M"))
    tb <- sort(table(m), decreasing = TRUE)
    cat(sprintf("  %-4s %s\n", s, paste0(names(tb)[seq_len(min(4, length(tb)))], "'x", tb[seq_len(min(4, length(tb)))], collapse = "  ")))
  }
  cat("\nhourly values kept (of ", length(grid), " hours) and decimals seen in tmpf-derived Celsius:\n", sep = "")
  for (s in asos$source_id) {
    o <- obs[obs$station == s, ]
    h <- reports_to_hourly(o$time, o$temp_c, grid)
    cat(sprintf("  %-4s hours %3d  missing %3d  last report %s  whole-degree share %.2f\n", s, sum(!is.na(h)), sum(is.na(h)),
                if (nrow(o)) format(max(o$time), "%m-%d %H:%M") else "none", if (nrow(o)) mean(abs(o$temp_c - round(o$temp_c)) < 1e-9) else NA))
  }
}
Sys.sleep(2)
section("Iowa Environmental Mesonet: one station, one year (speed and size)")
t0 <- Sys.time()
one <- attempt("IEM one year", fetch_iem("PVD", utc("2025-09-01 00:00:00"), utc("2026-09-01 00:00:00")))
if (!is.null(one)) cat("PVD, Sept 2025 to Aug 2026: ", nrow(one), " reports in ", round(as.numeric(Sys.time() - t0, units = "secs"), 1), " s\n", sep = "")
Sys.sleep(2)
section("Iowa Environmental Mesonet: how far back each airport goes")
for (s in asos$source_id) {
  r <- attempt(paste("IEM", s, "2005"), fetch_iem(s, utc("2005-12-01 00:00:00"), utc("2005-12-08 00:00:00")))
  r2 <- attempt(paste("IEM", s, "2015"), fetch_iem(s, utc("2015-12-01 00:00:00"), utc("2015-12-08 00:00:00")))
  cat(sprintf("  %-4s reports in the first week of Dec 2005: %4d   Dec 2015: %4d\n", s, if (is.null(r)) -1 else nrow(r), if (is.null(r2)) -1 else nrow(r2)))
}
section("Iowa Environmental Mesonet: station facts")
for (net in c("RI_ASOS", "CT_ASOS", "MA_ASOS")) {
  txt <- attempt(paste("IEM network", net), http_get(sprintf("https://mesonet.agron.iastate.edu/geojson/network/%s.geojson", net)))
  Sys.sleep(1.5)
  if (is.null(txt)) next
  js <- attempt("parse", jsonlite::fromJSON(txt, simplifyVector = FALSE))
  if (is.null(js) || !length(js$features)) { cat("  ", net, ": no stations in the answer\n", sep = ""); next }
  if (net == "RI_ASOS") cat("fields: ", paste(names(js$features[[1]]$properties), collapse = ", "), "\n", sep = "")
  for (f in js$features) {
    p <- f$properties
    if (is.null(p$sid) || !(p$sid %in% asos$source_id)) next
    g <- function(k) if (is.null(p[[k]])) "-" else format(p[[k]])
    cat(sprintf("  %-4s %-30s begin %s  end %s  online %s  elev %s  tz %s\n", g("sid"), g("sname"), g("archive_begin"), g("archive_end"), g("online"), g("elevation"), g("tzname")))
  }
}

# ---------------------------------------------------------------- Kingston
section("NCEI: Kingston, U.S. Climate Reference Network")
yr <- as.integer(format(today, "%Y"))
for (f in c(st$source_id[st$network == "USCRN"], st$backup_source_id[st$network == "USCRN"])) {
  url <- sprintf("%s/%d/CRNH0203-%d-%s.txt", USCRN_URL, yr, yr, f)
  cat(url, "\n")
  txt <- attempt(paste("USCRN", f), http_get(url))
  if (is.null(txt)) next
  lines <- strsplit(txt, "\n")[[1]]
  cat("bytes: ", nchar(txt), "  lines: ", length(lines), "\nfirst line:\n", lines[1], "\n", sep = "")
  a <- parse_uscrn(txt)
  ok <- a[!is.na(a$t_calc), ]
  cat("hours with T_CALC: ", nrow(ok), "  first: ", format(min(ok$time)), "  last: ", format(max(ok$time)), " UTC\n", sep = "")
  cat("last 3 valid lines:\n"); print(tail(ok, 3), row.names = FALSE)
  save_text(paste0("uscrn_tail_", f, ".txt"), tail(lines[nchar(lines) > 20], 30))
  g <- match(as.numeric(grid), as.numeric(a$time))
  cat("of the last ", length(grid), " grid hours, T_CALC present: ", sum(!is.na(a$t_calc[g])), "\n", sep = "")
}
cat("\nyears available for Kingston 1 W (file reachable?):\n")
for (y in c(2001, 2002, 2005, 2006, 2010)) {
  r <- attempt(paste("USCRN", y), http_get(sprintf("%s/%d/CRNH0203-%d-RI_Kingston_1_W.txt", USCRN_URL, y, y), tries = 1))
  cat("  ", y, ": ", if (is.null(r)) "no" else paste(nchar(r), "bytes"), "\n", sep = "")
}

# ---------------------------------------------------------------- SCAN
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
    el <- s1$stationElements
    cat("elements (code / duration / height / unit / begin / end):\n")
    for (e in el) if (grepl("^T", e$elementCode)) cat("  ", e$elementCode, " / ", e$durationName, " / ", format(e$heightDepth), " / ", format(e$storedUnitCode),
                                                         " / ", format(e$beginDate), " / ", format(e$endDate), "\n", sep = "")
  } else cat("empty answer\n")
}
cat("\nevery SCAN site that AWDB lists for Rhode Island:\n")
txt <- attempt("AWDB RI SCAN list", http_get(paste0(AWDB_URL, "/stations?stationTriplets=", url_encode("*:RI:SCAN"), "&returnStationElements=false&activeOnly=false")))
if (!is.null(txt)) {
  for (s1 in jsonlite::fromJSON(txt, simplifyVector = FALSE))
    cat("  ", format(s1$stationTriplet), "  ", format(s1$name), "  begin ", format(s1$beginDate), "  end ", format(s1$endDate), "\n", sep = "")
}
loc <- function(t) format(as.POSIXct(t, tz = "UTC") - 5 * 3600, "%Y-%m-%d %H:%M", tz = "UTC")
asks <- list(c("TOBS", "HOURLY", "END"), c("TOBS", "HOURLY", "START"), c("TOBS:*:*", "HOURLY", "END"),
             c("TAVG", "HOURLY", "END"), c("TMAX,TMIN,TAVG,TOBS", "DAILY", "END"))
for (k in seq_along(asks)) {
  el <- asks[[k]][1]
  url <- paste0(AWDB_URL, "/data?stationTriplets=", url_encode(trip), "&elements=", url_encode(el), "&duration=", asks[[k]][2],
                "&beginDate=", url_encode(loc(from - if (asks[[k]][2] == "DAILY") 6 * 86400 else 0)), "&endDate=", url_encode(loc(to)),
                "&periodRef=", asks[[k]][3], "&returnFlags=true")
  cat(url, "\n")
  txt <- attempt(paste("AWDB", asks[[k]][2], el), http_get(url))
  if (is.null(txt)) next
  cat("bytes: ", nchar(txt), "  start: ", substr(txt, 1, 600), "\n", sep = "")
  if (k == 1) {
    save_text("awdb_hourly_tobs.json", txt)
    a <- attempt("parse", parse_awdb(txt))
    if (!is.null(a)) {
      cat("hours parsed: ", nrow(a), "\n", sep = ""); print(tail(a, 4), row.names = FALSE)
      g <- match(as.numeric(grid), as.numeric(a$time))
      cat("of the last ", length(grid), " grid hours present: ", sum(!is.na(g)), "\n", sep = "")
    }
  }
}

# ---------------------------------------------------------------- ACIS
section("RCC-ACIS: daily stations with the hour of observation")
for (sid in st$source_id[st$network == "COOP"]) {
  r <- attempt(paste("ACIS", sid), {
    params <- sprintf('{"sid":"%s","sdate":"%s","edate":"%s","elems":[{"name":"maxt","add":"t"},{"name":"mint","add":"t"}],"meta":["name","sids","ll","elev","valid_daterange"]}',
                      sid, as.character(today - 20), as.character(today))
    txt <- http_get(paste0(ACIS_URL, "/StnData"), post_json = params)
    save_text(paste0("acis_", sid, ".json"), txt)
    cat(substr(txt, 1, 700), "\n")
    d <- parse_acis_daily(txt)
    print(tail(d, 8), row.names = FALSE)
    s <- shape_daily(d, today - 20, today)
    cat("hour of observation: ", format(s$obs_hour), "  morning observer: ", s$morning, "\n", sep = "")
    print(tail(s$daily, 5), row.names = FALSE)
    TRUE })
}
section("RCC-ACIS: official daily values for the hourly stations (cross-check source)")
for (sid in st$acis_sid[st$kind == "hourly" & !is.na(st$acis_sid)]) {
  r <- attempt(paste("ACIS", sid), {
    txt <- http_get(paste0(ACIS_URL, "/StnData?sid=", sid, "&sdate=", today - 6, "&edate=", today - 1, "&elems=maxt,mint&meta=name,sids"))
    js <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
    cat(sprintf("  %-12s %-32s %s\n", sid, js$meta$name, paste(vapply(js$data, function(r) paste0(r[[2]], "/", r[[3]]), ""), collapse = "  ")))
    TRUE })
}
section("RCC-ACIS: is the Narragansett SCAN site in ACIS?")
attempt("ACIS bbox", {
  txt <- http_get(paste0(ACIS_URL, "/StnMeta?bbox=-71.85,41.32,-71.72,41.41&elems=maxt,mint&meta=name,sids,ll,valid_daterange"))
  cat(substr(txt, 1, 1500), "\n") })

section("done")
cat("finished ", format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC\n", sep = "")
