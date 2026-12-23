# pipeline.R
# From downloads to per-station results. Used by the daily update, by the
# history build and by the validation report.

load_stations <- function(root = ".") {
  st <- utils::read.csv(file.path(root, "stations.csv"), stringsAsFactors = FALSE, na.strings = "")
  st$neighbors[is.na(st$neighbors)] <- ""
  st
}

# Great-circle distance in km.
dist_km <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}

# Order in which other hourly stations are tried to fill a station's long gaps:
# the listed neighbours first, then every other hourly station by distance.
neighbour_order <- function(st, id) {
  me <- st[st$id == id, ]
  listed <- strsplit(me$neighbors, ";", fixed = TRUE)[[1]]
  others <- st[st$kind == "hourly" & st$id != id, ]
  others <- others[order(dist_km(me$lat, me$lon, others$lat, others$lon)), ]
  unique(c(listed[listed %in% others$id], others$id))
}

# ---------------------------------------------------------------------------
# Downloads for a span of EST days
# ---------------------------------------------------------------------------

# Returns list(grid, raw, extra):
#   raw   named list, one numeric vector per hourly station on `grid` (NA = no report)
#   extra for USCRN stations: hour_max, hour_min, backup, t_avg
#   notes character vector of things worth reporting
collect_hourly <- function(st, first_day, last_day) {
  grid <- hour_grid(first_day, last_day)
  from <- grid[1] - 3600; to <- grid[length(grid)] + 1800
  raw <- list(); extra <- list(); notes <- character(0)
  on_grid <- function(time, value) { out <- rep(NA_real_, length(grid)); p <- match(as.numeric(time), as.numeric(grid)); out[p[!is.na(p)]] <- value[!is.na(p)]; out }

  # every airport in one request (see fetch_iem)
  air <- which(st$kind == "hourly" & st$network == "ASOS")
  air_obs <- NULL; air_error <- NULL
  if (length(air)) {
    air_obs <- tryCatch(fetch_iem(st$source_id[air], from, to), error = function(e) { air_error <<- conditionMessage(e); NULL })
    if (is.null(air_obs)) log_msg("  airports: DOWNLOAD FAILED: ", air_error)
  }

  for (i in which(st$kind == "hourly")) {
    id <- st$id[i]
    res <- tryCatch({
      if (st$network[i] == "ASOS") {
        if (is.null(air_obs)) stop(air_error)
        obs <- air_obs[air_obs$station == st$source_id[i], ]
        log_msg("  ", id, ": ", nrow(obs), " reports from the Iowa Environmental Mesonet")
        raw[[id]] <- reports_to_hourly(obs$time, obs$temp_c, grid)
      } else if (st$network[i] == "USCRN") {
        years <- seq(as.integer(format(first_day, "%Y")), as.integer(format(as.Date(last_day) + 1, "%Y")))
        a <- fetch_uscrn(st$source_id[i], years)
        log_msg("  ", id, ": ", if (is.null(a)) 0 else sum(!is.na(a$t_calc)), " hours from NCEI (", st$source_id[i], ")")
        if (is.null(a)) a <- data.frame(time = grid[0], t_calc = numeric(0), t_avg = numeric(0), t_max = numeric(0), t_min = numeric(0))
        raw[[id]] <- on_grid(a$time, a$t_calc)
        ex <- list(hour_max = on_grid(a$time, a$t_max), hour_min = on_grid(a$time, a$t_min), t_avg = on_grid(a$time, a$t_avg))
        if (!is.na(st$backup_source_id[i])) {
          b <- fetch_uscrn(st$backup_source_id[i], years)
          log_msg("  ", id, ": ", if (is.null(b)) 0 else sum(!is.na(b$t_calc)), " hours from the backup (", st$backup_source_id[i], ")")
          if (!is.null(b)) ex$backup <- on_grid(b$time, b$t_calc)
        }
        extra[[id]] <- ex
      } else if (st$network[i] == "SCAN") {
        tz <- tryCatch({ s <- fetch_awdb_station(st$source_id[i]); if (is.null(s$dataTimeZone)) -5 else as.numeric(s$dataTimeZone) },
                       error = function(e) { notes <<- c(notes, paste0(id, ": station facts not read (", conditionMessage(e), "); clock taken as UTC-5")); -5 })
        a <- fetch_awdb_hourly(st$source_id[i], from, to, tz)
        log_msg("  ", id, ": ", nrow(a), " hours from NRCS (clock UTC", sprintf("%+g", tz), ")")
        raw[[id]] <- on_grid(a$time, a$temp_c)
      } else stop("unknown network ", st$network[i])
      TRUE
    }, error = function(e) {
      notes <<- c(notes, paste0(id, ": download failed (", conditionMessage(e), ")"))
      log_msg("  ", id, ": DOWNLOAD FAILED: ", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(res) || is.null(raw[[id]])) raw[[id]] <- rep(NA_real_, length(grid))
  }
  list(grid = grid, raw = raw, extra = extra, notes = notes)
}

# ---------------------------------------------------------------------------
# One hourly station
# ---------------------------------------------------------------------------

# Returns list(hourly = data.frame(time, temp_c, flag, rejected), daily = data.frame(...),
#              data_through = last complete day or NA)
process_hourly <- function(st, id, col) {
  nb <- neighbour_order(st, id)
  ex <- col$extra[[id]]
  cl <- clean_hourly(col$raw[[id]], backup = ex$backup, neighbours = col$raw[nb])
  daily <- daily_from_hourly(col$grid, cl$temp, cl$flag, ex$hour_max, ex$hour_min)
  done <- which(daily$complete)
  through <- if (length(done)) daily$date[max(done)] else as.Date(NA)
  list(hourly = data.frame(time = col$grid, temp_c = cl$temp, flag = cl$flag, rejected = cl$rejected,
                           stringsAsFactors = FALSE),
       daily = daily, data_through = through)
}

# Hourly temperatures for the models over first..last: no gaps allowed, so any
# hour still missing is bridged by a straight line and stays flagged "M".
model_series <- function(hourly, first, last) {
  day <- est_day(hourly$time)
  keep <- day >= first & day <= last
  h <- hourly[keep, ]
  if (nrow(h) == 0) return(NULL)
  if (anyNA(h$temp_c)) {
    if (sum(!is.na(h$temp_c)) < 2) return(NULL)
    h$temp_c <- round_c(stats::approx(seq_len(nrow(h)), h$temp_c, seq_len(nrow(h)), rule = 2)$y)
  }
  h
}

# Share of hours that are not plain measurements, in percent.
pct_filled <- function(flag) if (length(flag)) round(100 * mean(!(flag %in% c("", "B"))), 2) else NA_real_

# Season results for an hourly station. `first` is the first day of the season,
# `last` the last day to include.
season_chill_hourly <- function(p, first, last) {
  h <- model_series(p$hourly, first, last)
  if (is.null(h)) return(NULL)
  tot <- chill_totals(h$time, h$temp_c)
  list(totals = tot, pct_filled = pct_filled(h$flag), estimated = pct_filled(h$flag) > 5, hourly = h)
}

season_heat_hourly <- function(p, first, last) {
  h <- model_series(p$hourly, first, last)
  if (is.null(h)) return(NULL)
  d <- p$daily[p$daily$date >= first & p$daily$date <= last, ]
  gdh_day <- as.numeric(tapply(gdh_units(h$temp_c), factor(est_day(h$time), levels = as.character(d$date)), sum))
  tot <- heat_totals(d$date, c_to_f(d$tmin_c), c_to_f(d$tmax_c), gdh_day)
  tot$tmax_f <- round(c_to_f(d$tmax_c), 1); tot$tmin_f <- round(c_to_f(d$tmin_c), 1)
  list(totals = tot, pct_filled = pct_filled(h$flag), estimated = pct_filled(h$flag) > 5, hourly = h)
}

# ---------------------------------------------------------------------------
# One daily station (one high and one low a day)
# ---------------------------------------------------------------------------

# Put highs and lows on the day they happened. A morning observer's high was
# reached the afternoon before, so it moves back one day; the low stays.
# Returns date, tmax_f, tmin_f, estimated (TRUE where a value was interpolated).
shape_daily <- function(d, first_day, last_day) {
  obs <- c(d$obs_hour_max, d$obs_hour_min)
  obs <- obs[!is.na(obs) & obs >= 0 & obs <= 24]
  obs_hour <- if (length(obs)) as.numeric(names(sort(table(obs), decreasing = TRUE))[1]) else NA_real_
  morning <- is.na(obs_hour) || obs_hour <= 12
  days <- seq(as.Date(first_day), as.Date(last_day), by = "day")
  tmin <- d$tmin_f[match(days, d$date)]
  tmax <- d$tmax_f[match(days + if (morning) 1 else 0, d$date)]
  have <- !is.na(tmin) & !is.na(tmax)
  if (!any(have)) return(list(daily = NULL, obs_hour = obs_hour, morning = morning))
  keep <- seq(min(which(have)), max(which(have)))
  out <- data.frame(date = days[keep], tmax_f = tmax[keep], tmin_f = tmin[keep], stringsAsFactors = FALSE)
  out$estimated <- is.na(out$tmax_f) | is.na(out$tmin_f)
  for (v in c("tmax_f", "tmin_f")) {
    if (anyNA(out[[v]])) out[[v]] <- stats::approx(seq_len(nrow(out)), out[[v]], seq_len(nrow(out)), rule = 2)$y
  }
  swap <- out$tmin_f > out$tmax_f            # can happen after moving the high back a day
  if (any(swap)) { m <- (out$tmin_f[swap] + out$tmax_f[swap]) / 2; out$tmin_f[swap] <- m; out$tmax_f[swap] <- m; out$estimated[swap] <- TRUE }
  list(daily = out, obs_hour = obs_hour, morning = morning)
}

# Hourly curve rebuilt from the daily values (Linvill 1990), as a data frame
# with one row per hour: date, hour (0-23), temp_c.
estimated_hours <- function(daily, latitude) {
  m <- hourly_from_daily(round_c(f_to_c(daily$tmin_f)), round_c(f_to_c(daily$tmax_f)),
                         as.POSIXlt(daily$date)$yday + 1, latitude)
  data.frame(date = rep(daily$date, each = 24), hour = rep(0:23, times = nrow(daily)),
             temp_c = round_c(as.numeric(t(m))), stringsAsFactors = FALSE)
}

# Chill totals from an estimated hourly curve (days are the rows of `daily`).
chill_totals_estimated <- function(daily, latitude) {
  eh <- estimated_hours(daily, latitude)
  f <- factor(as.character(eh$date), levels = as.character(daily$date))
  dsum <- function(x) as.numeric(tapply(x, f, sum))
  utah <- cumsum(dsum(utah_units(eh$temp_c)))
  nc <- cumsum(dsum(nc_units(eh$temp_c)))
  list(totals = data.frame(
    date = daily$date,
    cp = cumsum(dsum(dynamic_portions(eh$temp_c))),
    ch = cumsum(dsum(chill_hours_0_72(eh$temp_c))),
    ch45 = cumsum(dsum(chill_hours_below_72(eh$temp_c))),
    utah = utah, utah_neg = from_most_negative(utah),
    putah = cumsum(positive_utah_daily(eh$temp_c, as.character(eh$date))),
    nc = nc, nc_neg = from_most_negative(nc), stringsAsFactors = FALSE),
    gdh_day = dsum(gdh_units(eh$temp_c)), hours = eh)
}
