# mock_sources.R
# Stand-ins for the downloads, so the whole pipeline can be run without a
# network. The "weather" is a fixed function of the hour: the same call always
# returns the same numbers.

mock_temp <- function(time, offset = 0) {
  k <- as.numeric(time) / 3600
  doy <- as.POSIXlt(time, tz = "UTC")$yday
  hour_est <- (k - 5) %% 24
  annual <- 10.5 - 12 * cos(2 * pi * (doy - 25) / 365.25)
  diurnal <- 4.5 * sin(2 * pi * (hour_est - 9) / 24)
  weather <- 3.0 * sin(2 * pi * k / (24 * 2.3)) + 2.5 * sin(2 * pi * k / (24 * 5.1) + 1) +
    2.0 * sin(2 * pi * k / (24 * 11.7) + 2) + 1.5 * sin(2 * pi * k / (24 * 23) + 3)
  jitter <- ((sin(k * 12.9898) * 43758.5453) %% 1) - 0.5
  round(annual + diurnal + weather + 0.6 * jitter + offset, 1)
}

mock_hash <- function(k, salt) ((sin((k + salt * 1000.7) * 78.233) * 12345.678) %% 1)

mock_collect <- function(st, first_day, last_day) {
  grid <- hour_grid(first_day, last_day)
  k <- as.numeric(grid) / 3600
  raw <- list(); extra <- list()
  hourly <- st[st$kind == "hourly", ]
  for (j in seq_len(nrow(hourly))) {
    id <- hourly$id[j]
    x <- mock_temp(grid, offset = (j - 6) * 0.4)
    x[mock_hash(k, j) < 0.01] <- NA                                   # scattered single hours
    if (id == "westerly") x[est_day(grid) %in% (as.Date("2026-11-10") + 0:1)] <- NA   # a two-day outage
    if (id == "smithfield") x[grid < as.POSIXct("2021-04-01", tz = "UTC")] <- NA      # a young station
    if (id == "narragansett") x[grid < as.POSIXct("2018-08-15", tz = "UTC")] <- NA
    raw[[id]] <- x
    if (hourly$network[j] == "USCRN") {
      full <- mock_temp(grid, offset = (j - 6) * 0.4)
      extra[[id]] <- list(hour_max = ifelse(is.na(x), NA, full + 0.4), hour_min = ifelse(is.na(x), NA, full - 0.4),
                          t_avg = ifelse(is.na(x), NA, full), backup = mock_temp(grid, offset = (j - 6) * 0.4 + 0.3))
    }
  }
  list(grid = grid, raw = raw, extra = extra, notes = character(0), failed = character(0))
}

# A morning observer: the high written on day D was reached on D - 1.
mock_daily <- function(sid, from_day, to_day) {
  days <- seq(as.Date(from_day), as.Date(to_day), by = "day")
  off <- if (grepl("375270", sid)) -1.5 else -0.5
  grid <- hour_grid(min(days) - 1, max(days))
  d <- daily_from_hourly(grid, mock_temp(grid, offset = off), rep("", length(grid)))
  tmax <- round(c_to_f(d$tmax_c)); tmin <- round(c_to_f(d$tmin_c))
  out <- data.frame(date = days, tmax_f = tmax[match(days - 1, d$date)], tmin_f = tmin[match(days, d$date)],
                    obs_hour_max = 7, obs_hour_min = 7)
  if (grepl("375270", sid)) {                                         # North Foster: no readings for 14 months
    gap <- out$date >= as.Date("2025-07-05") & out$date <= as.Date("2026-09-12")
    out$tmax_f[gap] <- NA; out$tmin_f[gap] <- NA
  }
  out
}
