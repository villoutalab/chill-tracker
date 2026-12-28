# update.R
# The work shared by the daily update and the history build: download a span
# of days for every station, clean it, and turn it into season totals. Also
# the checks that must pass before anything is published.

CODE_VERSION <- function() {
  v <- Sys.getenv("GITHUB_SHA", "")
  if (nzchar(v)) substr(v, 1, 7) else "local"
}

# Download and clean every station for the EST days first_day..last_day.
# `collect` and `fetch_daily` can be replaced in tests.
compute_stations <- function(st, first_day, last_day, collect = collect_hourly, fetch_daily = fetch_acis_daily) {
  first_day <- as.Date(first_day); last_day <- as.Date(last_day)
  col <- collect(st, first_day, last_day)
  res <- list(); notes <- col$notes; failed <- col$failed
  for (id in st$id[st$kind == "hourly"]) {
    p <- process_hourly(st, id, col)
    res[[id]] <- list(kind = "hourly", p = p, data_through = p$data_through)
  }
  for (i in which(st$kind == "daily")) {
    id <- st$id[i]
    s <- tryCatch({
      d <- fetch_daily(st$source_id[i], first_day - 1, last_day + 1)
      shape_daily(d, first_day, last_day, daily_reference(st, i, res))
    }, error = function(e) { notes <<- c(notes, paste0(id, ": download failed (", substr(conditionMessage(e), 1, 160), ")")); failed <<- c(failed, id); NULL })
    through <- if (is.null(s) || is.null(s$daily)) as.Date(NA) else max(s$daily$date)
    res[[id]] <- list(kind = "daily", d = if (is.null(s)) NULL else s$daily, obs_hour = if (is.null(s)) NA else s$obs_hour,
                      morning = if (is.null(s)) NA else s$morning, late_share = if (is.null(s)) NA else s$late_share,
                      basis = if (is.null(s)) NA else s$basis, months = if (is.null(s)) NULL else s$months, data_through = through)
    if (!is.null(s) && !is.null(s$daily)) {
      m <- s$months
      log_msg("  ", id, ": ", nrow(s$daily), " days from RCC-ACIS; highs taken a day late on ", round(100 * s$late_share), "% of days (",
              s$basis, "; hour of reading on file: ", format(s$obs_hour), ")",
              if (!is.null(m)) paste0("; months a day late ", sum(m$late & m$decided), ", same day ", sum(!m$late & m$decided), ", undecided ", sum(!m$decided)))
    }
  }
  list(res = res, grid = col$grid, notes = notes, failed = failed, shaky = col$shaky, first_day = first_day, last_day = last_day)
}

# One station, one season. Returns NULL when the station has nothing for it.
# list(totals, pct_filled, estimated, note, hourly (hourly stations), daily)
station_season <- function(st_row, r, family, label, upto) {
  start <- if (family == "chill") chill_season_start(label) else heat_season_start(label)
  end <- min(if (family == "chill") chill_season_end(label) else heat_season_end(label), as.Date(upto))
  if (is.na(r$data_through) || r$data_through < start) return(NULL)
  last <- min(end, r$data_through)
  if (r$kind == "hourly") {
    out <- if (family == "chill") season_chill_hourly(r$p, start, last) else season_heat_hourly(r$p, start, last)
    if (is.null(out)) return(NULL)
    d <- r$p$daily[r$p$daily$date >= start & r$p$daily$date <= last, ]
    out$daily <- d
    out$incomplete_days <- d$date[!d$complete]
    out$note <- ""
    out$kind_note <- "measured"
    return(out)
  }
  d <- r$d[r$d$date >= start & r$d$date <= last, ]
  if (is.null(d) || nrow(d) < 2) return(NULL)
  est <- chill_totals_estimated(d, st_row$lat)
  pct <- round(100 * mean(d$estimated), 2)
  note <- if (min(d$date) > start) paste0("counted from ", format(min(d$date), "%b %d, %Y"), ", the first day with readings") else ""
  if (family == "chill") {
    list(totals = est$totals, pct_filled = pct, estimated = TRUE, note = note, daily = d,
         incomplete_days = d$date[d$estimated], kind_note = "estimated from daily highs and lows")
  } else {
    tot <- heat_totals(d$date, d$tmin_f, d$tmax_f, est$gdh_day)
    tot$tmax_f <- d$tmax_f; tot$tmin_f <- d$tmin_f
    list(totals = tot, pct_filled = pct, estimated = pct > 5, note = note, daily = d,
         incomplete_days = d$date[d$estimated], kind_note = "degree days measured; degree hours estimated")
  }
}

# ---------------------------------------------------------------------------
# Checks
# ---------------------------------------------------------------------------

# The same hours through the reference packages, where they are installed.
# Returns a data frame of the largest differences; `ok` is FALSE if any is too big.
engine_check <- function(hourly_list, tol = 1e-6) {
  if (!requireNamespace("chillR", quietly = TRUE)) return(list(ran = FALSE, ok = TRUE, table = NULL))
  rows <- list()
  for (id in names(hourly_list)) {
    t <- hourly_list[[id]]$temp_c
    if (is.null(t) || length(t) < 48 || anyNA(t)) next
    nc_df <- data.frame(lower = c(-1000, NC_UPPER), upper = c(NC_UPPER, 1000), weight = NC_WEIGHT)
    d <- c(cp = max(abs(cumsum(dynamic_portions(t)) - chillR::Dynamic_Model(t))),
           ch = max(abs(cumsum(chill_hours_0_72(t)) - chillR::Chilling_Hours(t))),
           utah = max(abs(cumsum(utah_units(t)) - chillR::Utah_Model(t))),
           nc = max(abs(cumsum(nc_units(t)) - chillR::step_model(t, df = nc_df))),
           gdh = max(abs(cumsum(gdh_units(t)) - chillR::GDH(t))))
    rows[[id]] <- data.frame(id = id, hours = length(t), t(d), stringsAsFactors = FALSE)
  }
  tab <- do.call(rbind, rows)
  ok <- is.null(tab) || all(as.matrix(tab[, c("cp", "ch", "utah", "nc", "gdh")]) < tol)
  list(ran = TRUE, ok = ok, table = tab, version = as.character(utils::packageVersion("chillR")))
}

# Our daily highs and lows against the official daily values in RCC-ACIS for
# the same station and days. A wrong station, wrong units or a slipped clock
# shows up here as a large or one-sided difference.
#
# Each official value says at which hour it was read. Airports and the SCAN
# site are read at midnight (0, 23 or 24). Kingston's newest days arrive first
# as a 7 o'clock morning reading and are replaced by midnight values some days
# later (seen 2026-12-23). A morning reading's high was reached the afternoon
# before, so it is compared with our previous day, and its low is left out:
# it covers the night before as well. `morning_rows` counts those values.
source_match <- function(st, res, last_day, days = 30, fetch = fetch_acis_daily) {
  rows <- list()
  last_day <- as.Date(last_day)
  for (i in which(st$kind == "hourly" & !is.na(st$acis_sid))) {
    id <- st$id[i]
    row <- data.frame(id = id, n = 0L, morning_rows = 0L, tmax_bias = NA_real_, tmax_mad = NA_real_,
                      tmin_bias = NA_real_, tmin_mad = NA_real_, worst = NA_real_, stringsAsFactors = FALSE)
    ours <- res[[id]]$p$daily
    ours <- ours[ours$complete & ours$date > last_day - days & ours$date <= last_day, ]
    off <- tryCatch(fetch(st$acis_sid[i], last_day - days, last_day + 1), error = function(e) NULL)
    if (!is.null(off) && nrow(off) > 0 && nrow(ours) > 0) {
      hour <- if (is.null(off$obs_hour_max)) rep(NA_real_, nrow(off)) else off$obs_hour_max
      morning <- !is.na(hour) & hour >= 1 & hour <= 12
      own <- ifelse(morning, NA, off$tmax_f)[match(ours$date, off$date)]
      after <- ifelse(morning, off$tmax_f, NA)[match(ours$date + 1, off$date)]
      dx <- c_to_f(ours$tmax_c) - ifelse(is.na(own), after, own)
      dn <- c_to_f(ours$tmin_c) - ifelse(morning, NA, off$tmin_f)[match(ours$date, off$date)]
      row$morning_rows <- sum(is.na(own) & !is.na(after))
      dx <- dx[!is.na(dx)]; dn <- dn[!is.na(dn)]
      row$n <- length(dx)
      if (length(dx)) { row$tmax_bias <- round(mean(dx), 2); row$tmax_mad <- round(stats::median(abs(dx)), 2) }
      if (length(dn)) { row$tmin_bias <- round(mean(dn), 2); row$tmin_mad <- round(stats::median(abs(dn)), 2) }
      if (length(dx) + length(dn)) row$worst <- round(max(abs(c(dx, dn))), 1)
    }
    rows[[id]] <- row
  }
  do.call(rbind, rows)
}

# What the comparison means for publishing. Returns list(problems, warnings):
# a problem stops the update, a warning is only recorded.
judge_source_match <- function(sm) {
  out <- list(problems = character(0), warnings = character(0))
  if (is.null(sm)) return(out)
  ok <- sm[sm$n >= 10 & !is.na(sm$tmax_mad) & !is.na(sm$tmin_mad), ]
  if (nrow(ok) >= 3) {
    if (stats::median(ok$tmax_mad) > 2 || stats::median(ok$tmin_mad) > 2)
      out$problems <- c(out$problems, "our daily highs and lows are far from the official ones at most stations")
  }
  far <- ok$id[ok$tmax_mad > 3 | ok$tmin_mad > 3]
  if (length(far)) out$warnings <- c(out$warnings, paste0("daily highs or lows far from the official record at: ", paste(far, collapse = ", ")))
  out
}

# ---------------------------------------------------------------------------
# Finished seasons: putting them on file
# ---------------------------------------------------------------------------

# A season goes on file two weeks after its last day, when late data are in. A
# station whose record does not reach the last day by then (its sensor is
# silent, its observer late) gets more time, because a gap can be filled once it
# reports again. After that what is there is filed, or that there is nothing.
GRACE_DAYS <- 14
PATIENCE_DAYS <- 45

# Stations that have no entry yet for this season.
unfiled <- function(store, st, family, label)
  setdiff(st$id, store$seasons$id[store$seasons$family == family & store$seasons$season == label])

# File one finished season for every station that lacks it, from the stations
# computed in `cs`. A failed download is not "no data": that station is asked
# again at the next run.
file_season <- function(store, st, cs, family, label, as_of, redo = FALSE) {
  end <- if (family == "chill") chill_season_end(label) else heat_season_end(label)
  waited <- as.integer(as.Date(as_of) - end)
  if (waited < GRACE_DAYS) return(store)
  todo <- if (redo) st$id else unfiled(store, st, family, label)
  for (i in which(st$id %in% todo)) {
    id <- st$id[i]
    if (id %in% cs$failed) next
    x <- station_season(st[i, ], cs$res[[id]], family, label, end)
    whole <- !is.null(x) && max(x$totals$date) == end && !(id %in% cs$shaky)
    if (!whole && waited < PATIENCE_DAYS) next
    if (is.null(x)) { store <- store_absent(store, id, family, label); next }
    if (isTRUE(x$pct_filled > TOO_INCOMPLETE)) {            # mostly estimates: not worth showing
      store <- store_absent(store, id, family, label, sprintf("too incomplete (%.0f%% filled in)", x$pct_filled)); next
    }
    store <- store_season(store, id, family, label, x$totals, x$pct_filled, x$note)
  }
  store
}

# Seasons that are over on `as_of` (with a grace period for late data) and that
# fall inside the block year: the chill season that ended that spring and the
# heat season of that calendar year.
finished_seasons_of_year <- function(year, as_of, grace = GRACE_DAYS) {
  out <- list()
  c_label <- sprintf("%d-%02d", year - 1, year %% 100)
  if (chill_season_end(c_label) + grace <= as_of) out[[length(out) + 1]] <- list(family = "chill", label = c_label)
  h_label <- as.character(year)
  if (heat_season_end(h_label) + grace <= as_of) out[[length(out) + 1]] <- list(family = "heat", label = h_label)
  out
}

# Compute one block year and add its finished seasons to the store.
build_history_year <- function(store, st, year, as_of, collect = collect_hourly, fetch_daily = fetch_acis_daily, redo = FALSE) {
  todo <- finished_seasons_of_year(year, as_of)
  if (!redo) {
    todo <- Filter(function(s) length(unfiled(store, st, s$family, s$label)) > 0, todo)
  }
  if (length(todo) == 0) return(store)
  first <- min(as.Date(vapply(todo, function(s) as.character(if (s$family == "chill") chill_season_start(s$label) else heat_season_start(s$label)), ""))) - 4
  last <- max(as.Date(vapply(todo, function(s) as.character(if (s$family == "chill") chill_season_end(s$label) else heat_season_end(s$label)), ""))) + 1
  log_msg("history: block ", year, " (", format(first), " to ", format(last), "), seasons: ", paste(vapply(todo, function(s) paste(s$family, s$label), ""), collapse = ", "))
  cs <- compute_stations(st, first, last, collect, fetch_daily)
  if (length(cs$failed)) log_msg("  not stored, to be asked for again (download failed): ", paste(cs$failed, collapse = ", "))
  for (s in todo) store <- file_season(store, st, cs, s$family, s$label, as_of, redo)
  store
}

# The season before the ones on show should be on file by now. It is not when no
# update ran for weeks around a season's end. Then fetch that one block year,
# which files what is missing. Given up five months after the season's end.
overdue_block <- function(store, st, as_of) {
  y <- as.integer(format(as.Date(as_of), "%Y"))
  for (year in c(y, y - 1)) for (s in finished_seasons_of_year(year, as_of)) {
    shown <- if (s$family == "chill") chill_season_shown(as.Date(as_of) - 1) else heat_season_shown(as.Date(as_of) - 1)
    end <- if (s$family == "chill") chill_season_end(s$label) else heat_season_end(s$label)
    if (s$label != shown && as.integer(as.Date(as_of) - end) <= 150 && length(unfiled(store, st, s$family, s$label))) return(year)
  }
  NA_integer_
}
