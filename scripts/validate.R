# validate.R
# The measurements behind the validation report (build plan, Part 4). Each
# section downloads what it needs, prints a readable account and writes its
# tables to OUT_DIR. Nothing here is published to growers.
#
# Usage: Rscript scripts/validate.R OUT_DIR [section ...]
# Sections:
#   quality   how complete each station's finished seasons are (reads history/)
#   hand      ten station-days laid out hour by hour, to check by hand
#   clock     do the SCAN site's time stamps agree with its neighbours' clocks?
#   estimate  how well chill estimated from one high and one low a day matches
#             chill measured hour by hour, at Kingston and Providence
# Name sections after OUT_DIR, or list them on the first line of
# scripts/validate.sections, to run only those.
# CHILL_TODAY=YYYY-MM-DD makes the run behave as if it were that day (for tests).

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else "out"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
picked <- args[-1]
if (!length(picked) && file.exists("scripts/validate.sections")) picked <- strsplit(trimws(readLines("scripts/validate.sections", n = 1, warn = FALSE)), "[ ,]+")[[1]]
want <- function(name) !length(picked) || "all" %in% picked || name %in% picked
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R", "history.R", "update.R")) source(file.path("R", f))
cache <- file.path(tempdir(), "uscrn"); dir.create(cache, showWarnings = FALSE)
options(chill.iem_pause = 30, chill.cache_dir = cache, width = 200)

st <- load_stations()
today <- if (nzchar(Sys.getenv("CHILL_TODAY"))) as.Date(Sys.getenv("CHILL_TODAY")) else est_today()
last_day <- today - 1
t_start <- Sys.time()
section <- function(x) {
  cat("\n==================== ", x, " ====================  [", round(as.numeric(Sys.time() - t_start, units = "secs")), " s]\n", sep = "")
  flush(stdout())
}
attempt <- function(label, expr) {
  res <- tryCatch(expr, error = function(e) { cat("FAILED: ", label, ": ", conditionMessage(e), "\n", sep = ""); NULL })
  flush(stdout())
  invisible(res)
}
save_csv <- function(name, df) utils::write.csv(df, file.path(out, name), row.names = FALSE)
on_grid <- function(grid, time, value) { v <- rep(NA_real_, length(grid)); p <- match(as.numeric(time), as.numeric(grid)); v[p[!is.na(p)]] <- value[!is.na(p)]; v }
smax <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
smin <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)

cat("R: ", R.version.string, "\n", sep = "")
cat("Validation as of ", format(today), " (data through ", format(last_day), "), code ", CODE_VERSION(), "\n", sep = "")
cat("Reference packages here: ", paste(vapply(c("chillR", "degday", "ChillModels"), function(p)
  paste(p, if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "not installed"), ""), collapse = "; "), "\n", sep = "")

# ----------------------------------------------------------------- quality
if (want("quality")) attempt("quality", {
  section("Data quality: finished seasons in the history")
  s <- read_season_table("history")
  if (!nrow(s)) cat("the history is empty\n") else {
    cat("Per station: of its last ", HISTORY_SEASONS, " finished seasons, how many can feed a normal (complete, at most ", USABLE_MAX_FILLED,
        "% filled in), how many are shown but not used,\nhow many are missing, and the median share of hours filled in. A normal needs 10.\n", sep = "")
    rows <- list()
    for (fam in c("chill", "heat")) for (id in st$id) {
      x <- s[s$id == id & s$family == fam, ]
      x <- utils::tail(x[order(x$season), ], HISTORY_SEASONS)
      if (!nrow(x)) next
      shown <- x$days > 0
      rows[[length(rows) + 1]] <- data.frame(family = fam, id = id, seasons = nrow(x), usable = sum(x$usable), shown_not_used = sum(shown & !x$usable),
        missing = sum(!shown), median_filled_pct = if (any(shown)) round(stats::median(x$pct_filled[shown]), 2) else NA_real_,
        worst_filled_pct = if (any(shown)) round(max(x$pct_filled[shown]), 1) else NA_real_,
        first = min(x$season), last = max(x$season), normal = if (sum(x$usable) >= 10) "yes" else "no", stringsAsFactors = FALSE)
    }
    tab <- do.call(rbind, rows)
    print(tab, row.names = FALSE)
    save_csv("quality_seasons.csv", tab)
    odd <- s[s$days > 0 & !s$usable, c("id", "family", "season", "days", "pct_filled", "note")]
    cat("\nSeasons shown but not used for a normal:\n"); print(odd[order(odd$id, odd$family, odd$season), ], row.names = FALSE)
    gone <- s[s$days == 0 & s$note != "no data", c("id", "family", "season", "note")]
    cat("\nSeasons dropped as too incomplete:\n"); print(gone[order(gone$id, gone$family, gone$season), ], row.names = FALSE)
  }
})

# ----------------------------------------------------------------- hand
if (want("hand")) attempt("hand", {
  section("Ten station-days laid out hour by hour")
  cat("For each day: the 24 hourly temperatures the tracker used, its high and low, the official high and low from RCC-ACIS,\n",
      "and that day's count under the rules that can be applied by hand. Flags: . measured, I interpolated, N from a neighbour, B Kingston backup, M missing.\n", sep = "")
  cs <- compute_stations(st, last_day - 11, last_day)
  rows <- list()
  for (id in c("kingston", "providence", "westerly", "narragansett", "worcester")) for (back in c(2, 9)) {
    d <- last_day - back
    i <- match(id, st$id); r <- cs$res[[id]]
    h <- r$p$hourly[est_day(r$p$hourly$time) == d, ]
    dd <- r$p$daily[r$p$daily$date == d, ]
    if (nrow(h) != 24 || anyNA(h$temp_c)) { cat("\n", id, " ", format(d), ": not complete, skipped\n", sep = ""); next }
    off <- if (is.na(st$acis_sid[i])) NULL else tryCatch(fetch_acis_daily(st$acis_sid[i], d - 1, d + 1), error = function(e) NULL)
    show <- function(dt) { row <- if (is.null(off)) NULL else off[off$date == dt, ]
      if (is.null(row) || !nrow(row)) "none" else paste0(row$tmax_f, " / ", row$tmin_f, " (read at hour ", row$obs_hour_max, ")") }
    cat("\n", st$map_name[i], ", ", format(d, "%a %b %d, %Y"), "\n", sep = "")
    cat("  hour ending (EST): ", sprintf("%5d", est_hour(h$time)), "\n", sep = "")
    cat("  temperature (F):   ", sprintf("%5.1f", c_to_f(h$temp_c)), "\n", sep = "")
    cat("  temperature (C):   ", sprintf("%5.1f", h$temp_c), "\n", sep = "")
    cat("  flag:              ", sprintf("%5s", ifelse(h$flag == "", ".", h$flag)), "\n", sep = "")
    cat("  tracker's high / low: ", sprintf("%.1f / %.1f F", c_to_f(dd$tmax_c), c_to_f(dd$tmin_c)),
        if (st$network[i] == "USCRN") "  (Kingston: from the highest and lowest reading within each hour)" else "", "\n", sep = "")
    cat("  official high / low for this date: ", show(d), ";  for the next date: ", show(d + 1), "\n", sep = "")
    cat("  this day by the rules: chill hours 32 to 45 F: ", sum(chill_hours_0_72(h$temp_c)), ";  hours at or below 45 F: ", sum(chill_hours_below_72(h$temp_c)),
        ";  Utah units: ", sum(utah_units(h$temp_c)), ";  North Carolina units: ", sum(nc_units(h$temp_c)),
        ";  growing degree hours: ", round(sum(gdh_units(h$temp_c)), 1), "\n", sep = "")
    rows[[length(rows) + 1]] <- data.frame(station = id, date = d, hour_ending_est = est_hour(h$time), temp_c = h$temp_c, temp_f = round(c_to_f(h$temp_c), 1),
      flag = h$flag, chill_hour_32_45 = chill_hours_0_72(h$temp_c), hour_at_or_below_45 = chill_hours_below_72(h$temp_c),
      utah_unit = utah_units(h$temp_c), nc_unit = nc_units(h$temp_c), gdh = round(gdh_units(h$temp_c), 2), stringsAsFactors = FALSE)
  }
  if (length(rows)) save_csv("hand_station_days.csv", do.call(rbind, rows))
})

# ----------------------------------------------------------------- clock
if (want("clock")) attempt("clock", {
  section("Clock check: do the SCAN site's hours line up with its neighbours'?")
  cat("If one station's stamps were an hour off (for example on daylight time in summer), its hour-to-hour temperature changes\n",
      "would line up best with a neighbour's when shifted by one hour. The table gives the correlation of hourly changes at each shift;\n",
      "the largest value should sit at shift 0, in winter and in summer. Kingston against Westerly is the yardstick: both clocks are certain.\n", sep = "")
  y <- as.integer(format(last_day, "%Y")); m <- as.integer(format(last_day, "%m"))
  jan <- if (m > 1) y else y - 1; jul <- if (m > 7) y else y - 1
  spans <- list(January = c(sprintf("%d-01-01", jan), sprintf("%d-01-31", jan)), July = c(sprintf("%d-07-01", jul), sprintf("%d-07-31", jul)))
  first <- min(as.Date(unlist(spans))); last <- max(as.Date(unlist(spans)))
  wst <- fetch_iem("WST", hour_grid(first, first)[1] - 7200, utils::tail(hour_grid(last, last), 1) + 3600)
  scan <- fetch_awdb_hourly(st$source_id[st$network == "SCAN"], hour_grid(first, first)[1] - 7200, utils::tail(hour_grid(last, last), 1) + 3600)
  king <- fetch_uscrn(st$source_id[st$network == "USCRN"], unique(c(jan, jul)))
  lag_cor <- function(a, b, lags = -3:3) vapply(lags, function(L) {
    da <- diff(a); db <- diff(b); n <- length(da)
    i <- seq_len(n); j <- i + L; ok <- j >= 1 & j <= n
    stats::cor(da[i[ok]], db[j[ok]], use = "pairwise.complete.obs") }, 0)
  rows <- list()
  for (nm in names(spans)) {
    g <- hour_grid(spans[[nm]][1], spans[[nm]][2])
    series <- list(scan = on_grid(g, scan$time, scan$temp_c), westerly = reports_to_hourly(wst$time, wst$temp_c, g), kingston = on_grid(g, king$time, king$t_calc))
    cat("\n", nm, " ", substr(spans[[nm]][1], 1, 4), ": hours with a value: ", paste0(names(series), " ", vapply(series, function(v) sum(!is.na(v)), 0L), collapse = ", "), " of ", length(g), "\n", sep = "")
    for (pair in list(c("scan", "westerly"), c("scan", "kingston"), c("kingston", "westerly"))) {
      r <- lag_cor(series[[pair[1]]], series[[pair[2]]])
      cat(sprintf("  %-9s against %-9s shift -3..+3 h: %s   best at shift %+d\n", pair[1], pair[2], paste(sprintf("%5.2f", r), collapse = " "), (-3:3)[which.max(r)]))
      rows[[length(rows) + 1]] <- data.frame(month = paste(nm, substr(spans[[nm]][1], 1, 4)), a = pair[1], b = pair[2], shift_h = -3:3, correlation = round(r, 3), stringsAsFactors = FALSE)
    }
  }
  save_csv("clock_check.csv", do.call(rbind, rows))
})

# ----------------------------------------------------------------- estimate
if (want("estimate")) attempt("estimate", {
  section("Chill from one high and one low a day, against chill measured hour by hour")
  cat("At Kingston and Providence the hourly record gives the measured totals. From the same record we take what a daily station would report,\n",
      "one high and one low a day in whole degrees F, rebuild hourly temperatures from them (Linvill 1990) and compute the same models.\n",
      "Two kinds of daily station: read at midnight (calendar day), and read at 7 in the morning like North Foster and West Thompson Lake,\n",
      "where the high written down belongs to the afternoon before and is moved back a day, as the tracker does.\n", sep = "")
  first_year <- as.integer(format(last_day, "%Y")) - 22
  first_day <- as.Date(sprintf("%d-08-28", first_year))
  grid <- hour_grid(first_day, last_day)
  day <- est_day(grid)

  build <- function(id, temp, hour_max = NULL, hour_min = NULL) {
    cl <- clean_hourly(temp)                              # the tracker's checks, and gaps of up to three hours
    t <- cl$temp; flag <- cl$flag
    hi <- if (is.null(hour_max)) t else ifelse(flag == "" & !is.na(hour_max), hour_max, t)
    lo <- if (is.null(hour_min)) t else ifelse(flag == "" & !is.na(hour_min), hour_min, t)
    cal <- daily_from_hourly(grid, t, flag, hour_max, hour_min)
    midnight <- data.frame(date = cal$date, tmax_f = ifelse(cal$complete, round(c_to_f(cal$tmax_c)), NA), tmin_f = ifelse(cal$complete, round(c_to_f(cal$tmin_c)), NA),
                           obs_hour_max = 24, obs_hour_min = 24)
    # the same thermometers read at 7:00: the 24 hours that end then
    obs_day <- as.Date(as.POSIXct(grid, tz = "UTC") + EST_OFFSET_S - 7 * 3600 - 1, tz = "UTC") + 1
    f <- factor(as.character(obs_day), levels = as.character(unique(obs_day)))
    enough <- as.integer(tapply(!is.na(t), f, sum)) >= QC$day_min_hours
    morning <- data.frame(date = unique(obs_day), tmax_f = ifelse(enough, round(c_to_f(as.numeric(tapply(hi, f, smax)))), NA),
                          tmin_f = ifelse(enough, round(c_to_f(as.numeric(tapply(lo, f, smin)))), NA), obs_hour_max = 7, obs_hour_min = 7)
    list(id = id, lat = st$lat[st$id == id], temp = t, flag = flag, cal = cal, midnight = midnight, morning = morning)
  }

  cat("\ndownloading Kingston, ", first_year, " to now\n", sep = "")
  k <- fetch_uscrn(st$source_id[st$id == "kingston"], seq(first_year, as.integer(format(last_day + 1, "%Y"))))
  cat("downloading Providence, ", first_year, " to now, in one request\n", sep = ""); flush(stdout())
  options(chill.timeout = 900)
  p <- fetch_iem(st$source_id[st$id == "providence"], grid[1] - 3600, utils::tail(grid, 1) + 1800)
  options(chill.timeout = 180)
  cat("Kingston: ", sum(!is.na(k$t_calc)), " hours; Providence: ", nrow(p), " reports\n", sep = "")
  stations <- list(build("kingston", on_grid(grid, k$time, k$t_calc), on_grid(grid, k$time, k$t_max), on_grid(grid, k$time, k$t_min)),
                   build("providence", reports_to_hourly(p$time, p$temp_c, grid)))
  rm(k, p)

  # the daily-station method on a span of days; NULL when too little is there
  from_daily <- function(d, start, end, lat) {
    s <- shape_daily(d[d$date >= start - 1 & d$date <= end + 1, ], start, end)
    if (is.null(s$daily) || s$daily$date[1] != start || nrow(s$daily) < as.integer(end - start) - 2) return(NULL)
    list(chill = chill_totals_estimated(s$daily, lat), daily = s$daily)
  }
  reach <- function(dates, cum, level) { i <- which(cum >= level); if (length(i)) dates[i[1]] else as.Date(NA) }
  LEVELS <- list(cp = c(20, 40, 60), ch = c(300, 600, 900))

  seasons <- list(); timing <- list()
  for (x in stations) {
    for (y in seq(first_year, as.integer(format(last_day, "%Y")))) {
      # ---- chill season that starts in September of year y
      label <- sprintf("%d-%02d", y, (y + 1) %% 100)
      start <- chill_season_start(label); end <- min(chill_season_end(label), last_day)
      if (start >= first_day + 4 && end - start >= 60) {
        keep <- day >= start & day <= end
        t <- x$temp[keep]; g <- grid[keep]
        missing <- round(100 * mean(is.na(t)), 2)
        a <- from_daily(x$midnight, start, end, x$lat); b <- from_daily(x$morning, start, end, x$lat)
        if (missing <= 2 && !is.null(a) && !is.null(b)) {
          if (anyNA(t)) t <- round_c(stats::approx(seq_along(t), t, seq_along(t), rule = 2)$y)
          truth <- chill_totals(g, t)
          n <- min(nrow(truth), nrow(a$chill$totals), nrow(b$chill$totals))      # the morning record ends a day early in a season in progress
          for (m in c("cp", "ch", "ch45", "utah_neg", "putah", "nc_neg")) {
            seasons[[length(seasons) + 1]] <- data.frame(station = x$id, family = "chill", season = label, finished = end == chill_season_end(label), model = m, days = n,
              pct_hours_missing = missing, measured = truth[[m]][n], midnight_station = a$chill$totals[[m]][n], morning_station = b$chill$totals[[m]][n],
              largest_gap_on_any_day_morning = max(abs(truth[[m]][seq_len(n)] - b$chill$totals[[m]][seq_len(n)])), stringsAsFactors = FALSE)
          }
          for (m in names(LEVELS)) for (lev in LEVELS[[m]]) {
            d0 <- reach(truth$date, truth[[m]], lev); d1 <- reach(b$chill$totals$date, b$chill$totals[[m]], lev); d2 <- reach(a$chill$totals$date, a$chill$totals[[m]], lev)
            if (!is.na(d0) && !is.na(d1) && !is.na(d2)) timing[[length(timing) + 1]] <- data.frame(station = x$id, season = label, model = m, level = lev,
              measured = d0, morning_station_days_off = as.integer(d1 - d0), midnight_station_days_off = as.integer(d2 - d0), stringsAsFactors = FALSE)
          }
        } else cat("  ", x$id, " chill ", label, ": left out (", missing, "% of hours missing", if (is.null(a) || is.null(b)) ", daily values incomplete" else "", ")\n", sep = "")
      }
      # ---- heat season of year y
      hl <- as.character(y); start <- heat_season_start(hl); end <- min(heat_season_end(hl), last_day)
      if (start >= first_day + 4 && end == heat_season_end(hl)) {
        keep <- day >= start & day <= end
        t <- x$temp[keep]
        missing <- round(100 * mean(is.na(t)), 2)
        a <- from_daily(x$midnight, start, end, x$lat); b <- from_daily(x$morning, start, end, x$lat)
        if (missing <= 2 && !is.null(a) && !is.null(b)) {
          if (anyNA(t)) t <- round_c(stats::approx(seq_along(t), t, seq_along(t), rule = 2)$y)
          cal <- x$cal[x$cal$date >= start & x$cal$date <= end, ]
          own <- heat_totals(cal$date, c_to_f(cal$tmin_c), c_to_f(cal$tmax_c))                      # as the tracker computes it at an hourly station
          ha <- heat_totals(a$daily$date, a$daily$tmin_f, a$daily$tmax_f); hb <- heat_totals(b$daily$date, b$daily$tmin_f, b$daily$tmax_f)
          add <- function(m, measured, mid, morn) seasons[[length(seasons) + 1]] <<- data.frame(station = x$id, family = "heat", season = hl, finished = TRUE, model = m,
            days = nrow(cal), pct_hours_missing = missing, measured = measured, midnight_station = mid, morning_station = morn, largest_gap_on_any_day_morning = NA_real_, stringsAsFactors = FALSE)
          add("gdh", sum(gdh_units(t)), sum(a$chill$gdh_day), sum(b$chill$gdh_day))
          for (m in c("gdd50", "gdd32", "gdd50avg", "corn")) add(m, utils::tail(own[[m]], 1), utils::tail(ha[[m]], 1), utils::tail(hb[[m]], 1))
        } else cat("  ", x$id, " heat ", hl, ": left out (", missing, "% of hours missing)\n", sep = "")
      }
    }
  }
  res <- do.call(rbind, seasons)
  save_csv("estimate_seasons.csv", res)
  fin <- res[res$finished, ]
  summary_rows <- list()
  for (sid in unique(fin$station)) for (m in unique(fin$model)) {
    z <- fin[fin$station == sid & fin$model == m, ]
    if (!nrow(z)) next
    e1 <- z$midnight_station - z$measured; e2 <- z$morning_station - z$measured
    pc <- function(v) round(100 * v / mean(z$measured), 1)
    summary_rows[[length(summary_rows) + 1]] <- data.frame(station = sid, family = z$family[1], model = m, seasons = nrow(z), mean_measured = round(mean(z$measured), 1),
      midnight_bias_pct = pc(mean(e1)), midnight_typical_pct = pc(mean(abs(e1))), midnight_worst_pct = pc(max(abs(e1))),
      morning_bias_pct = pc(mean(e2)), morning_typical_pct = pc(mean(abs(e2))), morning_worst_pct = pc(max(abs(e2))), stringsAsFactors = FALSE)
  }
  sm <- do.call(rbind, summary_rows)
  save_csv("estimate_summary.csv", sm)
  cat("\nFinished seasons. Errors of the estimate as a percentage of the measured season total: average (bias), typical size, and the worst season.\n")
  print(sm, row.names = FALSE)
  cur <- res[!res$finished, ]
  if (nrow(cur)) { cat("\nThe season in progress, through ", format(last_day), ":\n", sep = ""); print(cur[, c("station", "season", "model", "days", "measured", "midnight_station", "morning_station")], row.names = FALSE) }
  if (length(timing)) {
    tm <- do.call(rbind, timing); save_csv("estimate_timing.csv", tm)
    cat("\nHow many days early (-) or late (+) the estimate reaches a level, against the measured record:\n")
    agg <- do.call(rbind, lapply(split(tm, list(tm$station, tm$model, tm$level), drop = TRUE), function(z) data.frame(station = z$station[1], model = z$model[1], level = z$level[1],
      seasons = nrow(z), morning_mean_days = round(mean(z$morning_station_days_off), 1), morning_worst_days = z$morning_station_days_off[which.max(abs(z$morning_station_days_off))],
      midnight_mean_days = round(mean(z$midnight_station_days_off), 1), midnight_worst_days = z$midnight_station_days_off[which.max(abs(z$midnight_station_days_off))], stringsAsFactors = FALSE)))
    print(agg[order(agg$station, agg$model, agg$level), ], row.names = FALSE)
  }

  # ---- the reference packages on one real winter
  section("Reference packages on one measured winter at Kingston")
  label <- chill_season_shown(last_day)
  if (is.na(chill_season_of(last_day)) == FALSE) { y <- as.integer(substr(label, 1, 4)) - 1; label <- sprintf("%d-%02d", y, (y + 1) %% 100) }   # the last finished one
  keep <- day >= chill_season_start(label) & day <= chill_season_end(label)
  t <- stations[[1]]$temp[keep]; g <- grid[keep]
  cat("season ", label, ": ", length(t), " hours, ", sum(is.na(t)), " missing\n", sep = "")
  if (anyNA(t)) t <- round_c(stats::approx(seq_along(t), t, seq_along(t), rule = 2)$y)
  last <- function(v) utils::tail(as.numeric(v), 1)
  ours <- c(utah = sum(utah_units(t)), north_carolina = sum(nc_units(t)), positive_utah = last(cumsum(positive_utah_daily(t, est_day(g)))),
            dynamic = sum(dynamic_portions(t)), chill_hours_32_45 = sum(chill_hours_0_72(t)), gdh = sum(gdh_units(t)))
  tab <- data.frame(model = names(ours), tracker = round(unname(ours), 3), stringsAsFactors = FALSE)
  tryit <- function(expr) tryCatch(last(expr), error = function(e) NA_real_)
  if (requireNamespace("chillR", quietly = TRUE)) {
    nc_df <- data.frame(lower = c(-1000, NC_UPPER), upper = c(NC_UPPER, 1000), weight = NC_WEIGHT)
    tab$chillR <- round(c(tryit(chillR::Utah_Model(t)), tryit(chillR::step_model(t, df = nc_df)), NA, tryit(chillR::Dynamic_Model(t)), tryit(chillR::Chilling_Hours(t)), tryit(chillR::GDH(t))), 3)
  }
  if (requireNamespace("ChillModels", quietly = TRUE)) {
    tab$ChillModels <- round(c(tryit(ChillModels::utah_model(t)), tryit(ChillModels::north_carolina(t)), tryit(ChillModels::pcu_model(t)), tryit(ChillModels::dynamic_model(t)),
                               NA, tryit(ChillModels::gdha_model(t))), 3)
  }
  print(tab, row.names = FALSE)
  save_csv("packages_one_winter.csv", tab)
  cat("Notes: chillR's North Carolina figure uses its step function with the published table. ChillModels' north_carolina() is a fitted curve and its\n",
      "pcu_model() drops negative hours instead of negative days, so those two differ from the published rules by design.\n", sep = "")
})

section("done")
cat("finished ", format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC\n", sep = "")
