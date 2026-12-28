# test_pipeline.R
# Time handling, parsing of each source's format, quality checks, gap filling
# and season bookkeeping.

library(testthat)

root <- Sys.getenv("CHILL_ROOT", ".")
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R", "history.R", "update.R")) source(file.path(root, "R", f))
source(file.path(root, "tests", "helper_reference.R"))

test_that("days run midnight to midnight Eastern Standard Time", {
  # 05:00 UTC is midnight EST: the hour ending then belongs to the day before.
  expect_equal(est_day(utc("2026-09-01 05:00:00")), as.Date("2026-08-31"))
  expect_equal(est_hour(utc("2026-09-01 05:00:00")), 24L)
  expect_equal(est_day(utc("2026-09-01 06:00:00")), as.Date("2026-09-01"))
  expect_equal(est_hour(utc("2026-09-01 06:00:00")), 1L)
  # No daylight saving: a July day is cut at the same UTC hour.
  expect_equal(est_day(utc("2026-07-02 05:00:00")), as.Date("2026-07-01"))
  g <- hour_grid("2026-03-07", "2026-03-09")       # spans the spring clock change
  expect_equal(length(g), 72)
  expect_true(all(table(est_day(g)) == 24))
  expect_equal(format(g[1], "%Y-%m-%d %H:%M"), "2026-03-07 06:00")
  expect_equal(est_today(utc("2026-12-23 04:59:00")), as.Date("2026-12-22"))
  expect_equal(est_today(utc("2026-12-23 05:00:00")), as.Date("2026-12-23"))
})

test_that("airport reports become one value per hour", {
  txt <- paste("station,valid,tmpf",
               "PVD,2026-12-22 04:51,33.98",
               "PVD,2026-12-22 05:10,35.06",     # a special after the hour
               "PVD,2026-12-22 05:51,M",
               "PVD,2026-12-22 06:15,30.02",     # the only report in (05:20, 06:20]
               "PVD,2026-12-22 07:51,28.04",
               "PVD,2026-12-22 07:56,26.96", sep = "\n")
  obs <- parse_iem(txt)
  expect_equal(nrow(obs), 5)                         # the "M" row is dropped
  expect_equal(obs$temp_c[1], 1.1)                   # 33.98 F is 1.1 C
  grid <- seq(utc("2026-12-22 05:00:00"), utc("2026-12-22 08:00:00"), by = "hour")
  h <- reports_to_hourly(obs$time, obs$temp_c, grid)
  expect_equal(h[1], 1.1)                            # 04:51 wins over 05:10 for the 05:00 hour
  expect_equal(h[2], round_c(f_to_c(30.02)))         # 06:15 is the only report for 06:00
  expect_true(is.na(h[3]))                           # nothing near 07:00
  expect_equal(h[4], round_c(f_to_c(26.96)))         # 07:56 is 2 minutes from 07:54, 07:51 is 3
})

test_that("the report nearest to six minutes before the hour is chosen", {
  grid <- utc("2026-12-22 08:00:00")
  t <- utc(c("2026-12-22 07:51:00", "2026-12-22 07:56:00", "2026-12-22 08:15:00"))
  expect_equal(reports_to_hourly(t, c(1, 2, 3), grid), 2)   # 07:56 is 2 minutes from 07:54
  expect_equal(reports_to_hourly(t[c(1, 3)], c(1, 3), grid), 1)
  expect_equal(reports_to_hourly(t[3], 3, grid), 3)
  expect_true(is.na(reports_to_hourly(utc("2026-12-22 08:21:00"), 9, grid)))  # belongs to 09:00
})

test_that("USCRN lines are read by position in the documented order", {
  line <- function(date, time, tcalc, tavg, tmax, tmin)
    sprintf("54797 %s %s %s %s 2.622  -71.54   41.48 %7.1f %7.1f %7.1f %7.1f     0.0     0 0     0 0     0 0 C     1.0 0     1.2 0     0.9 0    80 0   0.300   0.300   0.300   0.300   0.300     5.0     5.0     5.0     5.0     5.0",
            date, time, date, time, tcalc, tavg, tmax, tmin)
  txt <- paste(line("20261222", "0100", 1.3, 1.5, 2.0, 1.1),
               line("20261222", "0200", -9999.0, -9999.0, -9999.0, -9999.0),
               line("20261222", "0300", -0.4, -0.2, 0.1, -0.6), sep = "\n")
  a <- parse_uscrn(txt)
  expect_equal(nrow(a), 3)
  expect_equal(format(a$time[1], "%Y-%m-%d %H:%M"), "2026-12-22 01:00")
  expect_equal(a$t_calc, c(1.3, NA, -0.4))
  expect_equal(a$t_max[1], 2.0)
  expect_equal(a$t_min[3], -0.6)
})

test_that("AWDB JSON is read and its clock moved to UTC", {
  txt <- '[{"stationTriplet":"3053:RI:CSCAN","data":[{"stationElement":{"elementCode":"TOBS","storedUnitCode":"degF"},"values":[{"date":"2026-12-21 01:00","value":33.8},{"date":"2026-12-21 02:00","value":32.0},{"date":"2026-12-21 03:00"}]}]}]'
  a <- parse_awdb(txt, tz_hours = -5)
  expect_equal(nrow(a), 2)
  expect_equal(format(a$time[1], "%Y-%m-%d %H:%M"), "2026-12-21 06:00")   # 01:00 EST
  expect_equal(a$temp_c, c(1.0, 0.0))
  expect_equal(nrow(parse_awdb("[]")), 0)
})

test_that("ACIS daily values are read with and without the hour of observation", {
  plain <- '{"meta":{"name":"NORTH FOSTER 1 E"},"data":[["2026-12-15","61","50"],["2026-12-16","M","M"],["2026-12-17","59","30"]]}'
  a <- parse_acis_daily(plain)
  expect_equal(a$tmax_f, c(61, NA, 59))
  expect_true(all(is.na(a$obs_hour_max)))
  timed <- '{"meta":{"name":"X"},"data":[["2026-12-15",["61",7],["50",7]],["2026-12-16",["M",-1],["M",-1]]]}'
  b <- parse_acis_daily(timed)
  expect_equal(b$tmax_f, c(61, NA))
  expect_equal(b$obs_hour_max[1], 7)
})

test_that("quality checks reject impossible values, spikes and stuck sensors", {
  x <- c(5, 5.2, 60, 5.1, 5.3, 20, 5.2, 5.0, -45)
  q <- qc_checks(x)
  expect_equal(q$rejected[3], "R"); expect_true(is.na(q$temp[3]))
  expect_equal(q$rejected[6], "S"); expect_true(is.na(q$temp[6]))
  expect_equal(q$rejected[9], "R")
  expect_equal(q$rejected[c(1, 2, 4, 5, 7, 8)], rep("", 6))
  # A real cold front (a large drop that stays down) is kept.
  expect_equal(qc_checks(c(15, 14, 5, 4, 3))$rejected, rep("", 5))
  # Thirty identical readings in a row are a stuck sensor; twenty-nine are not.
  expect_true(all(qc_checks(c(1, rep(4, 30), 2))$rejected[2:31] == "F"))
  expect_true(all(qc_checks(c(1, rep(4, 29), 2))$rejected == ""))
})

test_that("short gaps are interpolated and longer ones are left for a neighbour", {
  x <- c(0, NA, NA, NA, 4, NA, NA, NA, NA, 9, NA)
  f <- fill_short_gaps(x, rep("", length(x)))
  expect_equal(f$temp[2:4], c(1, 2, 3))
  expect_equal(f$flag[2:4], rep("I", 3))
  expect_true(all(is.na(f$temp[6:9])))               # four hours: too long
  expect_true(is.na(f$temp[11]))                     # open-ended: no value after it
})

test_that("long gaps are filled from a neighbour, shifted by the usual difference", {
  set.seed(1)
  n <- 24 * 12
  base <- round(10 + 5 * sin(2 * pi * (0:(n - 1)) / 24), 1)
  station <- base - 2                                 # runs 2 degrees colder than its neighbour
  gap <- 100:140
  raw <- station; raw[gap] <- NA
  cl <- clean_hourly(raw, neighbours = list(base))
  expect_equal(cl$temp[gap], station[gap])
  expect_true(all(cl$flag[gap] == "N"))
  expect_equal(sum(cl$flag == "M"), 0)
  # Without any neighbour the gap stays missing.
  cl2 <- clean_hourly(raw)
  expect_true(all(cl2$flag[gap] == "M"))
  # A backup station is used first and marked "B"; with no overlap it is used as it is.
  cl3 <- clean_hourly(rep(NA_real_, n), backup = base)
  expect_true(all(cl3$flag == "B")); expect_equal(cl3$temp, base)
})

test_that("daily summaries count good hours and use hourly extremes when given", {
  grid <- hour_grid("2026-12-01", "2026-12-02")
  temp <- c(seq(1, 12, length.out = 24), rep(3, 24))
  flag <- rep("", 48); flag[25:30] <- "N"
  d <- daily_from_hourly(grid, temp, flag, hour_max = temp + 0.4, hour_min = temp - 0.3)
  expect_equal(d$date, as.Date(c("2026-12-01", "2026-12-02")))
  expect_equal(d$tmax_c[1], 12.4); expect_equal(d$tmin_c[1], 0.7)
  expect_equal(d$n_good, c(24L, 18L)); expect_equal(d$n_estimated, c(0L, 6L))
  expect_equal(d$complete, c(TRUE, FALSE))            # fewer than 20 good hours
})

test_that("a morning observer's high is moved back to the day it happened", {
  d <- data.frame(date = as.Date("2026-12-10") + 0:4, tmax_f = c(47, 47, 45, 51, 61),
                  tmin_f = c(26, 30, 28, 28, 50), obs_hour_max = 7, obs_hour_min = 7)
  s <- shape_daily(d, "2026-12-10", "2026-12-14")
  expect_true(s$morning)
  expect_equal(s$daily$date, as.Date("2026-12-10") + 0:3)   # the last day has no high yet
  expect_equal(s$daily$tmax_f, c(47, 45, 51, 61))
  expect_equal(s$daily$tmin_f, c(26, 30, 28, 28))
  d$obs_hour_max <- d$obs_hour_min <- 17                      # an evening observer: no move
  s2 <- shape_daily(d, "2026-12-10", "2026-12-14")
  expect_false(s2$morning)
  expect_equal(s2$daily$tmax_f, c(47, 47, 45, 51, 61))
})

test_that("season names and limits", {
  expect_equal(chill_season_of(as.Date(c("2026-09-01", "2026-12-23", "2027-04-30", "2027-05-01", "2026-08-31"))),
               c("2026-27", "2026-27", "2026-27", NA, NA))
  expect_equal(chill_season_start("2026-27"), as.Date("2026-09-01"))
  expect_equal(chill_season_end("2026-27"), as.Date("2027-04-30"))
  expect_equal(chill_season_end("1999-00"), as.Date("2000-04-30"))
  expect_equal(chill_season_of(as.Date("2000-01-15")), "1999-00")
  expect_equal(heat_season_of(as.Date(c("2026-01-01", "2026-10-31", "2026-11-01"))), c("2026", "2026", NA))
  expect_equal(chill_season_shown(as.Date("2027-07-04")), "2026-27")
  expect_equal(heat_season_shown(as.Date("2026-12-23")), "2026")
})

test_that("running totals", {
  expect_equal(from_most_negative(c(-2, -5, -4, -6, -1, 3)), c(0, 0, 1, 0, 5, 9))
  expect_equal(from_most_negative(c(1, 2, 1, 3)), c(1, 2, 1, 3))
  grid <- hour_grid("2026-09-01", "2026-09-03")
  temp <- c(rep(20, 24), rep(5, 24), rep(5, 12), rep(20, 12))
  tot <- chill_totals(grid, temp)
  expect_equal(tot$ch, c(0, 24, 36)); expect_equal(tot$ch45, c(0, 24, 36))
  expect_equal(tot$utah, c(-24, 0, 0)); expect_equal(tot$utah_neg, c(0, 24, 24))
  expect_equal(tot$putah, c(0, 24, 24))
  expect_equal(tot$nc, c(-24, 0, 0))                 # 20 C scores -1 in both tables
  expect_true(all(diff(tot$cp) >= 0))
  h <- heat_totals(as.Date("2026-05-01") + 0:2, c(40, 55, NA), c(70, 75, 80))
  expect_equal(h$gdd50avg, c(5, 20, 20))            # the day without a low adds nothing
  expect_equal(round(h$gdd50, 1), c(7.5, 22.5, 22.5))
})

test_that("seasons line up by calendar day and normals need enough years", {
  d <- seq(as.Date("2025-09-01"), as.Date("2026-04-30"), by = "day")       # no Feb 29
  a <- align_season(d, seq_along(d), "chill")
  keys <- season_keys("chill")
  expect_equal(length(a), 243)
  expect_equal(a[match("02-29", keys)], a[match("02-28", keys)])
  expect_equal(a[match("03-01", keys)], a[match("02-28", keys)] + 1)
  part <- align_season(d[1:100], 1:100, "chill")
  expect_true(all(is.na(part[101:243])))
  mat <- sapply(1:12, function(s) seq_len(243) * s)
  nm <- normals_from(mat, min_seasons = 10)
  expect_equal(nm$p50[10], 10 * 6.5)
  expect_true(all(is.na(normals_from(mat[, 1:9], min_seasons = 10)$p50)))
  p50 <- seq(0, 100, length.out = 243)
  expect_gt(days_vs_normal(p50[130], 120, p50), 0)   # today's total is what normal reaches 10 days later
  expect_equal(days_vs_normal(p50[130], 120, p50), 10L)
  expect_equal(days_vs_normal(p50[100], 120, p50), -20L)
  # Early in a season the normal curve is flat. Jan 1 to 3, 2027 on the degree day tab: 0 so far, normal 0.
  late <- c(rep(0, 60), seq(0, 2700, length.out = 245)[-1])            # nothing for two months, then a steady climb
  expect_true(is.na(days_vs_normal(0, 2, late)))                       # nothing on either side: too early to say
  expect_true(is.na(days_vs_normal(0.4, 20, late)))                    # one warm afternoon is not weeks ahead
  expect_true(is.na(days_vs_normal(30, 62, late)))                     # still under 2% of a normal season on both sides
  expect_equal(days_vs_normal(0, 80, late), -20L)                      # still nothing 20 days after normal left zero
  expect_equal(days_vs_normal(late[90], 80, late), 10L)                # past the floor: counted as before
  expect_true(is.na(days_vs_normal(2800, 200, late)))                  # beyond a whole normal season
})

test_that("chill estimated from daily highs and lows is close to the hourly truth", {
  # Build a smooth hourly winter, reduce it to daily extremes, rebuild, compare.
  temp <- synthetic_hourly(n_days = 120, seed = 4, mean_start = 12, mean_mid = 0)
  grid <- hour_grid("2026-09-01", "2026-12-29")
  truth <- chill_totals(grid, temp)
  d <- daily_from_hourly(grid, temp, rep("", length(temp)))
  daily <- data.frame(date = d$date, tmax_f = c_to_f(d$tmax_c), tmin_f = c_to_f(d$tmin_c))
  est <- chill_totals_estimated(daily, 41.5)$totals
  expect_equal(nrow(est), nrow(truth))
  rel <- abs(tail(est$cp, 1) - tail(truth$cp, 1)) / tail(truth$cp, 1)
  expect_lt(rel, 0.25)                               # same order of magnitude; the real test uses station data
})

test_that("the comparison with official daily values handles morning readings row by row", {
  days <- as.Date("2026-12-01") + 0:19
  set.seed(4)
  hi <- 40 + round(rnorm(20, 0, 6)); lo <- hi - 15
  ours <- data.frame(date = days, tmax_c = f_to_c(hi), tmin_c = f_to_c(lo), complete = TRUE)
  st <- data.frame(id = c("a", "b", "c"), kind = "hourly", acis_sid = c("A", "B", NA), stringsAsFactors = FALSE)
  res <- list(a = list(p = list(daily = ours)), b = list(p = list(daily = ours)), c = list(p = list(daily = ours)))
  fake <- function(sid, from, to) {
    d <- seq(as.Date(from), as.Date(to), by = "day")
    k <- match(d, days)
    midnight <- data.frame(date = d, tmax_f = hi[k], tmin_f = lo[k], obs_hour_max = 0, obs_hour_min = 0)
    if (sid == "A") return(midnight)
    # like Kingston: the newest three days are still morning readings, whose high sits a day late
    new <- d > as.Date("2026-12-17")
    midnight$tmax_f[new] <- hi[match(d[new] - 1, days)]; midnight$tmin_f[new] <- lo[k][new] + 3
    midnight$obs_hour_max[new] <- midnight$obs_hour_min[new] <- 7
    midnight
  }
  sm <- source_match(st, res, as.Date("2026-12-20"), days = 30, fetch = fake)
  expect_equal(sm$id, c("a", "b"))
  expect_equal(sm$n, c(20L, 20L))
  expect_equal(sm$morning_rows, c(0L, 3L))
  expect_equal(sm$tmax_mad, c(0, 0)); expect_equal(sm$tmin_mad, c(0, 0)); expect_equal(sm$worst, c(0, 0))
  expect_length(judge_source_match(rbind(sm, transform(sm[1, ], id = "d")))$problems, 0)
  # a wrong station shows up
  off <- function(sid, from, to) { x <- fake("A", from, to); x$tmax_f <- x$tmax_f + 9; x }
  bad <- transform(source_match(st[1, ], res, as.Date("2026-12-20"), fetch = off), id = "e")
  expect_match(judge_source_match(rbind(sm, transform(sm[1, ], id = "d"), bad))$warnings, "e")
  expect_length(judge_source_match(rbind(bad, transform(bad, id = "f"), transform(bad, id = "g")))$problems, 1)
})

test_that("whether a daily record's highs sit a day late is decided from its neighbours", {
  days <- as.Date("2026-09-01") + 0:121
  set.seed(7)
  hi <- round(60 - 0.2 * seq_along(days) + 8 * sin(seq_along(days) / 3) + rnorm(length(days), 0, 4))
  ref <- data.frame(date = days, tmax_f = hi + 1.5)                    # the neighbours, a steady 1.5 F warmer
  # read every morning, but on file as read at 23:00 for the first two months (North Foster, autumn 2026)
  d <- data.frame(date = days, tmax_f = c(NA, hi[-length(hi)]), tmin_f = hi - 18,
                  obs_hour_max = ifelse(days < as.Date("2026-11-01"), 23, 7), obs_hour_min = 7)
  expect_equal(mean(align_daily_highs(d)$late), mean(days >= as.Date("2026-11-01")))    # the hour on file alone gets two months wrong
  al <- align_daily_highs(d, ref)
  expect_true(all(al$late))
  expect_match(al$basis, "neighbouring")
  s <- shape_daily(d, min(days), max(days) - 1, ref)
  expect_equal(s$daily$tmax_f, hi[-length(hi)])                         # every high back on its own day
  expect_true(s$morning)
  # an evening reader stays where it is, whatever the file says
  e <- data.frame(date = days, tmax_f = hi, tmin_f = hi - 18, obs_hour_max = 7, obs_hour_min = 7)
  expect_false(any(align_daily_highs(e, ref)$late))
  # a month with too few days takes the answer of the nearest month
  few <- d; few$tmax_f[format(few$date, "%Y-%m") == "2026-10"][-(1:5)] <- NA
  expect_true(all(align_daily_highs(few, ref)$late))
  # the habit changes: evening until Oct 31, morning after. Nov 1 is covered twice, no day is lost but Oct 31
  ch <- data.frame(date = days, tmax_f = ifelse(days < as.Date("2026-11-01"), hi, c(NA, hi[-length(hi)])), tmin_f = hi - 18, obs_hour_max = NA, obs_hour_min = NA)
  sc <- shape_daily(ch, min(days), max(days) - 1, ref)
  expect_equal(sc$daily$tmax_f[!sc$daily$estimated], hi[-length(hi)][!sc$daily$estimated])
  expect_lte(sum(sc$daily$estimated), 1)
})

test_that("a failed download is not stored as a season without data", {
  source(file.path(root, "tests", "mock_sources.R"))
  st <- load_stations(root)
  st <- st[st$id %in% c("kingston", "providence", "nfoster"), ]
  failing <- function(st, a, b) { x <- mock_collect(st, a, b); x$raw$providence[] <- NA; x$failed <- "providence"; x }
  store <- list(tables = list(), seasons = read_season_table(tempfile()))
  store <- build_history_year(store, st, 2025, as.Date("2026-12-23"), failing, mock_daily)
  expect_false("providence" %in% store$seasons$id)
  expect_true(all(c("kingston", "nfoster") %in% store$seasons$id))
  # asked again next time: the block is not complete while a station is missing from the table
  again <- build_history_year(store, st, 2025, as.Date("2026-12-23"), mock_collect, mock_daily)
  expect_true("providence" %in% again$seasons$id)
})

test_that("a daily station that misses a few reports is behind, not silent", {
  source(file.path(root, "R", "outputs.R"), local = TRUE)
  none <- list(list(in_progress = TRUE, estimated = FALSE, note = ""))
  daily <- data.frame(kind = "daily", launch_status = "ready", stringsAsFactors = FALSE)
  hourly <- data.frame(kind = "hourly", launch_status = "ready", stringsAsFactors = FALSE)
  last <- as.Date("2026-12-25")
  # Christmas 2026: the observers' last usable report gave Dec 22; three days later the stations had left the map
  expect_equal(station_status(daily, as.Date("2026-12-22"), last, none), list(level = "amber", text = "Latest complete day: Dec 22"))
  expect_equal(station_status(daily, as.Date("2026-12-18"), last, none)$level, "amber")      # a week behind: still shown
  expect_equal(station_status(daily, as.Date("2026-12-17"), last, none), list(level = "grey", text = "No complete day since Dec 17"))
  expect_equal(station_status(daily, last, last, none), list(level = "ok", text = "Data complete this season"))
  expect_equal(station_status(daily, as.Date(NA), last, none), list(level = "grey", text = "No data received"))
  # an hourly sensor keeps the short limit
  expect_equal(station_status(hourly, as.Date("2026-12-23"), last, none)$level, "amber")
  expect_equal(station_status(hourly, as.Date("2026-12-22"), last, none), list(level = "grey", text = "No complete day since Dec 22"))
})

test_that("long gaps at a daily station follow the neighbours, short ones a straight line", {
  ref <- 40 + 10 * sin(seq_len(60) / 3); ref[30:33] <- 62                # a warm spell at the neighbours
  x <- ref - 4                                                         # this station runs 4 F colder
  two <- x; two[10:11] <- NA
  expect_equal(fill_days(two, ref)[10:11], x[9] + (x[12] - x[9]) * (1:2) / 3)      # as before
  gap <- x; gap[28:36] <- NA
  expect_equal(fill_days(gap, ref), x)                                  # the warm spell is there
  expect_lt(max(fill_days(gap)[28:36]), 55)                             # a straight line would lose it
  hole <- ref; hole[31] <- NA
  f <- fill_days(gap, hole); expect_false(anyNA(f)); expect_equal(f[31], 58)       # the neighbours miss a day too
  expect_equal(fill_days(gap, rep(NA_real_, 60)), fill_days(gap))        # no neighbours: a straight line
  expect_equal(fill_days(x, ref), x)
})

test_that("a missing year file is only taken for 'no data yet' when it is the newest", {
  gone <- function(...) stop(structure(class = c("http_not_found", "error", "condition"), list(message = "HTTP 404", call = NULL)))
  row <- function(y) sprintf("99999 %d0105 0600 %d0105 0100 3 -71.54 41.49 1.0 1.1 1.5 0.5 0.0", y, y)
  e <- environment(fetch_uscrn); real <- get("http_get", envir = e); on.exit(assign("http_get", real, envir = e))
  assign("http_get", function(url, ...) if (grepl("/2027/", url)) gone() else row(2026), envir = e)
  expect_equal(nrow(fetch_uscrn("X", 2026:2027)), 1)                     # early January: the 2027 file is not there yet
  assign("http_get", function(url, ...) if (grepl("/2026/", url)) gone() else row(2027), envir = e)
  expect_error(fetch_uscrn("X", 2026:2027))                              # last year's file cannot be gone: a failure
  assign("http_get", function(url, ...) stop("Timeout was reached"), envir = e)
  expect_error(fetch_uscrn("X", 2027))                                   # a stalled server is never "no data"
})

test_that("a finished season goes on file after two weeks, a late station gets more time", {
  st2 <- data.frame(id = c("good", "late", "gone", "down"), kind = "hourly", lat = 41.5, stringsAsFactors = FALSE)
  days <- seq(as.Date("2026-09-01"), as.Date("2027-04-30"), by = "day")
  made <- function(n, filled = 0) list(totals = data.frame(date = days[seq_len(n)], cp = seq_len(n) / 2), pct_filled = filled, note = "")
  e <- environment(file_season); real <- get("station_season", envir = e); on.exit(assign("station_season", real, envir = e))
  assign("station_season", function(st_row, r, family, label, upto) switch(st_row$id, good = made(242), late = made(230), gone = NULL, down = made(242)), envir = e)
  empty <- list(tables = list(), seasons = read_season_table(tempfile()))
  cs <- list(res = list(good = 1, late = 1, gone = 1, down = 1), failed = "down", shaky = character(0))
  at <- function(day, store = empty) file_season(store, st2, cs, "chill", "2026-27", as.Date(day))
  expect_equal(nrow(at("2027-05-13")$seasons), 0)                        # too early for anyone
  s <- at("2027-05-14"); expect_equal(s$seasons$id, "good"); expect_true(s$seasons$usable)
  s <- at("2027-06-13", s); expect_equal(s$seasons$id, "good")            # still waiting for the late one
  s <- at("2027-06-14", s); expect_equal(sort(s$seasons$id), c("gone", "good", "late"))
  expect_false(s$seasons$usable[s$seasons$id == "late"]); expect_equal(s$seasons$days[s$seasons$id == "gone"], 0)
  expect_equal(unfiled(s, st2, "chill", "2026-27"), "down")               # a failed download is asked again
  cs$shaky <- "good"; expect_equal(nrow(at("2027-05-20")$seasons), 0)     # without its backup sensor: wait
})
