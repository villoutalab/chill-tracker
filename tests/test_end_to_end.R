# test_end_to_end.R
# The history build and the daily update, run from start to finish on
# synthetic weather with no network, then read back as the page would.

library(testthat)

root <- Sys.getenv("CHILL_ROOT", ".")

run_script <- function(script, args, env) {
  old <- setwd(root); on.exit(setwd(old))
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c(file.path("scripts", script), args),
                                  env = env, stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  list(status = if (is.null(status)) 0L else status, out = out)
}

test_that("history build and daily update work end to end on synthetic weather", {
  skip_if_not_installed("jsonlite")
  tmp <- tempfile("chill-e2e-"); dir.create(tmp)
  env <- c("CHILL_MOCK=1", "CHILL_TODAY=2026-12-23")
  h <- run_script("run_history.R", c(file.path(tmp, "history"), "2015", "2026"), env)
  expect_equal(h$status, 0L, info = paste(tail(h$out, 15), collapse = "\n"))
  seasons <- read.csv(file.path(tmp, "history", "seasons.csv"), stringsAsFactors = FALSE)
  k <- seasons[seasons$id == "kingston" & seasons$family == "chill", ]
  expect_equal(nrow(k), 12)                                   # 2014-15 to 2025-26
  expect_true(all(k$usable))
  expect_equal(k$days[k$season == "2015-16"], 243L)           # a season with Feb 29
  expect_equal(k$days[k$season == "2014-15"], 242L)
  nf <- seasons[seasons$id == "nfoster" & seasons$family == "chill" & seasons$season == "2025-26", ]
  expect_equal(nf$days, 0L)                                   # the station was silent that winter

  u <- run_script("run_update.R", c(file.path(tmp, "site"), file.path(tmp, "history")), env)
  expect_equal(u$status, 0L, info = paste(tail(u$out, 15), collapse = "\n"))
  idx <- jsonlite::fromJSON(file.path(tmp, "site", "data", "stations.json"), simplifyVector = FALSE)
  expect_equal(length(idx$stations), 15)
  for (v in c("cp", "ch", "gdd50")) expect_true(is.numeric(idx$stations[[1]][[v]]) && length(idx$stations[[1]][[v]]) == 1, info = v)   # one number each, not a list
  expect_equal(idx$data_through, "2026-12-22")
  expect_true(idx$chill_in_progress); expect_false(idx$heat_in_progress)

  d <- jsonlite::fromJSON(file.path(tmp, "site", "data", "station", "kingston.json"), simplifyVector = FALSE)
  ch <- d$chill
  expect_equal(ch$season, "2026-27")
  expect_equal(length(ch$dates), 113)                         # Sept 1 to Dec 22
  for (m in c("cp", "ch", "ch45", "putah")) {
    v <- unlist(ch$this[[m]])
    expect_equal(length(v), 113)
    expect_true(all(diff(v) >= 0), info = m)                  # these totals never go down
  }
  expect_true(all(unlist(ch$this$utah_neg) >= 0))
  expect_true(all(unlist(ch$this$ch45) >= unlist(ch$this$ch)))
  expect_equal(ch$last$season, "2025-26")
  # last season comes whole, on the season calendar, and agrees with that season's stored total
  expect_equal(length(ch$keys), 243)
  last_cp <- unlist(lapply(ch$last$cp, function(x) if (is.null(x)) NA else x))
  expect_equal(length(last_cp), 243)
  expect_equal(last_cp[243], ch$past[[length(ch$past)]]$total$cp)
  expect_equal(last_cp[match("12-22", unlist(ch$keys))], ch$past[[length(ch$past)]]$todate$cp)
  # every past season is published day by day, one file per model, and agrees with the station file
  nulls_to_na <- function(x) unlist(lapply(x, function(v) if (is.null(v)) NA else v))
  sc <- jsonlite::fromJSON(file.path(tmp, "site", "data", "seasons", "kingston", "cp.json"), simplifyVector = FALSE)
  expect_equal(sc$family, "chill"); expect_equal(sc$model, "cp")
  expect_identical(unlist(sc$keys), unlist(ch$keys))
  expect_identical(vapply(sc$seasons, function(x) x$season, ""), vapply(ch$past, function(x) x$season, ""))
  expect_identical(vapply(sc$seasons, function(x) x$usable, TRUE), vapply(ch$past, function(x) x$usable, TRUE))
  for (i in seq_along(sc$seasons)) {
    v <- nulls_to_na(sc$seasons[[i]]$values)
    expect_equal(length(v), 243)
    expect_equal(utils::tail(v[!is.na(v)], 1), ch$past[[i]]$total$cp, info = sc$seasons[[i]]$season)
    expect_equal(v[match("12-22", unlist(sc$keys))], ch$past[[i]]$todate$cp, info = sc$seasons[[i]]$season)
  }
  expect_equal(nulls_to_na(sc$seasons[[length(sc$seasons)]]$values), last_cp)      # the newest one is `last`
  hc <- jsonlite::fromJSON(file.path(tmp, "site", "data", "seasons", "kingston", "gdd50.json"), simplifyVector = FALSE)
  expect_equal(hc$family, "heat"); expect_equal(length(hc$keys), 305)
  expect_equal(vapply(hc$seasons, function(x) x$season, ""), vapply(d$heat$past, function(x) x$season, ""))
  h1 <- nulls_to_na(hc$seasons[[1]]$values)
  expect_equal(utils::tail(h1[!is.na(h1)], 1), d$heat$past[[1]]$total$gdd50)
  expect_true(all(diff(h1[!is.na(h1)]) >= 0))                                     # a running total
  expect_setequal(sub("\\.json$", "", list.files(file.path(tmp, "site", "data", "seasons", "kingston"))),
                  c(names(ch$this), setdiff(names(d$heat$this), c("tmax_f", "tmin_f"))))
  expect_equal(ch$normal$seasons, 12)
  expect_equal(length(ch$normal$keys), 243)
  p10 <- unlist(lapply(ch$normal$cp$p10, function(x) if (is.null(x)) NA else x))
  p90 <- unlist(lapply(ch$normal$cp$p90, function(x) if (is.null(x)) NA else x))
  expect_true(all(p10 <= p90, na.rm = TRUE))
  expect_equal(length(ch$past), 12)
  expect_true(abs(ch$vs_normal_days$cp) <= 30)
  expect_equal(d$heat$season, "2026"); expect_true(d$heat$from_history)
  expect_equal(length(d$heat$dates), 304)
  expect_gt(tail(unlist(d$heat$this$gdd50), 1), tail(unlist(d$heat$this$gdd50avg), 1))   # sine is never below the average method
  expect_equal(d$status$level, "ok")

  w <- jsonlite::fromJSON(file.path(tmp, "site", "data", "station", "westerly.json"), simplifyVector = FALSE)
  expect_gt(w$chill$pct_filled, 1.5)                           # its two-day outage was filled from neighbours
  expect_true(all(c("2026-11-10", "2026-11-11") %in% unlist(w$chill$incomplete_days)))

  f <- jsonlite::fromJSON(file.path(tmp, "site", "data", "station", "nfoster.json"), simplifyVector = FALSE)
  expect_equal(f$kind, "daily")
  expect_equal(f$chill$first_day, "2026-09-13")
  expect_true(f$chill$estimated)
  expect_equal(f$status$level, "amber")
  expect_false(is.null(f$chill$vs_normal_days$cp))             # twelve days late in September: still comparable
  expect_false(is.null(f$heat$normal))
  expect_null(f$heat$vs_normal_days)                           # a heat season that began in September is not

  s <- jsonlite::fromJSON(file.path(tmp, "site", "data", "station", "smithfield.json"), simplifyVector = FALSE)
  expect_null(s$chill$normal)                                  # too few seasons for a normal
  expect_equal(length(s$chill$past), 5)                        # 2021-22 to 2025-26

  csv <- readLines(file.path(tmp, "site", "data", "csv", "kingston_chill_2026-27_daily.csv"))
  expect_true(any(grepl("^# How to cite", csv)))
  body <- read.csv(text = csv[!startsWith(csv, "#")])
  expect_equal(nrow(body), 113)
  expect_equal(tail(body$cp, 1), tail(unlist(ch$this$cp), 1))

  # the next day two sources cannot be reached: those stations keep yesterday's files, marked
  u2 <- run_script("run_update.R", c(file.path(tmp, "site2"), file.path(tmp, "history"), file.path(tmp, "site")),
                   c("CHILL_MOCK=1", "CHILL_TODAY=2026-12-24", "CHILL_MOCK_FAIL=narragansett,nfoster"))
  expect_equal(u2$status, 0L, info = paste(tail(u2$out, 15), collapse = "\n"))
  for (id in c("narragansett", "nfoster")) {
    before <- jsonlite::fromJSON(file.path(tmp, "site", "data", "station", paste0(id, ".json")), simplifyVector = FALSE)
    after <- jsonlite::fromJSON(file.path(tmp, "site2", "data", "station", paste0(id, ".json")), simplifyVector = FALSE)
    expect_equal(after$status$level, "amber")
    expect_match(after$status$text, "not reachable")
    expect_equal(after$data_through, "2026-12-22")
    expect_identical(after[names(after) != "status"], before[names(before) != "status"])
  }
  expect_true(file.exists(file.path(tmp, "site2", "data", "csv", "narragansett_hourly.csv")))
  # the past seasons need only the history, so a station whose source is down still gets them
  expect_true(file.exists(file.path(tmp, "site2", "data", "seasons", "narragansett", "cp.json")))
  expect_identical(readLines(file.path(tmp, "site2", "data", "seasons", "kingston", "cp.json")),
                   readLines(file.path(tmp, "site", "data", "seasons", "kingston", "cp.json")))
  k2 <- jsonlite::fromJSON(file.path(tmp, "site2", "data", "station", "kingston.json"), simplifyVector = FALSE)
  expect_equal(k2$data_through, "2026-12-23")                  # the others moved on
  st2 <- jsonlite::fromJSON(file.path(tmp, "site2", "data", "status.json"), simplifyVector = FALSE)
  expect_equal(unlist(st2$kept_from_previous_run), c("narragansett", "nfoster"))

  # New Year. On Jan 1 the latest complete day is Dec 31, so the degree day season on show is still the old
  # one. On Jan 2 the new season has one day: its lists must still go out as lists (they went out as a bare
  # date and bare numbers, which the page cannot read), and it is too early to compare it with a normal.
  u3 <- run_script("run_update.R", c(file.path(tmp, "site3"), file.path(tmp, "history")), c("CHILL_MOCK=1", "CHILL_TODAY=2027-01-01"))
  expect_equal(u3$status, 0L, info = paste(tail(u3$out, 15), collapse = "\n"))
  h3 <- jsonlite::fromJSON(file.path(tmp, "site3", "data", "station", "kingston.json"), simplifyVector = FALSE)$heat
  expect_equal(h3$season, "2026"); expect_false(h3$in_progress)
  u4 <- run_script("run_update.R", c(file.path(tmp, "site4"), file.path(tmp, "history")), c("CHILL_MOCK=1", "CHILL_TODAY=2027-01-02"))
  expect_equal(u4$status, 0L, info = paste(tail(u4$out, 15), collapse = "\n"))
  k4 <- jsonlite::fromJSON(file.path(tmp, "site4", "data", "station", "kingston.json"), simplifyVector = FALSE)
  h4 <- k4$heat
  expect_equal(h4$season, "2027"); expect_true(h4$in_progress)
  expect_equal(h4$first_day, "2027-01-01"); expect_equal(h4$last_day, "2027-01-01")
  expect_true(is.list(h4$dates)); expect_equal(unlist(h4$dates), "2027-01-01")
  for (m in names(h4$this)) { expect_true(is.list(h4$this[[m]]), info = m); expect_equal(length(h4$this[[m]]), 1, info = m) }
  expect_true(is.list(h4$tmax_f)); expect_true(is.list(h4$tmin_f))
  expect_true(is.list(h4$incomplete_days))
  expect_equal(h4$last$season, "2026")                          # the season that ended in October is now the last one
  expect_null(h4$vs_normal_days$gdd50)                          # nothing has built up on either side: too early to say
  expect_equal(k4$chill$season, "2026-27"); expect_equal(length(k4$chill$dates), 123)    # the winter goes on: Sept 1 to Jan 1

  # The end of the winter. On May 2 it is over and not on file yet: it must still be shown. On May 15 it goes on
  # file by itself, on May 16 it is read from there with the same totals, and on Sept 2 it is "last winter".
  station <- function(site) jsonlite::fromJSON(file.path(tmp, site, "data", "station", "kingston.json"), simplifyVector = FALSE)
  go <- function(site, day) { u <- run_script("run_update.R", c(file.path(tmp, site), file.path(tmp, "history")), c("CHILL_MOCK=1", paste0("CHILL_TODAY=", day)))
    expect_equal(u$status, 0L, info = paste(tail(u$out, 15), collapse = "\n")); station(site) }
  has <- function() { x <- utils::read.csv(file.path(tmp, "history", "seasons.csv"), colClasses = "character"); x$id[x$family == "chill" & x$season == "2026-27"] }
  c5 <- go("site5", "2027-05-02")$chill
  expect_equal(c5$season, "2026-27"); expect_false(c5$in_progress); expect_false(c5$from_history)
  expect_equal(c5$last_day, "2027-04-30"); expect_equal(length(c5$dates), 242); expect_length(has(), 0)
  c6 <- go("site6", "2027-05-15")$chill
  expect_false(c6$from_history); expect_true("kingston" %in% has())
  c7 <- go("site7", "2027-05-16")$chill
  expect_true(c7$from_history); expect_equal(unlist(c7$this$cp), unlist(c6$this$cp), tolerance = 0.0101); expect_equal(unlist(c7$dates), unlist(c6$dates))
  c8 <- go("site8", "2027-09-02")$chill
  expect_equal(c8$season, "2027-28"); expect_true(c8$in_progress); expect_equal(c8$last$season, "2026-27")
  unlink(tmp, recursive = TRUE)
})
