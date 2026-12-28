# rehearse_year.R
# Runs the daily update for every day of a long stretch of the future on made-up
# weather, with things going wrong on purpose, and checks after each run that
# the published files are right and that every fault heals without help.
#
# Usage: Rscript tools/rehearse_year.R FIRST_DAY LAST_DAY OUT_DIR HISTORY_DIR [SEED] [NO_RUN_FROM NO_RUN_TO]
#   HISTORY_DIR   a history made with CHILL_MOCK=1 (it is copied, never changed)
#   NO_RUN_...    a stretch without any run at all, as if GitHub had paused the schedule
# What goes wrong, drawn from SEED: hourly stations fall silent for 1 to 20 days; daily observers skip 1 to 12
# reports, and some of those arrive late; single downloads fail; now and then the airport service fails as a
# whole (that run must not publish); some days have no run.
# Copies of the published files for chosen days go to OUT_DIR/days/<date>, for a look at the page
# (tools/look_at_days.py). Every broken rule is printed as BROKEN; the exit status is 1 if there was one.

local({
  a <- commandArgs(trailingOnly = TRUE)
  first <- as.Date(a[1]); last <- as.Date(a[2]); out <- a[3]; hist_from <- a[4]
  seed <- if (length(a) >= 5) as.integer(a[5]) else 1L
  pause <- if (length(a) >= 7) as.Date(a[6:7]) else as.Date(c(NA, NA))
  unlink(out, recursive = TRUE); dir.create(file.path(out, "days"), recursive = TRUE)
  hist <- file.path(out, "history"); dir.create(hist); file.copy(list.files(hist_from, full.names = TRUE), hist)
  live <- file.path(out, "live"); new <- file.path(out, "new")            # what is published, and what a run makes

  # ---------------------------------------------------------------- what goes wrong
  set.seed(seed)
  st <- utils::read.csv("stations.csv", stringsAsFactors = FALSE)
  hourly <- st$id[st$kind == "hourly"]; daily <- st$id[st$kind == "daily"]
  airports <- st$id[st$network == "ASOS"]
  span <- as.integer(last - first)
  silent <- do.call(rbind, lapply(setdiff(hourly, "newport"), function(id) {
    from <- first + sort(sample.int(span, 3)); data.frame(id = id, from = from, to = from + sample(c(0:4, 8, 14, 20), 3) - 1 + 1) }))
  silent <- rbind(silent, data.frame(id = "newport", from = as.Date("2026-08-01"), to = as.Date("2099-01-01")))   # as in real life
  skipped <- do.call(rbind, lapply(daily, function(id) {
    from <- first + sort(sample.int(span, 8)); len <- sample(c(1, 1, 2, 3, 5, 7, 9, 12), 8)
    data.frame(id = id, from = from, to = from + len - 1, arrives = from + len + ifelse(stats::runif(8) < 0.4, 2, 9999)) }))
  gap_of <- function(id) if (id %in% daily) skipped[skipped$id == id, ] else silent[silent$id == id, ]
  cat("silent:\n"); print(silent[order(silent$from), ], row.names = FALSE); cat("skipped reports:\n"); print(skipped, row.names = FALSE)

  # ---------------------------------------------------------------- run_update.R inside this session
  today <- first
  say <- function(...) cat(format(today), " ", ..., "\n", sep = "")
  broken <- 0L; bad <- function(...) { broken <<- broken + 1L; cat("BROKEN ", format(today), "  ", ..., "\n", sep = "") }
  memo <- new.env(); want_curves <- FALSE
  g <- globalenv()
  assign("commandArgs", function(trailingOnly = FALSE) c(new, hist, live), envir = g)
  assign("quit", function(save = "no", status = 0, ...) stop(structure(class = c("run_failed", "error", "condition"), list(message = "not published", call = NULL))), envir = g)
  assign("source", function(file, ...) {
    base::source(file, ...)
    f <- basename(file)
    if (f == "util.R") assign("log_msg", function(...) { t <- paste0(...); if (grepl("on file now|missed|NOT PUBLISHING", t)) say("   ", t) }, envir = g)
    if (f == "seasons.R") {                       # the normals only change with the history: work them out once
      real <- g$normals_from
      assign("normals_from", function(m) { k <- paste(ncol(m), paste(colnames(m), collapse = ","), format(sum(m, na.rm = TRUE), digits = 15), format(sum(m[, ncol(m)], na.rm = TRUE), digits = 15))
        if (is.null(memo[[k]])) memo[[k]] <- real(m); memo[[k]] }, envir = g)
    }
    if (f == "outputs.R") { real_c <- g$season_curves; assign("season_curves", function(...) if (want_curves) real_c(...) else list(), envir = g) }
    if (f == "mock_sources.R") {
      mc <- g$mock_collect; md <- g$mock_daily
      assign("mock_collect", function(st, first_day, last_day) {
        x <- mc(st, first_day, last_day); day <- g$est_day(x$grid)
        for (j in seq_len(nrow(silent))) {
          off <- day >= silent$from[j] & day <= silent$to[j]; id <- silent$id[j]
          x$raw[[id]][off] <- NA
          for (v in names(x$extra[[id]])) x$extra[[id]][[v]][off] <- NA      # Kingston's backup goes down with it
        }
        x }, envir = g)
      assign("mock_daily", function(sid, from_day, to_day) {
        d <- md(sid, from_day, to_day); s <- skipped[skipped$id == st$id[match(sid, st$source_id)], ]
        for (j in seq_len(nrow(s))) if (today < s$arrives[j]) { i <- d$date >= s$from[j] & d$date <= s$to[j]; d$tmax_f[i] <- NA; d$tmin_f[i] <- NA }
        d$tmax_f[d$date > today] <- NA; d$tmin_f[d$date > today] <- NA
        d }, envir = g)
    }
    invisible(NULL)
  }, envir = g)
  Sys.setenv(CHILL_MOCK = "1")

  # ---------------------------------------------------------------- the days
  read <- function(...) jsonlite::fromJSON(file.path(live, "data", ...), simplifyVector = TRUE)
  before <- list(); runs <- 0L; failed <- 0L; norun <- 0L; kept_days <- 0L; grey_days <- 0L; last_live <- list(); back <- 0L
  turn <- function(d) { md <- format(d, "%m-%d"); md %in% c("12-31", "01-01", "01-02", "01-03", "01-15", "02-29", "03-01", "04-30", "05-01", "05-02", "05-03", "05-15", "05-16", "07-15", "08-31", "09-01", "09-02", "09-03",
                                                              "09-20", "10-31", "11-01", "11-02", "11-15", "11-16", "12-25") }
  for (d in as.list(seq(first, last, by = "day"))) {
    today <- d; day <- d - 1
    if ((!is.na(pause[1]) && d >= pause[1] && d <= pause[2]) || (!turn(d) && stats::runif(1) < 0.03)) { norun <- norun + 1L; next }
    fail <- character(0)
    if (!turn(d)) {
      if (stats::runif(1) < 0.03) fail <- airports
      for (id in c("kingston", "narragansett", daily)) if (stats::runif(1) < 0.03) fail <- c(fail, id)
    }
    Sys.setenv(CHILL_TODAY = format(d), CHILL_MOCK_FAIL = paste(fail, collapse = ","))
    want_curves <- turn(d); unlink(new, recursive = TRUE)
    ok <- tryCatch({ utils::capture.output(res <- { base::source("scripts/run_update.R", local = new.env(parent = g)); TRUE }) -> txt; txt <- grep("on file now|missed|NOT PUBL", txt, value = TRUE); if (length(txt)) cat(txt, sep = "\n"); TRUE },
                   run_failed = function(e) FALSE, error = function(e) { bad("the update stopped with an error: ", conditionMessage(e)); FALSE })
    runs <- runs + 1L
    # the tracker's own rule: publish only while at least half of the hourly stations have a complete day from the last two
    fresh <- vapply(hourly, function(id) { x <- gap_of(id); !(id %in% fail) && any(vapply(0:1, function(k) !any(x$from <= day - k & x$to >= day - k), TRUE)) }, TRUE)
    enough <- sum(fresh) >= length(fresh) / 2
    if (!ok) { failed <- failed + 1L; if (enough) bad("a run did not publish although most stations were there"); next }
    if (!enough) bad("a run published although most stations were missing")
    unlink(live, recursive = TRUE); file.rename(new, live)

    # ---------------------------------------------------------------- is it right?
    idx <- read("stations.json")
    if (idx$data_through != format(day)) bad("data_through is ", idx$data_through)
    fam_live <- c(chill = idx$chill_in_progress, heat = idx$heat_in_progress); label <- c(chill = idx$chill_season, heat = idx$heat_season)
    for (id in st$id) {
      s <- read("station", paste0(id, ".json")); kept <- id %in% fail
      if (kept) kept_days <- kept_days + 1L
      gaps <- gap_of(id); now_silent <- any(gaps$from <= day & gaps$to >= day)
      lag <- if (is.null(s$data_through)) NA else as.integer(day - as.Date(s$data_through))
      limit <- if (id %in% daily) 7 else 2
      want <- if (is.na(lag) || lag > limit) "grey" else if (lag > 0 || kept) "amber" else NULL
      if (!is.null(want) && s$status$level != want) bad(id, " is ", s$status$level, " (", s$status$text, "), expected ", want)
      if (is.null(want) && s$status$level == "grey") bad(id, " is grey although it is up to date")
      if (s$status$level == "grey") grey_days <- grey_days + 1L
      # back on the map by itself: two days after the last fault, no station may be missing
      calm <- !kept && !any(gaps$from <= day & gaps$to >= day - 2)
      if (calm && id %in% hourly && !is.na(lag) && lag > 0) bad(id, " has reported for days but is still behind (", s$data_through, ")")
      if (calm && s$status$level != "grey" && any(gaps$to == day - 3)) back <- back + 1L
      for (fam in c("chill", "heat")) {
        b <- s[[fam]]; m <- if (fam == "chill") "cp" else "gdd50"
        if (id == "newport" && is.null(b)) next
        if (is.null(b)) {
          young <- as.integer(day - (if (fam == "chill") as.Date(paste0(substr(label[[fam]], 1, 4), "-09-01")) else as.Date(paste0(label[[fam]], "-01-01")))) <= 25
          if (!young) bad(id, " has no ", fam, " numbers for ", label[[fam]])
          next
        }
        if (b$season != label[[fam]]) { if (!kept) bad(id, " shows season ", b$season, ", expected ", label[[fam]]); next }
        if (!kept && isTRUE(b$in_progress) != fam_live[[fam]]) bad(id, " ", fam, " in progress: ", b$in_progress)
        x <- b$this[[m]]; n <- length(b$dates)
        if (length(x) != n || anyNA(x) || as.integer(as.Date(b$last_day) - as.Date(b$first_day)) + 1L != n) bad(id, " ", fam, ": broken series")
        if (is.unsorted(x)) bad(id, " ", fam, ": the running total goes down")
        # yesterday's numbers must not change today, unless a gap has just been filled in
        key <- paste(id, fam); old <- before[[key]]
        if (!is.null(old) && old$season == b$season && !kept) {
          # one unit of the last digit is rounding: a season read back from the file has been rounded twice
          unit <- if (fam == "chill") 0.011 else 0.11
          p <- intersect(old$dates, b$dates); moved <- p[abs(old$x[match(p, old$dates)] - x[match(p, b$dates)]) > unit]
          # the newest day is provisional: a missing last hour, or a daily station's night, leans on the next morning
          moved <- setdiff(moved, utils::tail(old$dates, 1))
          near <- any(gaps$from <= day & gaps$to >= day - 25)
          if (length(moved) && !near) bad(id, " ", fam, ": ", length(moved), " past days changed, first ", moved[1])
        }
        before[[key]] <- list(season = b$season, dates = b$dates, x = x)
        if (!fam_live[[fam]] && !isTRUE(b$from_history)) last_live[[paste(id, fam, b$season)]] <- utils::tail(x, 1)
        if (isTRUE(b$from_history) && !is.null(last_live[[paste(id, fam, b$season)]]) && abs(utils::tail(x, 1) - last_live[[paste(id, fam, b$season)]]) > (if (fam == "chill") 0.011 else 0.11))
          bad(id, " ", fam, " ", b$season, ": filed with ", utils::tail(x, 1), ", last shown as ", last_live[[paste(id, fam, b$season)]])
        if (fam_live[[fam]] && !is.null(b$last$season)) {
          prev <- if (fam == "heat") as.character(as.integer(b$season) - 1) else { y <- as.integer(substr(b$season, 1, 4)); sprintf("%d-%02d", y - 1, y %% 100) }
          f <- utils::read.csv(file.path(hist, "seasons.csv"), stringsAsFactors = FALSE, colClasses = "character")
          f <- f[f$id == id & f$family == fam & f$season == prev, ]; full <- nrow(f) == 1 && as.integer(f$days) >= (if (fam == "chill") 212 else 274)
          if (b$last$season != prev && full) bad(id, " ", fam, ": last season is ", b$last$season, ", expected ", prev)
        }
      }
    }
    if (turn(d)) { dir.create(file.path(out, "days", format(d))); file.copy(list.files(live, full.names = TRUE), file.path(out, "days", format(d)), recursive = TRUE) }
    if (format(d, "%d") == "01") say("still running; broken rules so far: ", broken)
  }
  s <- utils::read.csv(file.path(hist, "seasons.csv"), stringsAsFactors = FALSE, colClasses = "character")
  added <- s[s$season >= "2026-27" & s$family == "chill" | s$season >= "2027" & s$family == "heat", c("id", "family", "season", "last", "days", "pct_filled", "usable", "note")]
  cat("\nseasons that went on file by themselves:\n"); print(added, row.names = FALSE)
  cat("\nruns ", runs, "; days without a run ", norun, "; runs that rightly published nothing ", failed, "; station-days on kept files ", kept_days,
      "; station-days off the map ", grey_days, "; returns to the map ", back, "\nBROKEN RULES: ", broken, "\n", sep = "")
  base::quit(status = if (broken) 1 else 0)
})
