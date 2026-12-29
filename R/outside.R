# outside.R
# What can be seen from outside the tracker, written down for whoever looks
# after it: which update the public page is showing, and how new the newest
# temperature is at the source of every station that has gone silent.
#
# With these notes the log of a run is enough to tell an outage at a weather
# station, which ends by itself, from a fault of the tracker, which does not,
# and to see that the page is really being refreshed. The notes go to the log
# only. They change no number, and a failure here never stops a run.

PUBLIC_PAGE <- "https://villoutalab.github.io/chill-tracker/"
LOOK_BACK_DAYS <- 10

# One quick question to the outside: few tries and short waits.
ask <- function(url) http_get(url, tries = 2, pause = 5, timeout = 30)

stamp_utc <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(as.POSIXct(NA_real_, tz = "UTC"))
  as.POSIXct(as.character(x[[1]]), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
}
say_utc <- function(t) if (is.na(t)) NULL else format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---------------------------------------------------------------------------
# The public page
# ---------------------------------------------------------------------------

# `published` is the time stamp of the update that was published last, before
# this run. The page normally shows exactly that one. Publishing is a separate
# job, so one run behind can happen; more than that means it is not working.
look_at_page <- function(published, get = ask, page = PUBLIC_PAGE, now = Sys.time()) {
  out <- list(address = page, shows_update_of = NULL, published_last = published, days_behind = NULL, says = "")
  txt <- tryCatch(get(paste0(page, "data/stations.json?look=", format(now, "%Y%m%d%H%M%S", tz = "UTC"))), error = function(e) e)
  if (inherits(txt, "error")) {
    out$says <- paste0("the public page could not be read (", conditionMessage(txt), ")")
    return(out)
  }
  shown <- stamp_utc(tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE)$updated, error = function(e) NULL))
  if (is.na(shown)) { out$says <- "the public page answered, but not with the tracker's data"; return(out) }
  out$shows_update_of <- say_utc(shown)
  behind <- as.numeric(difftime(stamp_utc(published), shown, units = "days"))
  if (is.na(behind)) { out$says <- "the public page answers; there was no earlier update to compare it with"; return(out) }
  out$days_behind <- round(max(behind, 0), 2)
  out$says <- if (behind <= 0) "the public page shows the update that was published last"
              else if (behind <= 1.25) "the public page is one or two runs behind the update that was published last"
              else paste0("the public page is ", round(behind, 1), " days behind: publishing is not working")
  out
}

# ---------------------------------------------------------------------------
# The sources of silent stations
# ---------------------------------------------------------------------------

# The newest day with a high or a low that RCC-ACIS holds for a daily station.
ask_acis <- function(sid) parse_acis_range(ask(paste0(ACIS_URL, "/StnMeta?sids=", sid, "&meta=name,valid_daterange&elems=maxt,mint")))

parse_acis_range <- function(txt) {
  js <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (!is.null(js$error)) stop("RCC-ACIS error: ", js$error)
  ends <- unlist(lapply(js$meta, function(m) lapply(m$valid_daterange, function(r) if (length(r) == 2) r[[2]])))
  if (length(ends) == 0) return(as.Date(NA))
  max(as.Date(ends), na.rm = TRUE)
}

# The newest temperature at the source of each station in `rows`, up to this
# moment (the update itself stops at the end of yesterday): a time (UTC) for
# hourly stations, a date for daily ones, NA when there was none in the last
# days, or the error of a source that did not answer. All airports go in one
# request, because their service refuses contact after a few quick ones.
newest_at_sources <- function(rows, now = Sys.time(), iem = fetch_iem, acis = ask_acis, awdb = fetch_awdb_hourly, uscrn = fetch_uscrn) {
  newest <- function(t) if (length(t)) max(t) else as.POSIXct(NA_real_, tz = "UTC")
  from <- now - LOOK_BACK_DAYS * 86400
  air <- rows$source_id[rows$network == "ASOS"]
  reports <- if (length(air)) tryCatch(iem(air, from, now), error = function(e) e)
  out <- lapply(seq_len(nrow(rows)), function(i) tryCatch(switch(rows$network[i],
    ASOS = if (inherits(reports, "error")) reports else newest(reports$time[reports$station == rows$source_id[i]]),
    COOP = acis(rows$source_id[i]),
    SCAN = newest(awdb(rows$source_id[i], from, now)$time),
    USCRN = {
      d <- uscrn(rows$source_id[i], unique(as.integer(format(c(from, now), "%Y", tz = "UTC"))))
      newest(d$time[!is.na(d$t_calc) | !is.na(d$t_avg)])
    },
    stop("there is no way to ask this source")), error = function(e) e))
  names(out) <- rows$id
  out
}

# Which stations to ask about: grey ones, and those that are further behind than
# a late report explains. `index` is the list of stations in data/stations.json.
silent_ones <- function(index, st, last_day) {
  asked <- vapply(index, function(s) {
    if (is.null(s$data_through) || identical(s$status$level, "grey")) return(TRUE)
    as.integer(as.Date(last_day) - as.Date(s$data_through)) > (if (identical(s$kind, "daily")) 3L else 1L)
  }, TRUE)
  intersect(st$id, vapply(index[asked], function(s) s$id, ""))
}

# How many hours of the last two days the tracker itself measured at a station,
# from its hourly file: more than zero means that the station is coming back.
measured_lately <- function(site_dir, id, last_day) {
  f <- file.path(site_dir, "data", "csv", paste0(id, "_hourly.csv"))
  if (!file.exists(f)) return(NULL)
  h <- utils::read.csv(f, comment.char = "#", stringsAsFactors = FALSE, colClasses = "character")
  t <- as.POSIXct(h$time_est, tz = "UTC", format = "%Y-%m-%d %H:%M")
  late <- !is.na(t) & t > as.POSIXct(as.Date(last_day) - 1, tz = "UTC")
  sum(late & nzchar(h$temp_c) & !is.na(h$temp_c) & (is.na(h$flag) | h$flag == ""))
}

look_at_sources <- function(index, st, last_day, site_dir, ids = silent_ones(index, st, last_day), now = Sys.time(), ...) {
  rows <- st[match(ids, st$id), ]
  answers <- newest_at_sources(rows, now, ...)
  lapply(ids, function(id) {
    s <- Filter(function(x) identical(x$id, id), index)
    has <- if (length(s)) s[[1]]$data_through else NULL
    lately <- measured_lately(site_dir, id, last_day)
    out <- list(id = id, tracker_has_days_through = has, newest_temperature_at_source = NULL,
                hours_measured_in_the_last_two_days = lately, says = "")
    t <- answers[[id]]
    if (inherits(t, "error")) { out$says <- paste0("the source did not answer (", conditionMessage(t), ")"); return(out) }
    if (is.na(t)) { out$says <- paste0("the source has no temperature in the last ", LOOK_BACK_DAYS, " days either"); return(out) }
    daily <- inherits(t, "Date")
    out$newest_temperature_at_source <- if (daily) as.character(t) else say_utc(t)
    # the tracker counts whole days in Eastern Standard Time; a morning report completes the day before it
    ahead <- if (is.null(has)) Inf else as.integer((if (daily) t - 1 else est_day(t)) - as.Date(has))
    out$says <- if (ahead <= 1) "the source has nothing newer either"
                else if (!is.null(lately) && lately > 0) "the station is sending again and the tracker is reading it; it returns to the map after its first whole day"
                else "the source has newer temperatures than the tracker"
    out
  })
}
