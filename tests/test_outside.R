# test_outside.R
# The notes about the public page and the sources of silent stations.

library(testthat)

root <- Sys.getenv("CHILL_ROOT", ".")
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R", "history.R", "update.R", "outputs.R", "outside.R"))
  source(file.path(root, "R", f), local = FALSE)
says <- function(txt) function(url) txt
fails <- function(url) stop("HTTP 503")

test_that("the public page is compared with the update published last", {
  page <- '{"schema":1,"updated":"2026-12-29T11:10:47Z","stations":[]}'
  x <- look_at_page("2026-12-29T11:10:47Z", says(page))
  expect_equal(x$shows_update_of, "2026-12-29T11:10:47Z")
  expect_equal(x$days_behind, 0)
  expect_match(x$says, "published last$")
  expect_match(look_at_page("2026-12-29T17:59:00Z", says(page))$says, "one or two runs behind")
  old <- look_at_page("2027-01-02T11:10:47Z", says(page))
  expect_equal(old$days_behind, 4)
  expect_match(old$says, "publishing is not working")
})

test_that("a public page that cannot be read is said to be so, without an error", {
  expect_match(look_at_page("2026-12-29T11:10:47Z", fails)$says, "could not be read \\(HTTP 503\\)")
  expect_match(look_at_page("2026-12-29T11:10:47Z", says("<html>Not found</html>"))$says, "not with the tracker's data")
  expect_match(look_at_page(NULL, says('{"updated":"2026-12-29T11:10:47Z"}'))$says, "no earlier update")
  asked <- NULL
  look_at_page("2026-12-29T11:10:47Z", function(url) { asked <<- url; "{}" }, now = as.POSIXct("2026-12-29 18:00:00", tz = "UTC"))
  expect_equal(asked, "https://villoutalab.github.io/chill-tracker/data/stations.json?look=20261229180000")
})

test_that("the newest day of a daily station is the end of its record", {
  txt <- '{"meta":[{"name":"WEST THOMPSON DAM","valid_daterange":[["1965-08-01","2026-12-23"],["1965-08-01","2026-12-22"]]}]}'
  expect_equal(parse_acis_range(txt), as.Date("2026-12-23"))
  expect_true(is.na(parse_acis_range('{"meta":[{"name":"X","valid_daterange":[[],[]]}]}')))
  expect_true(is.na(parse_acis_range('{"meta":[]}')))
  expect_error(parse_acis_range('{"error":"no data"}'), "no data")
})

# a small list of stations as the page reads it
index <- list(
  list(id = "kingston", kind = "hourly", data_through = "2026-12-28", status = list(level = "ok")),
  list(id = "blockisland", kind = "hourly", data_through = "2026-12-27", status = list(level = "amber")),
  list(id = "westerly", kind = "hourly", data_through = "2026-12-26", status = list(level = "amber")),
  list(id = "smithfield", kind = "hourly", data_through = "2026-12-24", status = list(level = "grey")),
  list(id = "newport", kind = "hourly", data_through = NULL, status = list(level = "grey")),
  list(id = "nfoster", kind = "daily", data_through = "2026-12-27", status = list(level = "amber")),
  list(id = "wthompson", kind = "daily", data_through = "2026-12-22", status = list(level = "amber")))
st <- load_stations(root)

test_that("only silent and late stations are asked about", {
  expect_setequal(silent_ones(index, st, "2026-12-28"), c("westerly", "smithfield", "newport", "wthompson"))
})

now <- as.POSIXct("2026-12-29 18:00:00", tz = "UTC")
reports <- function(...) data.frame(station = c("SFZ", "SFZ", "WST", "WST"), temp_c = c(5, 5, 8, 8), stringsAsFactors = FALSE,
  time = as.POSIXct(c("2026-12-25 00:53", "2026-12-25 01:31", "2026-12-26 04:53", "2026-12-29 17:53"), tz = "UTC"))

test_that("a silent source and a source with newer temperatures are told apart", {
  asked <- NULL
  x <- look_at_sources(index, st, "2026-12-28", tempfile("no-files-"), now = now,
                       iem = function(stations, from, to) { asked <<- list(stations, from, to); reports() }, acis = function(sid) as.Date("2026-12-23"))
  names(x) <- vapply(x, function(s) s$id, "")
  expect_setequal(asked[[1]], c("SFZ", "WST", "UUU"))                      # one request for all airports
  expect_equal(asked[[3]], now)
  expect_equal(x$smithfield$newest_temperature_at_source, "2026-12-25T01:31:00Z")
  expect_match(x$smithfield$says, "nothing newer either")
  expect_match(x$wthompson$says, "nothing newer either")
  expect_equal(x$wthompson$newest_temperature_at_source, "2026-12-23")
  expect_equal(x$westerly$newest_temperature_at_source, "2026-12-29T17:53:00Z")
  expect_match(x$westerly$says, "newer temperatures than the tracker")
  expect_match(x$newport$says, "no temperature in the last 10 days either")
  expect_null(x$newport$newest_temperature_at_source)
})

test_that("a source that does not answer is said to be so, and the others are still asked", {
  x <- look_at_sources(index, st, "2026-12-28", tempfile("no-files-"), now = now, iem = function(...) stop("HTTP 503"), acis = function(sid) as.Date("2026-12-23"))
  names(x) <- vapply(x, function(s) s$id, "")
  expect_match(x$smithfield$says, "did not answer \\(HTTP 503\\)")
  expect_match(x$wthompson$says, "nothing newer either")
})

test_that("Kingston and the USDA site are asked across the turn of the year", {
  years <- NULL; ny <- as.POSIXct("2027-01-03 12:00:00", tz = "UTC")
  x <- newest_at_sources(st[st$id %in% c("kingston", "narragansett"), ], ny,
    uscrn = function(name, y) { years <<- y; data.frame(time = ny - c(7200, 3600), t_calc = c(1, NA), t_avg = c(1, NA)) },
    awdb = function(triplet, from, to) data.frame(time = as.POSIXct(character(0), tz = "UTC"), temp_c = numeric(0)))
  expect_equal(years, c(2026L, 2027L))
  expect_equal(x$kingston, ny - 7200)
  expect_true(is.na(x$narragansett))
})

test_that("measured hours of the last two days are counted, filled ones are not", {
  d <- tempfile("site-"); dir.create(file.path(d, "data", "csv"), recursive = TRUE)
  t <- seq(as.POSIXct("2026-12-26 01:00", tz = "UTC"), as.POSIXct("2026-12-29 00:00", tz = "UTC"), by = "hour")
  flag <- rep("N", length(t)); flag[t > as.POSIXct("2026-12-28 12:00", tz = "UTC")] <- ""
  writeLines(c("# a note", "time_est,temp_c,temp_f,flag,rejected", paste0(format(t, "%Y-%m-%d %H:%M"), ",1.0,33.8,", flag, ",")),
             file.path(d, "data", "csv", "smithfield_hourly.csv"))
  expect_equal(measured_lately(d, "smithfield", "2026-12-28"), 12)
  expect_null(measured_lately(d, "wthompson", "2026-12-28"))
  # a station that is sending again: the tracker measured some hours, but no whole day yet
  back <- look_at_sources(index, st, "2026-12-28", d, ids = "smithfield", now = now,
                          iem = function(...) data.frame(station = "SFZ", time = now - 420, temp_c = 8, stringsAsFactors = FALSE))
  expect_match(back[[1]]$says, "sending again")
})
