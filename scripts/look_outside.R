# look_outside.R
# After the update: notes what the public page is showing and what the sources
# of silent stations have (see R/outside.R). The notes are published with the
# run's log, on the branch "log-update", for the weekly check and for whoever
# looks after the tracker. They are not part of the page.
#
# Usage: Rscript scripts/look_outside.R SITE_DIR PREVIOUS_DIR OUT_FILE
#   SITE_DIR      today's results; when they are missing, PREVIOUS_DIR is used
#   PREVIOUS_DIR  the files that were published last, before this run
# LOOK_AT=all asks the source of every station, not only of silent ones: a test
# of all the addresses, used on working branches.

args <- commandArgs(trailingOnly = TRUE)
site_dir <- args[1]; prev_dir <- args[2]; out_file <- args[3]
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R", "history.R", "update.R", "outputs.R", "outside.R"))
  source(file.path("R", f))

read_index <- function(dir) {
  f <- file.path(dir, "data", "stations.json")
  if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
}
today <- read_index(site_dir); before <- read_index(prev_dir)
use <- if (is.null(today)) before else today
if (is.null(use)) stop("no list of stations in ", site_dir, " or ", prev_dir)
if (is.null(today)) site_dir <- prev_dir
st <- load_stations()

options(chill.tries = 2, chill.pause = 5, chill.timeout = 45)   # a quick look, not a download that has to succeed

# written after every step, so that a slow source cannot take the other notes with it
found <- list(looked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), public_page = look_at_page(before$updated), silent_or_late_stations = list())
log_msg(found$public_page$says, if (!is.null(found$public_page$shows_update_of)) paste0(" (", found$public_page$shows_update_of, ")"))
write_json(found, out_file)
ids <- if (identical(Sys.getenv("LOOK_AT"), "all")) st$id else silent_ones(use$stations, st, use$data_through)
for (net in intersect(c("ASOS", "COOP", "USCRN", "SCAN"), st$network[st$id %in% ids])) {
  for (s in look_at_sources(use$stations, st, use$data_through, site_dir, ids[st$network[match(ids, st$id)] == net])) {
    log_msg(sprintf("  %-13s tracker through %s, newest at the source %s: %s", s$id,
      if (is.null(s$tracker_has_days_through)) "none" else s$tracker_has_days_through,
      if (is.null(s$newest_temperature_at_source)) "none" else s$newest_temperature_at_source, s$says))
    found$silent_or_late_stations[[length(found$silent_or_late_stations) + 1]] <- s
  }
  write_json(found, out_file)
}
