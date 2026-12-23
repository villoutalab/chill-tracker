# run_history.R
# Computes finished seasons that the history does not hold yet, one block year
# at a time, and saves after every block so that an interrupted run loses little.
#
# Usage: Rscript scripts/run_history.R [HISTORY_DIR] [FIRST_YEAR] [LAST_YEAR]
#   FIRST_YEAR  first block year (default: 21 years back). Block year Y holds the
#               chill season that ended in spring Y and the heat season of Y.
# CHILL_TODAY=YYYY-MM-DD makes the run behave as if it were that day (for tests).
# CHILL_REDO=1 recomputes seasons that are already stored.

args <- commandArgs(trailingOnly = TRUE)
history_dir <- if (length(args) >= 1) args[1] else "history"
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R", "history.R", "update.R"))
  source(file.path("R", f))
options(chill.iem_pause = 30)      # one airport request per block year, then a pause
mock <- nzchar(Sys.getenv("CHILL_MOCK"))
if (mock) source(file.path("tests", "mock_sources.R"))

today <- if (nzchar(Sys.getenv("CHILL_TODAY"))) as.Date(Sys.getenv("CHILL_TODAY")) else est_today()
this_year <- as.integer(format(today, "%Y"))
first_year <- if (length(args) >= 2) as.integer(args[2]) else this_year - HISTORY_SEASONS
last_year <- if (length(args) >= 3) as.integer(args[3]) else this_year
st <- load_stations()
store <- load_store(history_dir, st)
before <- nrow(store$seasons)
log_msg("history build as of ", format(today), ": block years ", first_year, " to ", last_year, " (code ", CODE_VERSION(), ")")

for (year in seq(last_year, first_year)) {          # newest first: the latest seasons matter most
  n0 <- nrow(store$seasons)
  store <- tryCatch(
    if (mock) build_history_year(store, st, year, today, mock_collect, mock_daily, redo = nzchar(Sys.getenv("CHILL_REDO")))
    else build_history_year(store, st, year, today, redo = nzchar(Sys.getenv("CHILL_REDO"))),
    error = function(e) { log_msg("block ", year, " FAILED: ", conditionMessage(e)); store })
  if (nrow(store$seasons) != n0 || nzchar(Sys.getenv("CHILL_REDO"))) {
    save_store(history_dir, store)
    log_msg("  saved; the history now holds ", sum(store$seasons$days > 0), " station-seasons")
  }
}

s <- store$seasons[store$seasons$days > 0, ]
log_msg("done: ", nrow(store$seasons) - before, " rows added")
if (nrow(s)) {
  cat("\nUsable seasons per station (of those stored):\n")
  tab <- aggregate(cbind(stored = 1, usable = as.integer(s$usable)) ~ id + family, data = s, FUN = sum)
  print(tab[order(tab$family, tab$id), ], row.names = FALSE)
}
