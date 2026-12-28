# run_update.R
# The daily update. Downloads the seasons in progress for every station,
# computes all models, runs the checks and writes the files for the page.
#
# Usage: Rscript scripts/run_update.R [OUT_DIR] [HISTORY_DIR] [PREVIOUS_DIR]
#   PREVIOUS_DIR  the files published by the last good run. When a station's
#                 source cannot be reached today, its previous files are kept
#                 and marked, instead of showing an empty station.
# The exit status is 0 only if the checks pass; the workflow publishes only then.
# A season that has just ended is shown from the live data and goes on file in
# HISTORY_DIR by itself two weeks later (see file_season). The history is
# written only when everything passed; the workflow commits it.
# CHILL_TODAY=YYYY-MM-DD makes the run behave as if it were that day (for tests).
# CHILL_MOCK_FAIL=id,id (with CHILL_MOCK) pretends those stations' downloads failed.

args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) >= 1) args[1] else "site"
history_dir <- if (length(args) >= 2) args[2] else "history"
prev_dir <- if (length(args) >= 3 && dir.exists(args[3])) args[3] else NULL
for (f in c("models.R", "util.R", "fetch.R", "hourly.R", "seasons.R", "pipeline.R", "history.R", "update.R", "outputs.R"))
  source(file.path("R", f))
if (nzchar(Sys.getenv("CHILL_MOCK"))) source(file.path("tests", "mock_sources.R"))

run_time <- Sys.time()
today <- if (nzchar(Sys.getenv("CHILL_TODAY"))) as.Date(Sys.getenv("CHILL_TODAY")) else est_today(run_time)
last_day <- today - 1
st <- load_stations()
store <- load_store(history_dir, st)
stored <- store                                          # what is on file, to see later what was added
log_msg("update for data through ", format(last_day), " (code ", CODE_VERSION(), "); history holds ",
        sum(store$seasons$days > 0), " station-seasons")

chill_label <- chill_season_shown(last_day); heat_label <- heat_season_shown(last_day)
chill_live <- !is.na(chill_season_of(last_day)); heat_live <- !is.na(heat_season_of(last_day))
# a season that is over and not on file yet is still computed from the downloads, like one in progress
new_chill <- if (chill_live) st$id else unfiled(store, st, "chill", chill_label)
new_heat <- if (heat_live) st$id else unfiled(store, st, "heat", heat_label)
starts <- c(if (length(new_chill)) chill_season_start(chill_label), if (length(new_heat)) heat_season_start(heat_label))
first_day <- min(starts) - 4
said <- function(live, new) if (live) " (in progress)" else if (length(new)) paste0(" (finished, not on file yet at ", length(new), " stations)") else " (finished)"
log_msg("chill season ", chill_label, said(chill_live, new_chill), "; heat season ", heat_label, said(heat_live, new_heat),
        "; downloading from ", format(first_day))

cs <- if (nzchar(Sys.getenv("CHILL_MOCK"))) {
  fail <- strsplit(Sys.getenv("CHILL_MOCK_FAIL"), ",")[[1]]
  compute_stations(st, first_day, last_day,
                   function(...) { x <- mock_collect(...); for (id in intersect(fail, names(x$raw))) x$raw[[id]][] <- NA; x$failed <- intersect(fail, names(x$raw)); x },
                   function(sid, ...) if (sid %in% st$source_id[st$id %in% fail]) stop("pretended failure") else mock_daily(sid, ...))
} else compute_stations(st, first_day, last_day)

# Put on file what is due. The season before the ones on show is fetched only if it was missed (see overdue_block).
missed <- overdue_block(store, st, today)
if (!is.na(missed)) store <- tryCatch(
  if (nzchar(Sys.getenv("CHILL_MOCK"))) build_history_year(store, st, missed, today, mock_collect, mock_daily) else build_history_year(store, st, missed, today),
  error = function(e) { log_msg("  the missed season of block year ", missed, " could not be fetched: ", conditionMessage(e)); store })
due <- store
if (!chill_live) due <- file_season(due, st, cs, "chill", chill_label, today)
if (!heat_live) due <- file_season(due, st, cs, "heat", heat_label, today)

# A station whose download failed today keeps the files of the last good run.
# Returns the entry for the map's index, or NULL when there is nothing to keep.
keep_previous <- function(id) {
  if (is.null(prev_dir)) return(NULL)
  pf <- file.path(prev_dir, "data", "station", paste0(id, ".json"))
  if (!file.exists(pf)) return(NULL)
  doc <- tryCatch(jsonlite::fromJSON(pf, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(doc) || is.null(doc$data_through)) return(NULL)
  same_season <- function(b, label) is.null(b) || identical(b$season, label)
  if (!same_season(doc$chill, chill_label) || !same_season(doc$heat, heat_label)) return(NULL)   # not across a season change
  lag <- as.integer(last_day - as.Date(doc$data_through))
  doc$status <- list(level = if (lag > silent_after(doc$kind)) "grey" else "amber",
                     text = paste0("Source not reachable today. Showing data through ", format(as.Date(doc$data_through), "%b %d")))
  write_json(doc, file.path(out_dir, "data", "station", paste0(id, ".json")))
  csvs <- list.files(file.path(prev_dir, "data", "csv"), pattern = paste0("^", id, "_"), full.names = TRUE)
  dir.create(file.path(out_dir, "data", "csv"), showWarnings = FALSE, recursive = TRUE)
  file.copy(csvs, file.path(out_dir, "data", "csv"), overwrite = TRUE)
  newest <- function(b, m) if (is.null(b) || is.null(b$this[[m]])) NULL else utils::tail(unlist(b$this[[m]]), 1)   # read back from a file: plain lists
  list(id = id, map_name = doc$map_name, state = doc$state, kind = doc$kind, lat = doc$lat, lon = doc$lon, status = doc$status,
       data_through = doc$data_through, cp = newest(doc$chill, "cp"), ch = newest(doc$chill, "ch"), gdd50 = newest(doc$heat, "gdd50"),
       cp_vs_normal_days = doc$chill$vs_normal_days$cp, gdd50_vs_normal_days = doc$heat$vs_normal_days$gdd50)
}

index <- list(); engine_input <- list(); problems <- character(0); warnings <- character(0); kept <- character(0)
for (i in seq_len(nrow(st))) {
  id <- st$id[i]; r <- cs$res[[id]]
  # every past season day by day, one small file per model, for the page's "Compare with" menu
  for (fam in c("chill", "heat")) {
    for (cv in season_curves(id, fam, if (fam == "chill") chill_label else heat_label, store))
      write_json(cv, file.path(out_dir, "data", "seasons", id, paste0(cv$model, ".json")))
  }
  if (id %in% cs$failed) {
    entry <- keep_previous(id)
    if (!is.null(entry)) {
      index[[length(index) + 1]] <- entry; kept <- c(kept, id)
      log_msg(sprintf("  %-13s download failed; kept the previous files, data through %s", id, entry$data_through))
      next
    }
  }
  cur_chill <- if (id %in% new_chill) station_season(st[i, ], r, "chill", chill_label, last_day) else NULL
  cur_heat <- if (id %in% new_heat) station_season(st[i, ], r, "heat", heat_label, last_day) else NULL
  b_chill <- season_block(id, "chill", chill_label, chill_live, cur_chill, store)
  b_heat <- season_block(id, "heat", heat_label, heat_live, cur_heat, store)
  status <- station_status(st[i, ], r$data_through, last_day, list(b_chill, b_heat))
  src <- SOURCE_INFO[[st$network[i]]]
  doc <- list(schema = 1, id = id, map_name = st$map_name[i], station_name = st$station_name[i], state = st$state[i],
              kind = st$kind[i], network = st$network[i], source_id = st$source_id[i], lat = st$lat[i], lon = st$lon[i],
              source = list(label = src$label, url = src$url),
              updated = format(run_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), code_version = CODE_VERSION(),
              data_through = if (is.na(r$data_through)) NULL else as.character(r$data_through),
              status = status, chill = b_chill, heat = b_heat)
  write_json(doc, file.path(out_dir, "data", "station", paste0(id, ".json")))

  # one number for the map's index: taken out of the series, which is marked to be written as a list
  last_of <- function(b, m) if (is.null(b) || is.null(b$this[[m]])) NULL else utils::tail(as.vector(unclass(b$this[[m]])), 1)
  index[[length(index) + 1]] <- list(id = id, map_name = st$map_name[i], state = st$state[i], kind = st$kind[i],
    lat = st$lat[i], lon = st$lon[i], status = status,
    data_through = if (is.na(r$data_through)) NULL else as.character(r$data_through),
    cp = last_of(b_chill, "cp"), ch = last_of(b_chill, "ch"), gdd50 = last_of(b_heat, "gdd50"),
    cp_vs_normal_days = if (is.null(b_chill)) NULL else b_chill$vs_normal_days$cp,
    gdd50_vs_normal_days = if (is.null(b_heat)) NULL else b_heat$vs_normal_days$gdd50)

  # downloads
  for (fam in c("chill", "heat")) {
    cur <- if (fam == "chill") cur_chill else cur_heat
    if (is.null(cur)) next
    tot <- cur$totals
    for (m in setdiff(names(tot), c("date", "tmax_f", "tmin_f"))) tot[[m]] <- round(tot[[m]], model_digits(m))
    tot$day_complete <- !(tot$date %in% cur$incomplete_days)
    write_csv_download(tot, file.path(out_dir, "data", "csv", sprintf("%s_%s_%s_daily.csv", id, fam, if (fam == "chill") chill_label else heat_label)),
                       st[i, ], paste0(if (fam == "chill") "Winter chill, running totals by day, season " else "Heat, running totals by day, season ",
                                       if (fam == "chill") chill_label else heat_label), run_time)
  }
  if (r$kind == "hourly") {
    h <- r$p$hourly
    h <- h[est_day(h$time) >= min(starts) & est_day(h$time) <= last_day, ]
    hh <- data.frame(time_est = format(h$time + EST_OFFSET_S, "%Y-%m-%d %H:%M", tz = "UTC"), temp_c = h$temp_c,
                     temp_f = round(c_to_f(h$temp_c), 1), flag = h$flag, rejected = h$rejected, stringsAsFactors = FALSE)
    write_csv_download(hh, file.path(out_dir, "data", "csv", paste0(id, "_hourly.csv")), st[i, ],
                       "Hourly air temperature used by the tracker (hour ending at the time shown, Eastern Standard Time; flag I = interpolated, N = estimated from a neighbor, B = backup station, M = missing)", run_time)
    if (!is.null(cur_chill)) engine_input[[id]] <- cur_chill$hourly else if (!is.null(cur_heat)) engine_input[[id]] <- cur_heat$hourly
  }
  log_msg(sprintf("  %-13s through %s  %-5s  cp %s  ch %s  gdd50 %s  filled %s%%", id, format(r$data_through), status$level,
                  format(last_of(b_chill, "cp")), format(last_of(b_chill, "ch")), format(last_of(b_heat, "gdd50")),
                  format(if (is.null(b_chill)) NA else b_chill$pct_filled)))
}

# ---------------------------------------------------------------- checks
log_msg("checks")
eng <- engine_check(engine_input)
if (eng$ran) {
  log_msg("  reference engine chillR ", eng$version, ": largest differences"); print(eng$table, row.names = FALSE)
  if (!eng$ok) problems <- c(problems, "our totals differ from chillR on the same hours")
} else log_msg("  chillR is not installed here, so the hour-by-hour comparison was skipped")

sm <- if (nzchar(Sys.getenv("CHILL_MOCK"))) NULL else tryCatch(source_match(st, cs$res, last_day), error = function(e) { log_msg("  source match failed: ", conditionMessage(e)); NULL })
if (!is.null(sm)) { log_msg("  our daily highs and lows minus the official ones (F), last 30 days"); print(sm, row.names = FALSE) }
verdict <- judge_source_match(sm)
problems <- c(problems, verdict$problems); warnings <- c(warnings, verdict$warnings)
for (w in warnings) log_msg("  warning: ", w)

hourly_ids <- st$id[st$kind == "hourly"]
fresh <- vapply(hourly_ids, function(id) !(id %in% kept) && isTRUE(cs$res[[id]]$data_through >= last_day - 1), TRUE)
log_msg("  hourly stations with data through ", format(last_day - 1), " or later: ", sum(fresh), " of ", length(fresh))
if (sum(fresh) < length(fresh) / 2) problems <- c(problems, "fewer than half of the hourly stations have recent data")
if (length(cs$notes)) { log_msg("notes:"); for (n in cs$notes) log_msg("  ", n) }

write_json(list(schema = 1, updated = format(run_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), data_through = as.character(last_day),
                code_version = CODE_VERSION(), chill_season = chill_label, heat_season = heat_label,
                chill_in_progress = chill_live, heat_in_progress = heat_live, stations = index),
           file.path(out_dir, "data", "stations.json"))
write_json(list(updated = format(run_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), data_through = as.character(last_day),
                code_version = CODE_VERSION(), ok = length(problems) == 0, problems = as.list(problems), warnings = as.list(warnings),
                notes = as.list(cs$notes), kept_from_previous_run = as.list(kept),
                daily_stations = lapply(st$id[st$kind == "daily"], function(id) { r <- cs$res[[id]]
                  list(id = id, hour_on_file = r$obs_hour, highs_a_day_late_share = r$late_share, basis = r$basis, months = r$months) }),
                engine_check = list(ran = eng$ran, ok = eng$ok, chillR = if (eng$ran) eng$version else NULL,
                                    largest = if (is.null(eng$table)) NULL else eng$table),
                source_match = sm, fresh_hourly_stations = sum(fresh), hourly_stations = length(fresh)),
           file.path(out_dir, "data", "status.json"))

if (length(problems)) {
  log_msg("NOT PUBLISHING: ", paste(problems, collapse = "; "))
  quit(status = 1)
}

# everything passed: write the seasons that went on file today
filed <- due$seasons[!(paste(due$seasons$id, due$seasons$family, due$seasons$season) %in% paste(stored$seasons$id, stored$seasons$family, stored$seasons$season)), ]
if (nrow(filed)) {
  save_store(history_dir, due, only = intersect(unique(paste0(filed$id, "_", filed$family)), names(due$tables)))
  for (k in unique(paste(filed$family, filed$season))) {
    f <- filed[paste(filed$family, filed$season) == k, ]
    log_msg("on file now: ", k, " at ", sum(f$days > 0), " stations", if (any(f$days == 0)) paste0("; nothing to file at ", paste(f$id[f$days == 0], collapse = ", ")))
  }
}
log_msg("all checks passed")
