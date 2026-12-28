# outputs.R
# Files for the tracker page: one JSON per station, an index for the map,
# CSV downloads and a status file.

SOURCE_INFO <- list(
  USCRN = list(label = "NOAA NCEI, U.S. Climate Reference Network", url = "https://www.ncei.noaa.gov/access/crn/"),
  ASOS = list(label = "NWS/FAA airport station, from the Iowa Environmental Mesonet archive", url = "https://mesonet.agron.iastate.edu/request/download.phtml"),
  SCAN = list(label = "USDA NRCS Soil Climate Analysis Network", url = "https://wcc.sc.egov.usda.gov/nwcc/site?sitenum=3053"),
  COOP = list(label = "NWS Cooperative Observer station, from RCC-ACIS", url = "https://www.rcc-acis.org/"))

num <- function(x, digits) { x <- round(as.numeric(x), digits); x[!is.finite(x)] <- NA; x }
# A series for the page: written as a list even when it holds a single value. Without this a season's first
# day (Jan 2 for heat, Sept 2 for chill) went out as a bare number and a bare date, which the page cannot read.
series <- function(x) I(x)

# One family ("chill" or "heat") of one station for the page.
#   cur    result of station_season() for the shown season, or NULL
#   store  history
season_block <- function(id, family, label, in_progress, cur, store) {
  models <- if (family == "chill") CHILL_MODELS else HEAT_MODELS
  keys <- season_keys(family)
  from_history <- FALSE
  if (is.null(cur)) {                                   # a finished season kept in the history
    h <- store$tables[[paste0(id, "_", family)]]
    h <- if (is.null(h)) NULL else h[h$season == label, ]
    if (is.null(h) || nrow(h) == 0) return(NULL)
    srow <- store$seasons[store$seasons$id == id & store$seasons$family == family & store$seasons$season == label, ]
    cur <- list(totals = h, pct_filled = srow$pct_filled[1], estimated = isTRUE(srow$pct_filled[1] > 5),
                note = srow$note[1], incomplete_days = as.Date(character(0)), kind_note = "")
    from_history <- TRUE
  }
  tot <- cur$totals
  dates <- tot$date
  today_key <- md_key(max(dates))
  today_index <- match(today_key, keys)
  # A season that began more than two weeks late (a station that started or came back in mid-season)
  # cannot be held against a normal. Two weeks cost almost nothing: early September brings no chill,
  # early January no heat.
  season_start <- if (family == "chill") chill_season_start(label) else heat_season_start(label)
  comparable <- as.integer(min(dates) - season_start) <= 15

  prev <- seasons_before(store, id, family, label)
  prev <- prev[prev$days > 0, ]                         # seasons without data are not shown
  prev_usable <- prev[prev$usable, ]
  # "Last season" is the newest one that ran from start to end (give or take two weeks). A season that a station
  # only joined or left on the way (North Foster's heat of 2026 begins on Sept 13) would be drawn as if it were whole.
  first_of <- if (family == "chill") chill_season_start else heat_season_start
  end_of <- if (family == "chill") chill_season_end else heat_season_end
  whole <- vapply(seq_len(nrow(prev)), function(i) as.Date(prev$first[i]) <= first_of(prev$season[i]) + 15 && as.Date(prev$last[i]) >= end_of(prev$season[i]) - 15, TRUE)
  last_label <- utils::tail(prev$season[whole], 1)

  this <- list(); last <- list(); normal <- list(); vs <- list()
  past <- lapply(seq_len(nrow(prev)), function(i) list(season = prev$season[i], usable = prev$usable[i], total = list(), todate = list()))
  for (m in models) {
    dg <- model_digits(m)
    if (!(m %in% names(tot))) next
    this[[m]] <- series(num(tot[[m]], dg))
    mat <- season_matrix(store, id, family, m, prev$season)
    # the whole of last season, on the season calendar in `keys`, so the page can draw how it went on from here
    if (length(last_label) && last_label %in% colnames(mat)) last[[m]] <- series(num(mat[, last_label], dg))
    um <- mat[, colnames(mat) %in% prev_usable$season, drop = FALSE]
    nm <- normals_from(um)
    if (!all(is.na(nm$p50))) {
      normal[[m]] <- list(p10 = series(num(nm$p10, dg)), p50 = series(num(nm$p50, dg)), p90 = series(num(nm$p90, dg)))
      if (comparable) vs[[m]] <- days_vs_normal(utils::tail(tot[[m]], 1), today_index, nm$p50)
    }
    for (i in seq_len(nrow(prev))) {
      l <- prev$season[i]
      if (!(l %in% colnames(mat))) next
      col <- mat[, l]
      past[[i]]$total[[m]] <- num(if (all(is.na(col))) NA else utils::tail(col[!is.na(col)], 1), dg)
      past[[i]]$todate[[m]] <- num(col[today_index], dg)
    }
  }
  out <- list(
    season = label, in_progress = in_progress, from_history = from_history,
    first_day = as.character(min(dates)), last_day = as.character(max(dates)),
    estimated = isTRUE(cur$estimated), pct_filled = cur$pct_filled, note = cur$note, basis = cur$kind_note,
    dates = series(as.character(dates)), this = this,
    keys = series(keys),                                          # the season calendar (month-day), which `last` and `normal` follow
    last = if (length(last)) c(list(season = last_label), last) else NULL,
    normal = if (length(normal)) c(list(seasons = nrow(prev_usable), first = min(prev_usable$season), last = max(prev_usable$season), keys = series(keys)), normal) else NULL,
    vs_normal_days = if (length(vs)) vs else NULL,
    past = past,
    incomplete_days = series(as.character(cur$incomplete_days)))
  if (family == "heat" && all(c("tmax_f", "tmin_f") %in% names(tot))) {
    out$tmax_f <- series(num(tot$tmax_f, 1)); out$tmin_f <- series(num(tot$tmin_f, 1))
  }
  out
}

# Every finished season on file, day by day, for the page's "Compare with" menu: one small file per
# model, which the page fetches only when a reader asks for another year. Each season lies on the
# season calendar (`keys`), like `last` in the station file. Needs only the history, so it is written
# for every station, also on a day when the station's source cannot be reached.
season_curves <- function(id, family, label, store) {
  models <- if (family == "chill") CHILL_MODELS else HEAT_MODELS
  keys <- season_keys(family)
  prev <- seasons_before(store, id, family, label)
  prev <- prev[prev$days > 0, ]
  out <- list()
  if (nrow(prev) == 0) return(out)
  for (m in models) {
    mat <- season_matrix(store, id, family, m, prev$season)
    if (ncol(mat) == 0 || all(is.na(mat))) next
    dg <- model_digits(m)
    out[[m]] <- list(schema = 1, id = id, family = family, model = m, keys = series(keys),
                     seasons = lapply(seq_len(nrow(prev)), function(i)
                       list(season = prev$season[i], usable = isTRUE(prev$usable[i]), values = series(num(mat[, prev$season[i]], dg)))))
  }
  out
}

# How many days behind counts as silent (grey: the page takes the station off the map). An hourly sensor with no
# complete day for three days is down. A cooperative observer reads once a day and now and then skips a holiday
# or a weekend: that station is behind, not gone, so it stays (amber) until it is over a week behind.
silent_after <- function(kind) if (identical(as.character(kind), "daily")) 7L else 2L

# Traffic light for a station.
station_status <- function(st_row, data_through, last_day, blocks) {
  if (is.na(data_through)) return(list(level = "grey", text = "No data received"))
  lag <- as.integer(as.Date(last_day) - data_through)
  est <- any(vapply(blocks, function(b) !is.null(b) && isTRUE(b$in_progress) && isTRUE(b$estimated) && st_row$kind == "hourly", TRUE))
  notes <- unlist(lapply(blocks, function(b) if (!is.null(b) && nzchar(b$note)) b$note))
  if (lag > silent_after(st_row$kind)) return(list(level = "grey", text = paste0("No complete day since ", format(data_through, "%b %d"))))
  if (lag > 0) return(list(level = "amber", text = paste0("Latest complete day: ", format(data_through, "%b %d"))))
  if (est) return(list(level = "amber", text = "More than 5% of this season's hours were filled in"))
  if (length(notes)) return(list(level = "amber", text = paste0(toupper(substr(notes[1], 1, 1)), substring(notes[1], 2))))
  if (st_row$launch_status == "provisional") return(list(level = "amber", text = "Provisional station"))
  list(level = "ok", text = "Data complete this season")
}

write_json <- function(x, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, na = "null", null = "null"), path, useBytes = TRUE)
}

# CSV with a commented header that says where the numbers come from.
write_csv_download <- function(df, path, st_row, what, run_time) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  src <- SOURCE_INFO[[st_row$network]]
  head <- c(
    paste0("# ", what, ": ", st_row$map_name, " (", st_row$station_name, ")"),
    paste0("# Source of the temperatures: ", src$label, ", station ", st_row$source_id, ". ", src$url),
    "# Computed by the Villouta Lab chill and growing degree day tracker, University of Rhode Island. https://github.com/villoutalab/chill-tracker",
    paste0("# How to cite: Villouta Lab chill and growing degree day tracker (", format(run_time, "%Y", tz = "UTC"), "), ", st_row$map_name,
           ". Temperatures from ", src$label, ". Retrieved ", format(run_time, "%Y-%m-%d", tz = "UTC"), "."),
    paste0("# Retrieved ", format(run_time, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC with code version ", CODE_VERSION(),
           ". Days run midnight to midnight Eastern Standard Time."))
  con <- file(path, "w"); on.exit(close(con))
  writeLines(head, con)
  utils::write.csv(df, con, row.names = FALSE, quote = FALSE, na = "")
}
