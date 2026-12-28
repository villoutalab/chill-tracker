# history.R
# Finished seasons. Each station has two files of daily running totals,
# history/<id>_chill.csv and history/<id>_heat.csv, and one shared table,
# history/seasons.csv, that says how complete each season was. Plain text on
# purpose: anyone can open them, and adding a season adds lines instead of
# replacing a whole compressed file.
# Normals, "last season" and the "past years" bars are all read from here.

HISTORY_SEASONS <- 20            # seasons that make up "normal"
USABLE_MAX_FILLED <- 10          # percent of hours (or days) that may be estimates in a season used for normals
TOO_INCOMPLETE <- 25             # above this share of estimates a past season is not kept at all

history_path <- function(dir, id, family) file.path(dir, sprintf("%s_%s.csv", id, family))

read_history <- function(dir, id, family) {
  p <- history_path(dir, id, family)
  if (!file.exists(p)) return(NULL)
  h <- utils::read.csv(p, stringsAsFactors = FALSE, colClasses = c(season = "character"))
  h$date <- as.Date(h$date)
  h
}

write_history <- function(dir, id, family, h) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  h <- h[order(h$season, h$date), ]
  utils::write.csv(h, history_path(dir, id, family), row.names = FALSE, quote = FALSE)
}

read_season_table <- function(dir) {
  p <- file.path(dir, "seasons.csv")
  cols <- c("id", "family", "season", "first", "last", "days", "pct_filled", "usable", "note")
  if (!file.exists(p)) return(stats::setNames(data.frame(matrix(character(0), 0, length(cols)), stringsAsFactors = FALSE), cols))
  t <- utils::read.csv(p, stringsAsFactors = FALSE, colClasses = "character")
  t$days <- as.integer(t$days); t$pct_filled <- as.numeric(t$pct_filled); t$usable <- t$usable == "TRUE"
  t
}

write_season_table <- function(dir, t) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  t <- t[order(t$id, t$family, t$season), ]
  utils::write.csv(t, file.path(dir, "seasons.csv"), row.names = FALSE)
}

season_length <- function(family, label) {
  if (family == "chill") as.integer(chill_season_end(label) - chill_season_start(label)) + 1L
  else as.integer(heat_season_end(label) - heat_season_start(label)) + 1L
}

# Add or replace one season of one station in memory. `store` is a list with
# `tables` (named by "<id>_<family>") and `seasons` (the shared table).
store_season <- function(store, id, family, label, totals, pct_filled, note = "") {
  keep <- c("date", if (family == "chill") CHILL_MODELS else c(HEAT_MODELS, "tmax_f", "tmin_f"))
  tot <- totals[, intersect(keep, names(totals)), drop = FALSE]
  for (m in setdiff(names(tot), c("date", "tmax_f", "tmin_f"))) tot[[m]] <- round(tot[[m]], model_digits(m) + 1)
  tot <- cbind(season = label, tot, stringsAsFactors = FALSE)
  key <- paste0(id, "_", family)
  old <- store$tables[[key]]
  if (!is.null(old)) old <- old[old$season != label, ]
  store$tables[[key]] <- rbind(old, tot)
  full <- nrow(tot) == season_length(family, label)
  row <- data.frame(id = id, family = family, season = label, first = as.character(min(tot$date)),
                    last = as.character(max(tot$date)), days = nrow(tot), pct_filled = pct_filled,
                    usable = full && !is.na(pct_filled) && pct_filled <= USABLE_MAX_FILLED,
                    note = note, stringsAsFactors = FALSE)
  s <- store$seasons
  s <- s[!(s$id == id & s$family == family & s$season == label), ]
  store$seasons <- rbind(s, row)
  store
}

# Record that a station has no data for a season, so it is not asked for again.
store_absent <- function(store, id, family, label, note = "no data") {
  s <- store$seasons
  s <- s[!(s$id == id & s$family == family & s$season == label), ]
  store$seasons <- rbind(s, data.frame(id = id, family = family, season = label, first = NA_character_, last = NA_character_,
                                       days = 0L, pct_filled = NA_real_, usable = FALSE, note = note, stringsAsFactors = FALSE))
  store
}

load_store <- function(dir, st) {
  tables <- list()
  for (id in st$id) for (fam in c("chill", "heat")) {
    h <- read_history(dir, id, fam)
    if (!is.null(h)) tables[[paste0(id, "_", fam)]] <- h
  }
  list(tables = tables, seasons = read_season_table(dir))
}

# `only`: the tables to write (all of them by default); the shared table is always written.
save_store <- function(dir, store, only = names(store$tables)) {
  for (key in only) {
    parts <- regmatches(key, regexec("^(.*)_(chill|heat)$", key))[[1]]
    write_history(dir, parts[2], parts[3], store$tables[[key]])
  }
  write_season_table(dir, store$seasons)
}

# Finished seasons before `label`, newest last, at most HISTORY_SEASONS of them.
seasons_before <- function(store, id, family, label, usable_only = FALSE) {
  s <- store$seasons[store$seasons$id == id & store$seasons$family == family & store$seasons$season < label, ]
  if (usable_only) s <- s[s$usable, ]
  s <- s[order(s$season), ]
  utils::tail(s, HISTORY_SEASONS)
}

# Matrix of one model's running totals: a row per day key, a column per season.
season_matrix <- function(store, id, family, model, labels) {
  h <- store$tables[[paste0(id, "_", family)]]
  keys <- season_keys(family)
  if (is.null(h) || length(labels) == 0 || !(model %in% names(h))) return(matrix(NA_real_, length(keys), 0))
  m <- sapply(labels, function(l) { x <- h[h$season == l, ]; align_season(x$date, x[[model]], family) })
  matrix(m, nrow = length(keys), dimnames = list(keys, labels))
}
