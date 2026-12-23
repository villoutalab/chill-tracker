# hourly.R
# Quality checks and gap filling for an hourly temperature series on a regular
# hour-ending grid, and the daily summary built from it.
#
# Flags, one per hour:
#   ""   measured value that passed every check
#   "I"  filled by straight-line interpolation (gaps of up to 3 hours)
#   "N"  estimated from a neighboring station (longer gaps)
#   "B"  taken from the backup station next door (Kingston 1 NW for Kingston 1 W),
#        shifted by the usual difference between the two
#   "M"  missing, and nothing to fill it with
# A value that failed a check is removed first and then treated as a gap. The
# reason is kept in `rejected`: "R" out of range, "S" spike, "F" stuck sensor.

QC <- list(
  range_c = c(-40, 45),   # outside this: impossible in southern New England
  spike_c = 8,            # an hour this far from both of its neighbours, same direction
  flat_hours = 30,        # this many identical readings in a row: stuck sensor
  short_gap = 3,          # hours filled by interpolation
  nb_window_h = 72,       # hours each side used to match a neighbour to the station
  nb_min_pairs = 24,      # paired hours needed for that match
  day_min_hours = 20      # measured or interpolated hours a day needs to be "complete"
)

qc_checks <- function(temp) {
  n <- length(temp)
  rejected <- rep("", n)
  ok <- !is.na(temp)
  bad <- ok & (temp < QC$range_c[1] | temp > QC$range_c[2])
  rejected[bad] <- "R"
  temp[bad] <- NA
  if (n >= 3) {
    d_prev <- temp[2:(n - 1)] - temp[1:(n - 2)]
    d_next <- temp[2:(n - 1)] - temp[3:n]
    spike <- !is.na(d_prev) & !is.na(d_next) & abs(d_prev) > QC$spike_c & abs(d_next) > QC$spike_c &
      sign(d_prev) == sign(d_next)
    idx <- which(spike) + 1
    rejected[idx] <- "S"
    temp[idx] <- NA
  }
  if (n >= QC$flat_hours) {
    id <- run_id(temp)
    len <- ave(seq_len(n), id, FUN = length)
    flat <- !is.na(temp) & len >= QC$flat_hours
    rejected[flat] <- "F"
    temp[flat] <- NA
  }
  list(temp = temp, rejected = rejected)
}

# Straight-line interpolation across gaps of up to `max_gap` hours that have a
# valid value on both sides.
fill_short_gaps <- function(temp, flag, max_gap = QC$short_gap) {
  n <- length(temp)
  na <- is.na(temp)
  if (!any(na) || all(na)) return(list(temp = temp, flag = flag))
  id <- run_id(na)
  starts <- which(c(TRUE, id[-1] != id[-n]) & na)
  for (s in starts) {
    e <- s + sum(id == id[s]) - 1
    if (s > 1 && e < n && (e - s + 1) <= max_gap) {
      k <- e - s + 1
      temp[s:e] <- round_c(temp[s - 1] + (temp[e + 1] - temp[s - 1]) * seq_len(k) / (k + 1))
      flag[s:e] <- "I"
    }
  }
  list(temp = temp, flag = flag)
}

# Fill remaining gaps from other series on the same grid, tried in order.
# The other series' value is shifted by the median difference between the two
# series over the hours around the gap where both were measured.
# `others` is a list of numeric vectors (measured values only, NA elsewhere).
# `no_pairs_offset`: offset to use when the two series never overlap near the
# gap (NA means: do not fill from that series).
fill_from_others <- function(temp, flag, measured, others, mark = "N", no_pairs_offset = NA_real_) {
  n <- length(temp)
  for (o in others) {
    gap <- which(is.na(temp) & !is.na(o))
    if (length(gap) == 0) next
    delta <- ifelse(measured & !is.na(o), temp - o, NA_real_)
    group <- cumsum(c(TRUE, gap[-1] - gap[-length(gap)] != 1))
    for (g in unique(group)) {
      idx <- gap[group == g]
      lo <- max(1, idx[1] - QC$nb_window_h); hi <- min(n, idx[length(idx)] + QC$nb_window_h)
      d <- delta[lo:hi]
      if (sum(!is.na(d)) < QC$nb_min_pairs) {
        lo <- max(1, idx[1] - 15 * 24); hi <- min(n, idx[length(idx)] + 15 * 24)
        d <- delta[lo:hi]
      }
      offset <- if (sum(!is.na(d)) >= QC$nb_min_pairs) stats::median(d, na.rm = TRUE) else no_pairs_offset
      if (is.na(offset)) next
      temp[idx] <- round_c(o[idx] + offset)
      flag[idx] <- mark
    }
  }
  list(temp = temp, flag = flag)
}

# Full treatment of one station. `raw` is the series on the grid as downloaded.
# `backup` is an optional second sensor at the same site; `neighbours` a list of
# raw series from nearby stations, nearest first.
clean_hourly <- function(raw, backup = NULL, neighbours = list()) {
  q <- qc_checks(raw)
  temp <- q$temp
  flag <- rep("", length(temp))
  measured <- !is.na(temp)
  if (!is.null(backup)) {
    b <- qc_checks(backup)$temp
    f <- fill_from_others(temp, flag, measured, list(b), mark = "B", no_pairs_offset = 0)
    temp <- f$temp; flag <- f$flag
  }
  f <- fill_short_gaps(temp, flag)
  temp <- f$temp; flag <- f$flag
  if (length(neighbours)) {
    nb <- lapply(neighbours, function(x) qc_checks(x)$temp)
    f <- fill_from_others(temp, flag, measured, nb, mark = "N")
    temp <- f$temp; flag <- f$flag
  }
  flag[is.na(temp)] <- "M"
  list(temp = temp, flag = flag, rejected = q$rejected)
}

# One row per EST day from a cleaned hourly series.
# tmax_c and tmin_c come from the hourly values unless hourly extremes are given
# (USCRN reports the true maximum and minimum within each hour).
daily_from_hourly <- function(grid, temp, flag, hour_max = NULL, hour_min = NULL) {
  day <- est_day(grid)
  days <- unique(day)
  f <- factor(day, levels = as.character(days))
  hi <- if (is.null(hour_max)) temp else ifelse(flag == "" & !is.na(hour_max), hour_max, temp)
  lo <- if (is.null(hour_min)) temp else ifelse(flag == "" & !is.na(hour_min), hour_min, temp)
  smax <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
  smin <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
  n_good <- as.integer(tapply(flag %in% c("", "I", "B"), f, sum))
  n_est <- as.integer(tapply(flag == "N", f, sum))
  n_miss <- as.integer(tapply(flag == "M", f, sum))
  n_hours <- as.integer(tapply(flag, f, length))
  data.frame(
    date = days,
    tmax_c = as.numeric(tapply(hi, f, smax)),
    tmin_c = as.numeric(tapply(lo, f, smin)),
    n_good = n_good, n_estimated = n_est, n_missing = n_miss,
    complete = n_hours == 24 & n_good >= QC$day_min_hours,
    stringsAsFactors = FALSE)
}
