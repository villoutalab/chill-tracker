# seasons.R
# Seasons, running totals, history and normals.
#
#   Chill season: Sept 1 to Apr 30, named by its two years ("2026-27").
#   Heat season:  Jan 1 to Oct 31, named by its year ("2026").
#
# Every model is first computed as one value per day, then added up from the
# first day of the season.

CHILL_MODELS <- c("cp", "ch", "ch45", "utah", "utah_neg", "putah", "nc", "nc_neg")
GDD_BASES <- c(32, 40, 43, 45, 50)
HEAT_MODELS <- c(paste0("gdd", GDD_BASES), paste0("gdd", GDD_BASES, "avg"), "corn", "gdh")
DIGITS <- c(cp = 2, ch = 0, ch45 = 0, utah = 1, utah_neg = 1, putah = 1, nc = 1, nc_neg = 1, gdh = 0)

model_digits <- function(m) if (m %in% names(DIGITS)) DIGITS[[m]] else 1

chill_season_of <- function(day) {
  day <- as.Date(day)
  y <- as.integer(format(day, "%Y")); m <- as.integer(format(day, "%m"))
  start_year <- ifelse(m >= 9, y, ifelse(m <= 4, y - 1, NA))
  ifelse(is.na(start_year), NA_character_, sprintf("%d-%02d", start_year, (start_year + 1) %% 100))
}
chill_season_start <- function(label) as.Date(paste0(substr(label, 1, 4), "-09-01"))
chill_season_end <- function(label) as.Date(paste0(as.integer(substr(label, 1, 4)) + 1, "-04-30"))

heat_season_of <- function(day) {
  day <- as.Date(day)
  ifelse(as.integer(format(day, "%m")) <= 10, format(day, "%Y"), NA_character_)
}
heat_season_start <- function(label) as.Date(paste0(label, "-01-01"))
heat_season_end <- function(label) as.Date(paste0(label, "-10-31"))

# The season to show on `day`: the one in progress, or else the one that ended last.
chill_season_shown <- function(day) {
  s <- chill_season_of(day)
  if (!is.na(s)) s else { y <- as.integer(format(as.Date(day), "%Y")); sprintf("%d-%02d", y - 1, y %% 100) }
}
heat_season_shown <- function(day) {
  s <- heat_season_of(day)
  if (!is.na(s)) s else format(as.Date(day), "%Y")
}

# Running total counted from the most negative point reached so far.
from_most_negative <- function(cum) cum - pmin(0, cummin(cum))

# Chill models for one season. `grid`, `temp` cover whole EST days starting on
# the first day of the season; `temp` must have no gaps.
# Returns one row per day with running totals.
chill_totals <- function(grid, temp) {
  day <- est_day(grid)
  days <- unique(day)
  f <- factor(day, levels = as.character(days))
  dsum <- function(x) as.numeric(tapply(x, f, sum))
  utah <- cumsum(dsum(utah_units(temp)))
  nc <- cumsum(dsum(nc_units(temp)))
  data.frame(
    date = days,
    cp = cumsum(dsum(dynamic_portions(temp))),
    ch = cumsum(dsum(chill_hours_0_72(temp))),
    ch45 = cumsum(dsum(chill_hours_below_72(temp))),
    utah = utah,
    utah_neg = from_most_negative(utah),
    putah = cumsum(positive_utah_daily(temp, day)),
    nc = nc,
    nc_neg = from_most_negative(nc),
    stringsAsFactors = FALSE)
}

# Heat models for one season from daily highs and lows in Fahrenheit, plus
# growing degree hours summed per day (`gdh_day`, may be NULL).
# A day without a high or low adds nothing and is reported by the caller.
heat_totals <- function(date, tmin_f, tmax_f, gdh_day = NULL) {
  out <- data.frame(date = date, stringsAsFactors = FALSE)
  add <- function(x) cumsum(ifelse(is.na(x), 0, x))
  for (b in GDD_BASES) out[[paste0("gdd", b)]] <- add(gdd_sine(tmin_f, tmax_f, b))
  for (b in GDD_BASES) out[[paste0("gdd", b, "avg")]] <- add(gdd_average(tmin_f, tmax_f, b))
  out$corn <- add(gdd_corn(tmin_f, tmax_f, 50, 86))
  out$gdh <- if (is.null(gdh_day)) NA_real_ else add(gdh_day)
  out
}

# ---------------------------------------------------------------------------
# History and normals
# ---------------------------------------------------------------------------

# Month-day key used to line seasons up ("09-01" ... "04-30").
md_key <- function(date) format(as.Date(date), "%m-%d")

# All month-day keys of a season in order, with Feb 29 always present.
season_keys <- function(family) {
  if (family == "chill") md_key(seq(as.Date("2023-09-01"), as.Date("2024-04-30"), by = "day"))
  else md_key(seq(as.Date("2024-01-01"), as.Date("2024-10-31"), by = "day"))
}

# Put one season's running totals on the full key list. In a year without
# Feb 29 that slot repeats Feb 28. Days after the season's last day stay NA.
align_season <- function(dates, values, family) {
  keys <- season_keys(family)
  out <- values[match(keys, md_key(dates))]
  i29 <- match("02-29", keys)
  if (is.na(out[i29]) && !is.na(out[i29 - 1]) && (i29 == length(keys) || !is.na(out[i29 + 1]))) out[i29] <- out[i29 - 1]
  out
}

# Percentiles across seasons for every day. `mat` has one row per day key and
# one column per season. A day needs at least `min_seasons` values.
normals_from <- function(mat, min_seasons = 10) {
  q <- apply(mat, 1, function(v) {
    v <- v[!is.na(v)]
    if (length(v) < min_seasons) rep(NA_real_, 3) else stats::quantile(v, c(0.10, 0.50, 0.90), type = 7, names = FALSE)
  })
  data.frame(p10 = q[1, ], p50 = q[2, ], p90 = q[3, ])
}

# Days ahead of (+) or behind (-) normal: how far today's total sits from the
# day on which the normal curve reaches the same total.
# NA when there is no normal for the day, when the total is beyond a whole normal season, and when it
# is too early to say: while neither this season nor a normal one has built up 2% of a normal season's
# total, the normal curve is still flat, and one warm afternoon or one cool night would count as weeks.
days_vs_normal <- function(value, today_index, p50) {
  if (is.na(value) || all(is.na(p50)) || is.na(p50[today_index])) return(NA_integer_)
  reach <- which(!is.na(p50) & p50 >= value)
  if (length(reach) == 0) return(NA_integer_)        # beyond the normal season total
  if (max(value, p50[today_index]) < 0.02 * max(p50, na.rm = TRUE)) return(NA_integer_)   # too early to say
  if (value <= 0) {
    # nothing yet, while a normal season has begun: behind by the days since the normal left zero
    zero <- which(!is.na(p50) & p50 <= 0)
    zero <- zero[zero <= today_index]
    return(if (length(zero)) as.integer(max(zero) - today_index) else NA_integer_)
  }
  as.integer(reach[1] - today_index)
}
