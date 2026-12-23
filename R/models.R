# models.R
# Chill and heat models, written in base R with no package dependencies.
#
# These are the tracker's own implementations. Every one is tested against a
# reference implementation (chillR, degday) in tests/ and again on real station
# data in the validation report. Temperatures are in degrees Celsius for the
# hourly models and in degrees Fahrenheit for growing degree days.
#
# Conventions (see METHODS.md):
#   * Hourly temperatures are rounded to 0.1 C before any model sees them.
#   * Step models use intervals that are open below and closed above, (lower, upper],
#     which is what chillR::step_model does.
#   * All functions return one value per input element (per hour or per day),
#     never a running total. Totals are built in seasons.R.

# ---------------------------------------------------------------------------
# Unit helpers
# ---------------------------------------------------------------------------

f_to_c <- function(f) (f - 32) / 1.8
c_to_f <- function(c) c * 1.8 + 32

# Round to tenths of a degree C. Keeps comparisons with thresholds such as 7.2 exact.
round_c <- function(c) round(c, 1)

# ---------------------------------------------------------------------------
# Step-function chill models
# ---------------------------------------------------------------------------

# Weight for each temperature from a table of upper bounds.
# `upper` holds the closed upper bound of every interval except the last, which
# runs to +Inf. `weight` has length(upper) + 1 entries.
step_weight <- function(temp, upper, weight) {
  stopifnot(length(weight) == length(upper) + 1, !is.unsorted(upper))
  out <- weight[findInterval(temp, upper, left.open = TRUE) + 1]
  out[is.na(temp)] <- NA_real_
  out
}

# Utah model, Richardson, Seeley and Walker (1974).
#   <= 1.4: 0 | 1.5-2.4: 0.5 | 2.5-9.1: 1 | 9.2-12.4: 0.5 | 12.5-15.9: 0 | 16-18: -0.5 | > 18: -1
UTAH_UPPER  <- c(1.4, 2.4, 9.1, 12.4, 15.9, 18.0)
UTAH_WEIGHT <- c(0, 0.5, 1, 0.5, 0, -0.5, -1)
utah_units <- function(temp) step_weight(temp, UTAH_UPPER, UTAH_WEIGHT)

# North Carolina model, Shaltout and Unrath (1983), step table as published by
# the NC State Climate Office.
#   <= -1.1: 0 | -1.0-1.6: 0.5 | 1.7-7.2: 1 | 7.3-13.0: 0.5 | 13.1-16.5: 0 |
#   16.6-19.0: -0.5 | 19.1-20.7: -1 | 20.8-22.1: -1.5 | >= 22.2: -2
# The published table stops at 23.3 C. Hotter hours keep the last value, -2.
NC_UPPER  <- c(-1.1, 1.6, 7.2, 13.0, 16.5, 19.0, 20.7, 22.1)
NC_WEIGHT <- c(0, 0.5, 1, 0.5, 0, -0.5, -1, -1.5, -2)
nc_units <- function(temp) step_weight(temp, NC_UPPER, NC_WEIGHT)

# Chill hours, 0 to 7.2 C (32 to 45 F), both ends included, as in chillR::Chilling_Hours.
chill_hours_0_72 <- function(temp) {
  out <- as.numeric(temp >= 0 & temp <= 7.2)
  out[is.na(temp)] <- NA_real_
  out
}

# Chill hours at or below 7.2 C (45 F), Weinberger (1950). Freezing hours count.
chill_hours_below_72 <- function(temp) {
  out <- as.numeric(temp <= 7.2)
  out[is.na(temp)] <- NA_real_
  out
}

# Positive Utah chill units, Linsley-Noakes, Louw and Allan (1995), daily rule:
# Utah units are summed within each day, and a day whose sum is below zero
# counts as zero. `day` identifies the day of each hour. Returns one value per
# distinct day, in order of first appearance.
positive_utah_daily <- function(temp, day) {
  stopifnot(length(temp) == length(day))
  u <- utah_units(temp)
  u[is.na(u)] <- 0
  s <- tapply(u, factor(day, levels = unique(day)), sum)
  pmax(0, as.numeric(s))
}

# ---------------------------------------------------------------------------
# Dynamic model (chill portions)
# ---------------------------------------------------------------------------

# Fishman, Erez and Couvillon (1987a, b); Erez et al. (1990). Constants and the
# hour-by-hour recursion follow chillR::Dynamic_Model exactly, including the
# conversion to kelvin as T + 273.
# Returns the chill portions completed in each hour. The input must have no gaps.
dynamic_portions <- function(temp,
                             E0 = 4153.5, E1 = 12888.8,
                             A0 = 139500, A1 = 2.567e18,
                             slope = 1.6, Tf = 277) {
  n <- length(temp)
  if (n == 0) return(numeric(0))
  if (anyNA(temp)) stop("dynamic_portions() needs a gap-free hourly series")
  TK <- temp + 273
  aa <- A0 / A1
  ee <- E1 - E0
  sr <- exp(slope * Tf * (TK - Tf) / TK)
  xi <- sr / (1 + sr)
  xs <- aa * exp(ee / TK)
  eak1 <- exp(-A1 * exp(-E1 / TK))
  x <- numeric(n)               # intermediate product at the end of each hour
  delta <- numeric(n)
  if (n >= 2) {
    for (l in 2:n) {
      S <- x[l - 1]
      if (S >= 1) S <- S * (1 - xi[l - 2])
      x[l] <- xs[l - 1] - (xs[l - 1] - S) * eak1[l - 1]
    }
    ii <- which(x >= 1)
    delta[ii] <- x[ii] * xi[ii - 1]
  }
  delta
}

# ---------------------------------------------------------------------------
# Growing degree hours
# ---------------------------------------------------------------------------

# Anderson, Richardson and Kesner (1986), the ASYMCUR curve: base 4 C,
# optimum 25 C, critical 36 C. Same formula as chillR::GDH.
gdh_units <- function(temp, Tb = 4, Tu = 25, Tc = 36) {
  out <- numeric(length(temp))
  lo <- which(temp >= Tb & temp <= Tu)
  hi <- which(temp > Tu & temp <= Tc)
  out[lo] <- (Tu - Tb) / 2 * (1 + cos(pi + pi * (temp[lo] - Tb) / (Tu - Tb)))
  out[hi] <- (Tu - Tb) * (1 + cos(pi / 2 + pi / 2 * (temp[hi] - Tu) / (Tc - Tu)))
  out[is.na(temp)] <- NA_real_
  out
}

# ---------------------------------------------------------------------------
# Growing degree days (daily high and low, any unit; base in the same unit)
# ---------------------------------------------------------------------------

# Simple average: mean of high and low minus the base, never below zero.
gdd_average <- function(tmin, tmax, base) {
  pmax(0, (tmax + tmin) / 2 - base)
}

# Corn method (86/50 when in Fahrenheit): highs and lows are first pulled into
# [lower, upper], then averaged.
gdd_corn <- function(tmin, tmax, lower = 50, upper = 86) {
  lo <- pmin(pmax(tmin, lower), upper)
  hi <- pmin(pmax(tmax, lower), upper)
  (hi + lo) / 2 - lower
}

# Single sine, Baskerville and Emin (1969), in the six-case form of
# Zalom et al. (1983) with a horizontal upper cutoff. With upper = Inf only the
# lower threshold acts.
gdd_sine <- function(tmin, tmax, lower, upper = Inf) {
  n <- length(tmin)
  stopifnot(length(tmax) == n)
  out <- rep(NA_real_, n)
  ok <- !is.na(tmin) & !is.na(tmax)
  if (any(tmin[ok] > tmax[ok])) stop("gdd_sine(): a daily low is above the daily high")
  avg <- (tmax + tmin) / 2
  alpha <- (tmax - tmin) / 2
  for (i in which(ok)) {
    lo <- tmin[i]; hi <- tmax[i]; a <- alpha[i]; m <- avg[i]
    if (lo >= upper) {                       # 1: whole day above both thresholds
      dd <- upper - lower
    } else if (hi <= lower) {                # 2: whole day below both
      dd <- 0
    } else if (lo >= lower && hi <= upper) { # 3: whole day between
      dd <- m - lower
    } else if (lo < lower && hi <= upper) {  # 4: cut by the lower threshold
      t1 <- asin((lower - m) / a)
      dd <- ((m - lower) * (pi / 2 - t1) + a * cos(t1)) / pi
    } else if (lo >= lower && hi > upper) {  # 5: cut by the upper threshold
      t2 <- asin((upper - m) / a)
      dd <- ((m - lower) * (pi / 2 + t2) + (upper - lower) * (pi / 2 - t2) - a * cos(t2)) / pi
    } else {                                 # 6: cut by both
      t1 <- asin((lower - m) / a)
      t2 <- asin((upper - m) / a)
      dd <- ((m - lower) * (t2 - t1) + a * (cos(t1) - cos(t2)) + (upper - lower) * (pi / 2 - t2)) / pi
    }
    out[i] <- max(0, dd)
  }
  out
}

# ---------------------------------------------------------------------------
# Hourly temperatures rebuilt from a daily high and low
# ---------------------------------------------------------------------------

# Sunrise, sunset and day length (hours, local solar time) for a latitude and
# day of year. Same equations as chillR::daylength, whose documentation cites
# Spencer (1971) and Almorox, Hontoria and Benito (2005) for them.
day_length <- function(latitude, jday) {
  gamma <- 2 * pi / 365 * (jday - 1)
  delta <- 180 / pi * (0.006918 - 0.399912 * cos(gamma) + 0.070257 * sin(gamma) -
                         0.006758 * cos(2 * gamma) + 0.000907 * sin(2 * gamma) -
                         0.002697 * cos(3 * gamma) + 0.00148 * sin(3 * gamma))
  cos_wo <- (sin(-0.8333 / 360 * 2 * pi) - sin(latitude / 360 * 2 * pi) * sin(delta / 360 * 2 * pi)) /
    (cos(latitude / 360 * 2 * pi) * cos(delta / 360 * 2 * pi))
  if (any(abs(cos_wo) > 1)) stop("day_length(): polar day or night is not supported")
  half <- acos(cos_wo) / (15 / 360 * 2 * pi)
  list(sunrise = 12 - half, sunset = 12 + half, daylength = 2 * half)
}

# Idealized hourly curve from daily extremes, Linvill (1990): a sine curve by
# day and a logarithmic decay by night. A line-by-line port of
# chillR::make_hourly_temps for a run of consecutive days without gaps.
# `jday` is the day of year of each row. Returns a matrix with one row per day
# and 24 columns for hours 0 to 23.
hourly_from_daily <- function(tmin, tmax, jday, latitude) {
  n <- length(tmin)
  stopifnot(length(tmax) == n, length(jday) == n, n >= 1, !anyNA(tmin), !anyNA(tmax))
  dl <- day_length(latitude, c(jday[1] - 1, jday, jday[n] + 1))
  sunrise <- dl$sunrise[2:(n + 1)]
  sunset <- dl$sunset[2:(n + 1)]
  dayl <- dl$daylength[2:(n + 1)]
  prev_sunset <- dl$sunset[1:n]
  next_sunrise <- dl$sunrise[3:(n + 2)]
  prev_max <- c(NA, tmax[-n])
  prev_min <- c(NA, tmin[-n])
  next_min <- c(tmin[-1], NA)
  t_sunset <- tmin + (tmax - tmin) * sin(pi * (sunset - sunrise) / (dayl + 4))
  prev_t_sunset <- prev_min + (prev_max - prev_min) * sin(pi * dayl / (dayl + 4))
  out <- matrix(NA_real_, n, 24)
  for (hour in 0:23) {
    morn <- which(hour <= sunrise)
    morn <- setdiff(morn, 1)                      # no night curve before the first day
    day <- which(hour > sunrise & hour <= sunset)
    eve <- which(hour >= sunset)
    eve <- setdiff(eve, n)                        # none after the last day
    out[morn, hour + 1] <- prev_t_sunset[morn] -
      (prev_t_sunset[morn] - tmin[morn]) /
      log(pmax(1, 24 - (prev_sunset[morn] - sunrise[morn]))) *
      log(hour + 24 - prev_sunset[morn] + 1)
    out[day, hour + 1] <- tmin[day] + (tmax[day] - tmin[day]) *
      sin(pi * (hour - sunrise[day]) / (dayl[day] + 4))
    out[eve, hour + 1] <- t_sunset[eve] -
      (t_sunset[eve] - next_min[eve]) /
      log(24 - (sunset[eve] - next_sunrise[eve]) + 1) *
      log(hour - sunset[eve] + 1)
  }
  out[1, is.na(out[1, ])] <- tmin[1]
  out[n, is.na(out[n, ])] <- tmin[n]
  out
}
