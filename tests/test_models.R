# test_models.R
# The tracker's own model code must give the same numbers as the reference
# packages (chillR, degday) and as worked examples from the published tables.

library(testthat)

# The runner sets CHILL_ROOT to the repository's top folder.
root <- Sys.getenv("CHILL_ROOT", ".")
source(file.path(root, "R", "models.R"))
source(file.path(root, "tests", "helper_reference.R"))

temps_grid <- round(seq(-30, 45, by = 0.1), 1)

# ---------------------------------------------------------------------------
test_that("published step tables are coded as printed", {
  # Utah: Richardson et al. (1974), as tabulated by the NC State Climate Office
  expect_equal(utah_units(c(-5, 1.4, 1.5, 2.4, 2.5, 9.1, 9.2, 12.4, 12.5, 15.9, 16, 18, 18.1, 30)),
               c(0, 0, 0.5, 0.5, 1, 1, 0.5, 0.5, 0, 0, -0.5, -0.5, -1, -1))
  # North Carolina: Shaltout and Unrath (1983), same source
  expect_equal(nc_units(c(-5, -1.1, -1.0, 1.6, 1.7, 7.2, 7.3, 13.0, 13.1, 16.5, 16.6, 19.0,
                          19.1, 20.7, 20.8, 22.1, 22.2, 23.3, 30)),
               c(0, 0, 0.5, 0.5, 1, 1, 0.5, 0.5, 0, 0, -0.5, -0.5, -1, -1, -1.5, -1.5, -2, -2, -2))
  expect_equal(chill_hours_0_72(c(-0.1, 0, 3, 7.2, 7.3)), c(0, 1, 1, 1, 0))
  expect_equal(chill_hours_below_72(c(-10, 0, 7.2, 7.3)), c(1, 1, 1, 0))
  expect_true(is.na(utah_units(NA_real_)))
})

test_that("Fahrenheit readings land on the right side of the 45 F line", {
  # 45.0 F is 7.22 C. After rounding to tenths it is 7.2 C and counts as chill.
  expect_equal(chill_hours_0_72(round_c(f_to_c(c(44.9, 45.0, 45.1, 32.0, 31.9)))), c(1, 1, 0, 1, 0))
})

test_that("step models equal chillR on every tenth of a degree", {
  skip_without("chillR")
  step_model <- ref_fun("chillR", "step_model")
  expect_identical(utah_units(temps_grid), ref_fun("chillR", "Utah_Model")(temps_grid, summ = FALSE))
  expect_identical(chill_hours_0_72(temps_grid), ref_fun("chillR", "Chilling_Hours")(temps_grid, summ = FALSE))
  nc_df <- data.frame(lower = c(-1000, NC_UPPER), upper = c(NC_UPPER, 1000), weight = NC_WEIGHT)
  expect_identical(nc_units(temps_grid), step_model(temps_grid, df = nc_df, summ = FALSE))
  below_df <- data.frame(lower = c(-1000, 7.2), upper = c(7.2, 1000), weight = c(1, 0))
  expect_identical(chill_hours_below_72(temps_grid), step_model(temps_grid, df = below_df, summ = FALSE))
})

test_that("Dynamic model equals chillR hour by hour", {
  skip_without("chillR")
  Dynamic_Model <- ref_fun("chillR", "Dynamic_Model")
  for (seed in 1:5) {
    temp <- synthetic_hourly(seed = seed, mean_mid = c(-4, -2, 0, 3, 6)[seed])
    ours <- dynamic_portions(temp)
    theirs <- Dynamic_Model(temp, summ = FALSE)
    expect_equal(ours, theirs, tolerance = 1e-12)
    expect_equal(sum(ours), tail(Dynamic_Model(temp, summ = TRUE), 1), tolerance = 1e-12)
    expect_gt(sum(ours), 20)     # a New England winter gives dozens of portions
  }
  expect_equal(dynamic_portions(c(5)), 0)
  expect_error(dynamic_portions(c(5, NA, 5)))
})

test_that("growing degree hours equal chillR", {
  skip_without("chillR")
  expect_equal(gdh_units(temps_grid), ref_fun("chillR", "GDH")(temps_grid, summ = FALSE), tolerance = 1e-12)
  # Anchors of the curve: nothing below 4 C, the full 21 at 25 C, nothing above 36 C
  expect_equal(gdh_units(c(3.9, 4, 25, 36, 36.1)), c(0, 0, 21, 0, 0), tolerance = 1e-12)
})

test_that("Positive Utah applies the daily rule", {
  # Day 1: eight hours at 5 C (+8) and four at 20 C (-4) gives +4.
  # Day 2: two at 5 C (+2) and six at 20 C (-6) gives -4, which counts as 0.
  temp <- c(rep(5, 8), rep(20, 4), rep(5, 2), rep(20, 6))
  day <- c(rep(1, 12), rep(2, 8))
  expect_equal(positive_utah_daily(temp, day), c(4, 0))
  # It can never be below the plain Utah total nor above the sum of positive hours.
  temp <- synthetic_hourly(seed = 3)
  day <- rep(seq_len(length(temp) / 24), each = 24)
  pu <- sum(positive_utah_daily(temp, day))
  expect_gte(pu, sum(utah_units(temp)))
  expect_lte(pu, sum(pmax(0, utah_units(temp))))
})

test_that("worked growing degree day examples", {
  # The example on the tracker page: low 40 F, high 70 F, base 50 F.
  expect_equal(gdd_average(40, 70, 50), 5)
  expect_equal(round(gdd_sine(40, 70, 50), 1), 7.5)
  # Whole day above the base: both methods agree.
  expect_equal(gdd_sine(55, 75, 50), 15)
  expect_equal(gdd_average(55, 75, 50), 15)
  # Whole day below the base: zero.
  expect_equal(gdd_sine(30, 49, 50), 0)
  expect_equal(gdd_average(30, 49, 50), 0)
  # Corn 86/50: low 45 becomes 50, high 90 becomes 86, so (86 + 50) / 2 - 50 = 18.
  expect_equal(gdd_corn(45, 90), 18)
  expect_equal(gdd_corn(40, 48), 0)
  expect_true(is.na(gdd_sine(NA, 70, 50)))
})

test_that("growing degree days equal the degday package", {
  skip_without("degday")
  dd_calc <- ref_fun("degday", "dd_calc")
  set.seed(42)
  tmin <- round(runif(3000, -10, 80))
  tmax <- tmin + round(runif(3000, 0, 35))
  for (base in c(32, 40, 43, 45, 50)) {
    ref <- dd_calc(tmin, tmax, thresh_low = base, thresh_up = 200, method = "sng_sine",
                   digits = 10, quiet = TRUE)
    expect_equal(gdd_sine(tmin, tmax, base), ref, tolerance = 1e-9)
    ref <- dd_calc(tmin, tmax, thresh_low = base, thresh_up = 200, method = "simp_avg",
                   simp_avg_zero_method = 1, digits = 10, quiet = TRUE)
    expect_equal(gdd_average(tmin, tmax, base), ref, tolerance = 1e-9)
  }
  # With an upper threshold too (all six cases of Zalom et al. 1983)
  ref <- dd_calc(tmin, tmax, thresh_low = 50, thresh_up = 86, method = "sng_sine", digits = 10, quiet = TRUE)
  expect_equal(gdd_sine(tmin, tmax, 50, 86), ref, tolerance = 1e-9)
  ref <- dd_calc(tmin, tmax, thresh_low = 50, thresh_up = 86, method = "simp_avg",
                 simp_avg_zero_method = 2, digits = 10, quiet = TRUE)
  expect_equal(gdd_corn(tmin, tmax, 50, 86), ref, tolerance = 1e-9)
})

test_that("hourly curve from daily highs and lows equals chillR", {
  skip_without("chillR")
  make_hourly_temps <- ref_fun("chillR", "make_hourly_temps")
  set.seed(7)
  dates <- seq(as.Date("2024-09-01"), as.Date("2025-04-30"), by = "day")
  tmin <- round(10 * cos(2 * pi * (as.numeric(format(dates, "%j")) - 200) / 365) + rnorm(length(dates), 0, 4), 1)
  tmax <- tmin + round(runif(length(dates), 2, 14), 1)
  lt <- as.POSIXlt(dates)
  yf <- data.frame(Year = lt$year + 1900, Month = lt$mon + 1, Day = lt$mday, Tmin = tmin, Tmax = tmax)
  ref <- as.matrix(make_hourly_temps(41.49, yf)[, paste0("Hour_", 0:23)])
  ours <- hourly_from_daily(tmin, tmax, lt$yday + 1, 41.49)
  expect_equal(unname(ours), unname(ref), tolerance = 1e-10)
  expect_false(anyNA(ours))
})

test_that("single-sine degree days match the UC IPM calculator on the Degree Days Validation Challenge", {
  dir <- file.path(root, "tests", "fixtures", "degree-day-challenge")
  key <- read.csv(file.path(dir, "ucipm_low50_high70_all.csv"), stringsAsFactors = FALSE)
  wx <- read.csv(file.path(dir, "espartoa-weather-2020.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(key), 366)
  expect_equal(key$tmin, wx$tmin); expect_equal(key$tmax, wx$tmax)
  ours <- gdd_sine(key$tmin, key$tmax, 50, 70)                # lower 50 F, upper 70 F, horizontal cutoff
  # the published answers are rounded to two decimals
  expect_lt(max(abs(ours - key$sngsine_horiz)), 0.006)
  expect_lt(abs(sum(ours) - sum(key$sngsine_horiz)), 0.05)
  # the tracker itself uses no upper threshold: same answer wherever the high stays at or below 70 F
  free <- key$tmax <= 70
  expect_gt(sum(free), 100)
  expect_lt(max(abs(gdd_sine(key$tmin, key$tmax, 50)[free] - key$sngsine_horiz[free])), 0.006)
})

test_that("chill portions are the spreadsheet form of the Dynamic model, reported one hour later (as chillR does)", {
  # the model as its authors' spreadsheet computes it: each hour is credited with what its own temperature completes
  spreadsheet <- function(t) {
    TK <- t + 273; sr <- exp(1.6 * 277 * (TK - 277) / TK); xi <- sr / (1 + sr)
    xs <- (139500 / 2.567e18) * exp((12888.8 - 4153.5) / TK); ak1 <- 2.567e18 * exp(-12888.8 / TK)
    n <- length(t); end <- numeric(n); gain <- numeric(n); start <- 0
    for (i in seq_len(n)) {
      if (i > 1) start <- if (end[i - 1] < 1) end[i - 1] else end[i - 1] * (1 - xi[i - 1])
      end[i] <- xs[i] - (xs[i] - start) * exp(-ak1[i])
      if (end[i] >= 1) gain[i] <- end[i] * xi[i]
    }
    cumsum(gain)
  }
  for (seed in 1:3) {
    t <- synthetic_hourly(seed = seed)
    ours <- cumsum(dynamic_portions(t)); form <- spreadsheet(t); n <- length(t)
    expect_equal(ours[1], 0)
    expect_equal(ours[-1], form[-n], tolerance = 1e-12)       # the same series, one hour apart
    expect_gt(max(abs(ours - form)), 0.5)                     # and so not the same hour by hour
  }
})
