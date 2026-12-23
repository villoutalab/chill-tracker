# helper_reference.R
# Gives the tests access to the reference implementations.
#
# On GitHub the packages chillR and degday are installed and are used directly.
# Where they cannot be installed (no CRAN access), the same functions can be
# read from unpacked package sources: set the environment variable REF_SRC_DIR
# to a folder that holds chillR/ and degday/ as cloned from github.com/cran.

.ref_cache <- new.env()

ref_env <- function(pkg) {
  if (!is.null(.ref_cache[[pkg]])) return(.ref_cache[[pkg]])
  env <- NULL
  if (requireNamespace(pkg, quietly = TRUE)) {
    env <- asNamespace(pkg)
    .ref_cache[[paste0(pkg, "_origin")]] <- paste0("installed ", pkg, " ", utils::packageVersion(pkg))
  } else {
    src <- file.path(Sys.getenv("REF_SRC_DIR", ""), pkg, "R")
    if (nzchar(Sys.getenv("REF_SRC_DIR", "")) && dir.exists(src)) {
      env <- new.env(parent = globalenv())
      files <- switch(pkg,
        chillR = c("temp_models.R", "daylength.R", "make_hourly_temps.R"),
        degday = "dd_calc.R",
        ChillModels = list.files(src, pattern = "\\.R$"),
        character(0))
      if (pkg == "degday") {                 # stand-ins for crayon and zoo
        env$yellow <- env$red <- function(x) x
        env$na.fill <- function(...) stop("not available")
      }
      for (f in files) sys.source(file.path(src, f), envir = env)
      ver <- tryCatch(read.dcf(file.path(dirname(src), "DESCRIPTION"), "Version")[1], error = function(e) "?")
      .ref_cache[[paste0(pkg, "_origin")]] <- paste0("source of ", pkg, " ", ver)
    }
  }
  .ref_cache[[pkg]] <- env
  env
}

have_ref <- function(pkg) !is.null(ref_env(pkg))
ref_fun <- function(pkg, name) get(name, envir = ref_env(pkg))
ref_origin <- function(pkg) if (have_ref(pkg)) .ref_cache[[paste0(pkg, "_origin")]] else "not available"

skip_without <- function(pkg) {
  if (!have_ref(pkg)) testthat::skip(paste(pkg, "is not available"))
}

# A synthetic but realistic hourly temperature series in C, rounded to 0.1:
# a seasonal cycle, a daily cycle, weather noise that persists for days, and jitter.
synthetic_hourly <- function(n_days = 242, seed = 1, mean_start = 18, mean_mid = -2) {
  set.seed(seed)
  h <- 0:(n_days * 24 - 1)
  day <- h / 24
  seasonal <- mean_mid + (mean_start - mean_mid) * (cos(pi * day / n_days))^2
  diurnal <- 5 * sin(2 * pi * ((h %% 24) - 9) / 24)
  weather <- as.numeric(stats::filter(rnorm(length(h), 0, 0.6), 0.98, method = "recursive"))
  round(seasonal + diurnal + weather + rnorm(length(h), 0, 0.3), 1)
}
