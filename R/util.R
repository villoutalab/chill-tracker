# util.R
# Time handling, logging and downloads.
#
# Time convention: every hourly value is stamped at the END of its hour, in UTC.
# Days run midnight to midnight Eastern Standard Time (UTC-5) all year, so every
# day has 24 hours: the stamps 01:00, 02:00, ... 24:00 EST.

EST_OFFSET_S <- -5 * 3600
USER_AGENT <- "chill-tracker (Villouta Lab, University of Rhode Island; https://github.com/villoutalab/chill-tracker)"

log_msg <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), "Z  ", ..., "\n", sep = "")
  flush(stdout())
}

utc <- function(x, format = "%Y-%m-%d %H:%M:%S") as.POSIXct(x, tz = "UTC", format = format)

# The EST day that an hour-ending UTC stamp belongs to.
est_day <- function(t_utc) as.Date(as.POSIXct(t_utc, tz = "UTC") + EST_OFFSET_S - 3600, tz = "UTC")

# The hour of the EST day, 1 to 24, for an hour-ending UTC stamp.
est_hour <- function(t_utc) {
  h <- as.POSIXlt(as.POSIXct(t_utc, tz = "UTC") + EST_OFFSET_S, tz = "UTC")$hour
  ifelse(h == 0, 24L, h)
}

# Hour-ending UTC stamps that cover the EST days first..last (24 per day).
hour_grid <- function(first_day, last_day) {
  first_day <- as.Date(first_day); last_day <- as.Date(last_day)
  if (last_day < first_day) return(as.POSIXct(character(0), tz = "UTC"))
  from <- as.POSIXct(paste(first_day, "00:00:00"), tz = "UTC") - EST_OFFSET_S + 3600
  to <- as.POSIXct(paste(last_day + 1, "00:00:00"), tz = "UTC") - EST_OFFSET_S
  seq(from, to, by = "hour")
}

# Today's date in EST.
est_today <- function(now = Sys.time()) as.Date(as.POSIXct(now, tz = "UTC") + EST_OFFSET_S, tz = "UTC")

# Download a URL and return the body as one string. Retries on network errors,
# on throttling (429) and on server errors (5xx), with a growing pause. After a
# "too many requests" answer the pauses are long (a minute and more, or what the
# service asks for), because a service that throttles may refuse all contact
# from the same address for a few minutes.
# The defaults can be changed for a whole run with options(chill.tries = ,
# chill.pause = , chill.pause_429 = , chill.timeout = ).
http_get <- function(url, tries = getOption("chill.tries", 5), pause = getOption("chill.pause", 10),
                     timeout = getOption("chill.timeout", 180), post_json = NULL) {
  last <- "no attempt"
  throttled <- FALSE; status <- NA_integer_
  for (i in seq_len(tries)) {
    h <- curl::new_handle()
    curl::handle_setopt(h, timeout = timeout, connecttimeout = 30, followlocation = TRUE, useragent = USER_AGENT)
    if (!is.null(post_json)) {
      curl::handle_setopt(h, copypostfields = post_json)
      curl::handle_setheaders(h, "Content-Type" = "application/json", "Accept" = "application/json")
    }
    res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
    asked <- 0
    status <- if (inherits(res, "error")) NA_integer_ else res$status_code
    if (inherits(res, "error")) {
      last <- gsub("[\r\n]+", " ", conditionMessage(res))
    } else if (res$status_code == 200) {
      body <- rawToChar(res$content)
      Encoding(body) <- "UTF-8"
      return(body)
    } else {
      last <- paste("HTTP", res$status_code)
      if (!(res$status_code %in% c(408, 429) || res$status_code >= 500)) break
      if (res$status_code == 429) {
        throttled <- TRUE
        ra <- tryCatch(suppressWarnings(as.numeric(curl::parse_headers_list(res$headers)[["retry-after"]])), error = function(e) NA_real_)
        if (length(ra) == 1 && !is.na(ra)) asked <- min(ra, 900)
      }
    }
    if (i < tries) {
      wait <- max(if (throttled) getOption("chill.pause_429", 60) * i else pause * i, asked)
      log_msg("  download failed (", last, "), try ", i, " of ", tries, "; waiting ", wait, " s")
      Sys.sleep(wait)
    }
  }
  # "not found" (404) can be told apart from every other failure: tryCatch(..., http_not_found = )
  stop(structure(class = c(if (identical(as.integer(status), 404L)) "http_not_found", "error", "condition"),
                 list(message = paste0("Download failed after ", i, " tries (", last, "): ", substr(url, 1, 200)), call = NULL)))
}

url_encode <- function(x) utils::URLencode(x, reserved = TRUE)

# Run-length groups of consecutive equal values; NA never joins a run.
run_id <- function(x) {
  n <- length(x)
  if (n == 0) return(integer(0))
  change <- c(TRUE, !(x[-1] == x[-n]))
  change[is.na(change)] <- TRUE
  cumsum(change)
}
