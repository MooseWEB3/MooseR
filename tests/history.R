library(MooseR)

assign_version <- MooseR:::moose_history_assign
versions <- as.Date(c("2023-01-02", "2023-01-09", "2023-01-23"))
dates <- as.Date(c("2023-01-01", "2023-01-02", "2023-01-08", "2023-01-09",
                   "2023-01-15", "2023-01-16", "2023-01-29", "2023-01-30", NA))
stopifnot(identical(
  format(assign_version(dates, versions)),
  c(NA, "2023-01-02", "2023-01-02", "2023-01-09", "2023-01-09", NA, "2023-01-23", NA, NA)
))

parse_dates <- MooseR:::moose_history_dates
stopifnot(
  identical(format(parse_dates(c("2025-06-15", " 2025-06-16 10:30:00", "15/06/2025", NA))),
            c("2025-06-15", "2025-06-16", NA, NA)),
  identical(format(parse_dates(as.POSIXct("2025-06-15 23:30:00", tz = "America/Edmonton"))), "2025-06-15"),
  identical(format(parse_dates(factor("2024-02-29"))), "2024-02-29")
)
stopifnot(inherits(try(parse_dates(20250615), silent = TRUE), "try-error"))

# A fake server: /versions lists three weeks; a route's distance encodes the
# version in the URL, so the test can see which road network each row used.
seen <- new.env(parent = emptyenv())
seen$urls <- character()
seen$auth <- logical()
fake_server <- function(req) {
  request <- req
  seen$urls <- c(seen$urls, request$url)
  seen$auth <- c(seen$auth, "Authorization" %in% names(request$headers))
  if (grepl("/history/versions$", request$url)) {
    return(httr2::response_json(body = list(versions = list("2023-01-02", "2023-01-09", "2025-06-09"))))
  }
  version <- sub("^.*/history/([0-9-]{10})/route/v1/driving/.*$", "\\1", request$url)
  stopifnot(nchar(version) == 10L)
  httr2::response_json(body = list(code = "Ok", routes = list(list(
    distance = as.numeric(format(as.Date(version), "%Y%m%d")), duration = 60
  ))))
}

trips <- data.frame(
  id = 1:6,
  when = c("2023-01-10", "2025-06-15", "2023-01-03", "2022-01-01", NA, "2023-01-12"),
  a_lat = 53.5, a_lon = -113.5, b_lat = c(53.6, 53.6, 53.6, 53.6, 53.6, 53.7), b_lon = -113.6,
  stringsAsFactors = FALSE
)
run <- function(...) {
  httr2::with_mocked_responses(fake_server, Moose_travel_history(
    trips, date = "when", start_latitude = "a_lat", start_longitude = "a_lon",
    end_latitude = "b_lat", end_longitude = "b_lon",
    server = "https://routing.example.org/history", username = "user", password = "secret",
    progress = FALSE, ...
  ))
}
warned <- character()
result <- withCallingHandlers(run(), warning = function(w) {
  warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning")
})
stopifnot(
  identical(names(result), c(names(trips), "travel_distance_meters", "travel_time_seconds", "road_network_date")),
  identical(result$id, 1:6), identical(result$when, trips$when),
  identical(format(result$road_network_date),
            c("2023-01-09", "2025-06-09", "2023-01-02", NA, NA, "2023-01-09")),
  identical(result$travel_distance_meters, c(20230109, 20250609, 20230102, NA, NA, 20230109)),
  identical(result$travel_time_seconds, c(60, 60, 60, NA, NA, 60)),
  inherits(result$road_network_date, "Date"),
  length(warned) == 1L, grepl("2 row\\(s\\)", warned), grepl("2023-01-02 to 2025-06-15", warned),
  # one versions request, then one route per distinct trip and version
  sum(grepl("/versions$", seen$urls)) == 1L, length(seen$urls) == 5L,
  all(seen$auth), length(seen$auth) == 5L
)

# on_error = "na" is silent; an existing version column needs overwrite.
silent <- withCallingHandlers(run(on_error = "na"), warning = function(w) stop("unexpected warning"))
stopifnot(identical(silent$travel_distance_meters, result$travel_distance_meters))
trips$road_network_date <- "old"
stopifnot(inherits(try(run(on_error = "na"), silent = TRUE), "try-error"))
again <- run(on_error = "na", overwrite = TRUE)
stopifnot(inherits(again$road_network_date, "Date"), ncol(again) == ncol(result))
trips$road_network_date <- NULL

# Rejected credentials always stop; so do missing settings.
rejected <- function(req) httr2::response(status_code = 401L)
error <- try(httr2::with_mocked_responses(rejected, Moose_travel_history(
  trips, "when", "a_lat", "a_lon", "b_lat", "b_lon",
  server = "https://routing.example.org/history", username = "user", password = "bad",
  on_error = "na", progress = FALSE)), silent = TRUE)
stopifnot(inherits(error, "try-error"), grepl("rejected the username or password", error))
old <- Sys.getenv(c("MOOSER_HISTORY_SERVER", "MOOSER_ROUTING_USER", "MOOSER_ROUTING_PASSWORD"), unset = NA)
Sys.unsetenv(names(old))
error <- try(Moose_travel_history(trips, "when", "a_lat", "a_lon", "b_lat", "b_lon", progress = FALSE), silent = TRUE)
stopifnot(grepl("MOOSER_HISTORY_SERVER", error))
error <- try(Moose_travel_history(trips, "when", "a_lat", "a_lon", "b_lat", "b_lon",
                                  server = "https://routing.example.org/history", progress = FALSE), silent = TRUE)
stopifnot(grepl("MOOSER_ROUTING_USER", error))
error <- try(Moose_travel_history(trips, "when", "a_lat", "a_lon", "b_lat", "b_lon",
                                  server = "http://routing.example.org/history", username = "u", password = "p",
                                  progress = FALSE), silent = TRUE)
stopifnot(grepl("HTTPS", error))
if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))

# Nearest hospitals: each version's rows go to Moose_nearest_hospitals() with
# that version's server; a tibble-like class and row order are kept.
calls <- list()
original <- MooseR::Moose_nearest_hospitals
fake_nearest <- function(dataset, ..., server, username, password, engine) {
  calls[[length(calls) + 1L]] <<- list(server = server, n = nrow(dataset), user = username, engine = engine)
  dataset$nearest_hospital_1 <- sub("^.*/", "", server)
  dataset
}
utils::assignInNamespace("Moose_nearest_hospitals", fake_nearest, ns = "MooseR")
places <- data.frame(when = as.Date(c("2025-06-10", "2023-01-02", "2025-06-11")), longitude = -113.5, latitude = 53.5)
class(places) <- c("tbl_df", "tbl", "data.frame")
out <- httr2::with_mocked_responses(fake_server, Moose_nearest_hospitals_history(
  places, date = "when", server = "https://routing.example.org/history/",
  username = "user", password = "secret", progress = FALSE))
utils::assignInNamespace("Moose_nearest_hospitals", original, ns = "MooseR")
stopifnot(
  identical(class(out), class(places)),
  identical(out$nearest_hospital_1, c("2025-06-09", "2023-01-02", "2025-06-09")),
  identical(format(out$road_network_date), c("2025-06-09", "2023-01-02", "2025-06-09")),
  length(calls) == 2L, identical(vapply(calls, `[[`, 1L, "n"), c(1L, 2L)),
  identical(calls[[1]]$server, "https://routing.example.org/history/2023-01-02"),
  identical(calls[[2]]$engine, "osrm")
)
