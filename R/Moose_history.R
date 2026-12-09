#' Nearest hospitals and travel on the road network of the time
#'
#' `Moose_nearest_hospitals_history()` and `Moose_travel_history()` work like
#' [Moose_nearest_hospitals()] (OSRM engine) and [Moose_travel()], but route
#' every row on the road network as it was around the row's date. They need a
#' MooseR historical routing server: a password-protected service that holds
#' one OSRM road network per week, built from OpenStreetMap as it stood on
#' that Monday.
#'
#' Each row uses the newest version dated on or before its date, provided the
#' version is at most six days older. Rows with a missing date, or a date
#' outside the weeks the server holds, get `NA` results and are reported in
#' one warning. Rows are grouped by version, so each version is requested as a
#' block; the server loads a version the first time it is asked for, which
#' takes about a second.
#'
#' Results describe the mapped road network, not traffic: travel times are
#' OSRM estimates from speed limits and road types. A road appears in a
#' version once OpenStreetMap contributors had mapped it as open, which can
#' differ from its opening day by days or weeks. The candidate hospitals are
#' not historical: supply `hospitals` to use the list that applied at the
#' time.
#'
#' Coordinates are sent to the server and may appear in its logs.
#'
#' @param dataset A data frame or tibble. Rows and columns are retained.
#' @param date Name of the column holding each row's date: a `Date`, a
#'   date-time, or text in `YYYY-MM-DD` form.
#' @param longitude,latitude,hospitals,emergency_only,travel_time_format
#'   Passed to [Moose_nearest_hospitals()].
#' @param start_latitude,start_longitude,end_latitude,end_longitude,distance_column,time_column
#'   Passed to [Moose_travel()].
#' @param server HTTPS base URL of the historical routing server, ending in
#'   its history path. `NULL` reads the `MOOSER_HISTORY_SERVER` environment
#'   variable.
#' @param username,password Credentials for the server. Supply both or
#'   neither; when omitted they are read from `MOOSER_ROUTING_USER` and
#'   `MOOSER_ROUTING_PASSWORD`. Keep them in a private `.Renviron` file, not
#'   in scripts or Git.
#' @param version_column Name of the added column recording the road-network
#'   version (a `Date`) used for each row.
#' @param overwrite Logical. Replace existing output columns if `TRUE`.
#' @param on_error One of `"warn"`, `"stop"`, or `"na"`, as in the underlying
#'   functions. With `"warn"`, warnings from all versions are combined into
#'   one. A rejected username or password always stops the call.
#' @param timeout Positive seconds allowed for each request.
#' @param progress Logical. Print one line per road-network version.
#'
#' @return `dataset` with the output columns of [Moose_nearest_hospitals()]
#'   or [Moose_travel()], followed by `version_column`.
#'
#' @seealso [Moose_nearest_hospitals()], [Moose_travel()]
#'
#' @examples
#' \dontrun{
#' # In ~/.Renviron: MOOSER_HISTORY_SERVER, MOOSER_ROUTING_USER and
#' # MOOSER_ROUTING_PASSWORD.
#' events <- data.frame(
#'   event_date = as.Date(c("2023-03-15", "2025-06-15")),
#'   lon = c(-113.4938, -114.0719), lat = c(53.5461, 51.0447),
#'   dispatch_lon = c(-113.5244, -114.1335), dispatch_lat = c(53.5208, 51.0646)
#' )
#' hospitals <- Moose_nearest_hospitals_history(
#'   events, date = "event_date", longitude = "lon", latitude = "lat"
#' )
#' trips <- Moose_travel_history(
#'   events, date = "event_date",
#'   start_latitude = "dispatch_lat", start_longitude = "dispatch_lon",
#'   end_latitude = "lat", end_longitude = "lon"
#' )
#' }
#'
#' @name Moose_history
NULL

#' @rdname Moose_history
#' @export
Moose_nearest_hospitals_history <- function(dataset,
                                            date,
                                            longitude = "longitude",
                                            latitude = "latitude",
                                            hospitals = NULL,
                                            emergency_only = FALSE,
                                            server = NULL,
                                            username = NULL,
                                            password = NULL,
                                            version_column = "road_network_date",
                                            overwrite = FALSE,
                                            on_error = c("warn", "stop", "na"),
                                            timeout = 60,
                                            progress = interactive(),
                                            travel_time_format = FALSE) {
  on_error <- match.arg(on_error)
  moose_history_apply(
    dataset, date, server, username, password, version_column, overwrite,
    on_error, timeout, progress,
    fun = function(rows, server, username, password) {
      Moose_nearest_hospitals(
        rows, longitude = longitude, latitude = latitude,
        hospitals = hospitals, emergency_only = emergency_only,
        server = server, username = username, password = password,
        overwrite = overwrite, on_error = on_error, timeout = timeout,
        delay = 0, progress = FALSE, travel_time_format = travel_time_format,
        engine = "osrm"
      )
    }
  )
}

#' @rdname Moose_history
#' @export
Moose_travel_history <- function(dataset,
                                 date,
                                 start_latitude,
                                 start_longitude,
                                 end_latitude,
                                 end_longitude,
                                 server = NULL,
                                 username = NULL,
                                 password = NULL,
                                 distance_column = "travel_distance_meters",
                                 time_column = "travel_time_seconds",
                                 version_column = "road_network_date",
                                 overwrite = FALSE,
                                 on_error = c("warn", "stop", "na"),
                                 timeout = 60,
                                 progress = interactive()) {
  on_error <- match.arg(on_error)
  moose_history_apply(
    dataset, date, server, username, password, version_column, overwrite,
    on_error, timeout, progress,
    fun = function(rows, server, username, password) {
      Moose_travel(
        rows, start_latitude = start_latitude, start_longitude = start_longitude,
        end_latitude = end_latitude, end_longitude = end_longitude,
        server = server, username = username, password = password,
        distance_column = distance_column, time_column = time_column,
        overwrite = overwrite, on_error = on_error, timeout = timeout,
        delay = 0, progress = FALSE
      )
    }
  )
}

# The server, username and password to use, from the arguments or the
# environment.
moose_history_connection <- function(server, username, password) {
  if (is.null(server)) {
    server <- trimws(Sys.getenv("MOOSER_HISTORY_SERVER"))
    if (!nzchar(server)) {
      stop("Supply `server`, or set MOOSER_HISTORY_SERVER in your .Renviron file.", call. = FALSE)
    }
  }
  moose_check_text(server, "server")
  if (is.null(username) != is.null(password)) {
    stop("`username` and `password` must be supplied together.", call. = FALSE)
  }
  if (is.null(username)) {
    username <- trimws(Sys.getenv("MOOSER_ROUTING_USER"))
    password <- Sys.getenv("MOOSER_ROUTING_PASSWORD")
    if (!nzchar(username) || !nzchar(password)) {
      stop("Supply `username` and `password`, or set MOOSER_ROUTING_USER and ",
           "MOOSER_ROUTING_PASSWORD in your .Renviron file.", call. = FALSE)
    }
  }
  moose_check_text(username, "username")
  moose_check_text(password, "password")
  list(server = moose_validate_routing_server(server, authenticated = TRUE),
       username = username, password = password)
}

# The road-network versions the server holds, as sorted dates.
moose_history_versions <- function(connection, timeout) {
  token <- jsonlite::base64_enc(charToRaw(enc2utf8(
    paste0(connection$username, ":", connection$password)
  )))
  request <- httr2::request(paste0(connection$server, "/versions")) |>
    httr2::req_timeout(timeout) |>
    httr2::req_options(followlocation = 0L) |>
    httr2::req_error(is_error = function(response) FALSE) |>
    httr2::req_headers_redacted(Authorization = paste("Basic", token))
  response <- httr2::req_perform(request)
  status <- httr2::resp_status(response)
  if (status %in% c(401L, 403L)) {
    stop("The historical routing server rejected the username or password.", call. = FALSE)
  }
  versions <- if (status == 200L) {
    tryCatch(
      httr2::resp_body_json(response, check_type = FALSE, simplifyVector = TRUE)$versions,
      error = function(e) NULL
    )
  }
  versions <- suppressWarnings(as.Date(as.character(unlist(versions)), format = "%Y-%m-%d"))
  if (!length(versions) || anyNA(versions)) {
    stop("The historical routing server did not return its list of versions (HTTP ",
         status, "). Check `server`.", call. = FALSE)
  }
  sort(unique(versions))
}

# Dates from a Date, date-time or `YYYY-MM-DD` text column; anything else NA.
moose_history_dates <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(format(x, "%Y-%m-%d"), format = "%Y-%m-%d"))
  if (is.factor(x)) x <- as.character(x)
  if (!is.character(x)) {
    stop("The `date` column must hold dates, date-times or `YYYY-MM-DD` text.", call. = FALSE)
  }
  as.Date(substr(trimws(x), 1L, 10L), format = "%Y-%m-%d")
}

# The version for each date: the newest one on or before it and at most six
# days older, else NA.
moose_history_assign <- function(dates, versions) {
  position <- findInterval(as.numeric(dates), as.numeric(versions))
  position[is.na(dates) | position == 0L] <- NA_integer_
  assigned <- versions[position]
  assigned[!is.na(assigned) & as.numeric(dates - assigned) > 6] <- NA
  assigned
}

# Apply `fun` to the rows of each version against that version's road
# network, and return every row in its original order.
moose_history_apply <- function(dataset, date, server, username, password,
                                version_column, overwrite, on_error, timeout,
                                progress, fun) {
  if (!is.data.frame(dataset) || anyDuplicated(names(dataset))) {
    stop("`dataset` must be a data frame or tibble with unique column names.", call. = FALSE)
  }
  moose_check_text(date, "date")
  moose_check_text(version_column, "version_column")
  moose_check_flag(overwrite, "overwrite")
  moose_check_flag(progress, "progress")
  moose_check_number(timeout, "timeout", 0, inclusive = FALSE)
  if (!date %in% names(dataset)) {
    stop("`date` must name a column of `dataset`.", call. = FALSE)
  }
  if (version_column %in% names(dataset) && !overwrite) {
    stop("`dataset` already has a `", version_column,
         "` column. Use `overwrite = TRUE` to replace it.", call. = FALSE)
  }
  if (identical(version_column, date)) {
    stop("`version_column` must differ from `date`.", call. = FALSE)
  }
  dates <- moose_history_dates(dataset[[date]])
  connection <- moose_history_connection(server, username, password)
  available <- moose_history_versions(connection, timeout)
  version <- moose_history_assign(dates, available)
  versions <- sort(unique(version[!is.na(version)]))
  if (!length(versions)) {
    stop("No row has a date covered by the historical routing server.", call. = FALSE)
  }
  input <- dataset[setdiff(names(dataset), version_column)]
  problems <- character()
  pieces <- vector("list", length(versions))
  for (i in seq_along(versions)) {
    rows <- which(!is.na(version) & version == versions[i])
    if (progress) {
      message(sprintf("[%d/%d] road network %s: %d row(s)", i, length(versions),
                      format(versions[i]), length(rows)))
    }
    piece <- withCallingHandlers(
      fun(input[rows, , drop = FALSE],
          server = paste0(connection$server, "/", format(versions[i])),
          username = connection$username, password = connection$password),
      warning = function(w) {
        problems <<- c(problems, paste0(format(versions[i]), ": ", conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    )
    pieces[[i]] <- cbind(.moose_row = rows, as.data.frame(piece, stringsAsFactors = FALSE))
  }
  done <- do.call(rbind, pieces)
  columns <- setdiff(names(done), ".moose_row")
  result <- done[rep(NA_integer_, nrow(dataset)), columns, drop = FALSE]
  result[names(input)] <- as.data.frame(input, stringsAsFactors = FALSE)
  result[done$.moose_row, columns] <- done[columns]
  result[[version_column]] <- version
  rownames(result) <- NULL
  if (inherits(dataset, "tbl_df")) {
    class(result) <- class(dataset)
  } else {
    rownames(result) <- rownames(dataset)
  }
  uncovered <- sum(is.na(version))
  if (uncovered && on_error != "na") {
    problems <- c(sprintf(
      "%d row(s) have a missing date or a date outside the server's versions (%s to %s); their results are NA.",
      uncovered, format(min(available)), format(max(available) + 6)
    ), problems)
  }
  if (length(problems)) {
    shown <- utils::head(problems, 5L)
    if (length(problems) > 5L) shown <- c(shown, sprintf("... and %d more.", length(problems) - 5L))
    warning(paste(shown, collapse = "\n"), call. = FALSE)
  }
  result
}
