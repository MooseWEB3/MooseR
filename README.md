# MooseR

[English](#english) | [Français](#francais) | [Português](#portugues)

<a id="english"></a>

## English

MooseR is a small R utility package for common data-cleaning and summary-table
tasks. It includes helpers for column-name cleaning, duplicate detection,
uniqueness checks, quote removal, one-row summaries for categorical and
continuous variables, covariate balance comparison, stable de-identified SID
generation, and date formatting.

The core data-cleaning helpers are intentionally lightweight. The personal-name
masking workflow can use `reticulate` plus spaCy when Python is available, but it
also has a pure R regex fallback for locked-down work computers where Python
cannot be changed. MooseR requires R 4.1.0 or later. It is tested with
R 4.6.1 (`R CMD check --as-cran` passes with no errors, warnings or notes) and
uses only base-R functions and arguments that already exist in R 4.3.0.

### Installation

Install the development version from GitHub:

```r
install.packages("remotes")
remotes::install_github("MooseWEB3/MooseR", upgrade = "never")
```

Load the package:

```r
library(MooseR)
```

If you need to reinstall the latest GitHub version over an existing local copy:

```r
remotes::install_github("MooseWEB3/MooseR", force = TRUE, upgrade = "never")
```

### Built-in Alberta hospital data

`alberta_hospitals` is an offline data frame containing **112 facilities** with
hospital names, full addresses, cities, postal codes, latitude and longitude.
Each record also includes its AHS facility ID, source links, inclusion basis and
retrieval date (**October 12, 2026**).

```r
library(MooseR)
data("alberta_hospitals", package = "MooseR")

head(alberta_hospitals[c("hospital_name", "address", "latitude", "longitude")])
subset(alberta_hospitals, city == "Edmonton")
subset(alberta_hospitals, emergency_24h == 1L)
?alberta_hospitals
```

The dataset covers the 104 Alberta locations listed in the official
[AHS Hospitals directory](https://www.albertahealthservices.ca/findhealth/service.aspx?Id=1001416),
plus eight inpatient specialist facilities documented in the help page.
Lloydminster Hospital is excluded because its address is in Saskatchewan.
Standalone outpatient clinics, continuing-care/auxiliary facilities and historical
hospitals are outside the scope. Separately named facilities sharing a campus
remain separate rows. This snapshot does not guarantee an exhaustive legal
register or indicate current emergency-service availability.

`emergency_24h` is an integer **1/0 flag** for a hospital's own emergency
department with a published regular **24-hour, seven-day schedule**. `0` includes
both facilities without an ED and those with limited scheduled ED hours.
The October 12, 2026 review has **94 ones and 18 zeros**. It uses ED-specific
hours, not general hospital opening hours. Individual temporary closures do not
change the flag; ongoing reduced weekly schedules count as `0`.
Per-facility sources, assessments and review dates are bundled in
`alberta-hospitals-emergency.csv` alongside the location CSV.

Coordinates come directly from the AHS web map in decimal degrees; they are
facility locations, not verified vehicle entrances. Loading the data requires
no internet connection, geocoding service or API key. The existing
`alberta_health_facilities` dataset remains the broader list of facility names.

An auditable CSV is included in the installed package:

```r
system.file("extdata", "alberta-hospitals.csv", package = "MooseR")
```

Maintainers can refresh the sources with `data-raw/update-alberta-hospitals.py`
and rebuild the R data with `data-raw/create-alberta-hospitals.R`.
Scope, refresh instructions and source attribution are recorded in
[`data-raw/alberta-hospitals-sources.txt`](data-raw/alberta-hospitals-sources.txt).

### Three nearest hospitals and two fixed destinations

`Moose_nearest_hospitals()` adds **13 columns** to a data frame: nine for the
three nearest hospitals by increasing road-route distance, plus four for routes
to **Foothills Medical Centre** and **University of Alberta Hospital**. The
nearest-three candidates default to all facilities in `alberta_hospitals`.

```r
locations <- data.frame(
  longitude = c(-113.4938, -114.0719),
  latitude = c(53.5461, 51.0447)
)

result <- Moose_nearest_hospitals(locations)

# Format all five travel times as HH:MM:SS:
result_hms <- Moose_nearest_hospitals(locations, travel_time_format = TRUE)

# Restrict the nearest three to hospitals with a regular 24-hour ED;
# the four fixed-destination columns are still included:
result_ed <- Moose_nearest_hospitals(locations, emergency_only = TRUE)

# If your coordinate columns have different names:
result <- Moose_nearest_hospitals(my_data, longitude = "lon", latitude = "lat")
```

For each rank `1`, `2`, and `3`, the added columns are:

| Column (`i` = rank) | Contents |
| --- | --- |
| `nearest_hospital_i` | Hospital name |
| `nearest_hospital_i_travel_time_seconds` | Estimated driving time in seconds |
| `nearest_hospital_i_travel_distance_meters` | Driving distance in metres |

The four fixed-destination columns are always included, even when either
hospital is already among the nearest three:

| Column | Contents |
| --- | --- |
| `foothills_medical_centre_travel_time_seconds` | Time to Foothills Medical Centre, seconds |
| `foothills_medical_centre_travel_distance_meters` | Distance to Foothills Medical Centre, metres |
| `university_of_alberta_hospital_travel_time_seconds` | Time to University of Alberta Hospital, seconds |
| `university_of_alberta_hospital_travel_distance_meters` | Distance to University of Alberta Hospital, metres |

Set `travel_time_format = TRUE` to return **all five travel-time columns** as
`HH:MM:SS` character strings, using `Moose_second2format()`. For example, 1000
seconds becomes `"00:16:40"`. The default is `FALSE` (numeric seconds).
Column names, including their `_seconds` suffix, stay the same, and the function
still adds 13 columns. Distances remain numeric metres. Missing times remain
`NA`; fractional seconds round to the nearest second (half seconds round up),
and hours can exceed 24. Formatting happens after ranking, so it does not change
the selected hospitals or their order.

These two destinations always use their bundled coordinates. A custom
`hospitals` list or `emergency_only = TRUE` affects only the nearest-three
candidates. Fixed destinations outside that candidate list do not enter its
ranking. Routes are reused when a candidate has the same coordinates.

Original rows and columns are retained. Every eligible hospital is compared,
and repeated origin coordinates share one lookup. Equal distances are ordered
by travel time, then hospital row order. Co-located facilities remain separate
candidates. Invalid input coordinates produce 13 `NA` values. A failed candidate
request leaves all nine nearest-hospital results as `NA` with a warning.
Successful fixed-hospital results are retained independently; a failed or
unreachable fixed destination gets `NA` in its two columns. If fewer than three
candidates are reachable, available ranks are returned and the rest are `NA`.
Use `on_error = "stop"` to stop on these issues, or `"na"` to suppress warnings.

By default, routing uses the [OSRM Table service](https://project-osrm.org/docs/v5.24.0/api/#table-service),
with the same metres/seconds units as `Moose_travel()`. Distances follow OSRM's
fastest routes, rather than guaranteed minimum-length road paths; time estimates
do not include live traffic. The default public server requires network access
and no API key, and is intended for light use. Coordinates are sent to the chosen
server. For larger datasets or local routing, supply your own server, for example
`server = "http://127.0.0.1:5001"`. The server must support Table distance and
duration annotations. See `?Moose_nearest_hospitals` for batching, credentials,
custom hospital lists and overwrite options.

#### Google Routes from any computer

`engine = "google"` uses the Google Routes API in one of two ways
(`google_backend`):

- **Directly with your own API key** (`google_backend = "google"`): requests go
  straight to Google (`https://routes.googleapis.com`), so they work on work
  networks that block the MooseR proxy, and no MooseR computer needs to be on.
- **Through the MooseR proxy** (`google_backend = "mooser_proxy"`): requests go
  to the password-protected proxy (`https://google-routes.mooseweb3.com`), which
  keeps the API key; the computer running R needs only the proxy username and
  password, but the computer hosting the proxy must be on, awake and online.

The default, `google_backend = "auto"`, uses your API key when one is set and
the proxy otherwise. Keep either in that computer's private `~/.Renviron` (open
it with `usethis::edit_r_environ()`), never in a script or in Git:

```text
# Direct to Google:
GOOGLE_MAPS_API_KEY=your_google_maps_api_key

# Or through the MooseR proxy:
MOOSER_GOOGLE_USER=your_username
MOOSER_GOOGLE_PASSWORD=your_password
```

Restart R, then:

```r
result <- Moose_nearest_hospitals(my_data, longitude = "lon", latitude = "lat",
                                  engine = "google")
```

For a direct key, enable the Routes API and billing for its Google Cloud
project, and in the Google Cloud console restrict the key to the Routes API and
to your office's IP addresses, and set a daily quota. Requests are billed to
that project.

Each Google route is a billable Compute Routes request (`TRAFFIC_UNAWARE`).
Hospitals are routed in order of straight-line distance until no remaining
hospital could be nearer by road than the current third-nearest, so a location
usually needs a few requests plus the two fixed hospitals; `max_candidates`
(default 15) caps this. A rejected API key, username or password stops
immediately. `server`, `profile` and `batch_size` apply only to OSRM.

### The same result with sf and osrm: `Moose_nearest_hospitals_2()`

`Moose_nearest_hospitals_2()` adds the same **13 columns** with the same ranking
rules, but is built only on the [`sf`](https://cran.r-project.org/package=sf)
and [`osrm`](https://cran.r-project.org/package=osrm) packages: locations and
hospitals become `sf` points, and routes come from `osrm::osrmTable()` on the
server the `osrm` package uses by default (the public
[routing.openstreetmap.de](https://routing.openstreetmap.de/about.html) server,
`"car"` profile). No MooseR or private server is involved.
`Moose_nearest_hospitals()` is unchanged. Install the two packages once; both
install on R 4.3.0 (current `sf` needs R 4.1.0 or later, `osrm` R 3.5.0 or later):

```r
install.packages(c("sf", "osrm"))
```

```r
result <- Moose_nearest_hospitals_2(locations)
result <- Moose_nearest_hospitals_2(my_data, longitude = "lon", latitude = "lat",
                                    travel_time_format = TRUE)

# sf points in any coordinate reference system; the result stays an sf object:
points <- sf::st_as_sf(locations, coords = c("longitude", "latitude"), crs = 4326)
result_sf <- Moose_nearest_hospitals_2(sf::st_transform(points, 3400))
```

Differences from `Moose_nearest_hospitals()`:

- One request routes up to 89 locations against all 112 hospitals (at most
  `max_table_size` locations and `max_table_size^2` location-hospital pairs;
  default 100), so even large data sets need few requests. A failed request
  affects every location in it.
- The default server differs from `Moose_nearest_hospitals()`
  (`router.project-osrm.org`), so default results can differ by more than
  rounding.
- The public server allows one request per second and no heavy use, so
  requests are at least 1 second apart by default (`delay = 1`), also across
  calls. Coordinates are sent to that server. Routes use OpenStreetMap data,
  © OpenStreetMap contributors (ODbL).
- `osrm` reports minutes to one decimal place, so travel times are multiples of
  6 seconds, and distances are whole metres. Values can differ slightly from
  `Moose_nearest_hospitals()`, and hospitals less than a metre apart in route
  distance can swap ranks.
- `dataset` and `hospitals` can be `sf` POINT objects.
- OSRM through `osrm` only: there is no `engine = "google"`, `max_candidates`,
  `timeout`, `username` or `password`; `osrm.server` and `osrm.profile`
  (defaulting to the `osrm` package's options) replace `server` and `profile`,
  and `max_table_size` replaces `batch_size`.

See `?Moose_nearest_hospitals_2` for details.

### Offline driving time to Foothills Medical Centre

`Moose_travel2FMC()` adds the estimated driving time (minutes) and road distance
(kilometres) to **Foothills Medical Centre** without any network access, so
coordinates never leave the computer. It reads the bundled `fmc_travel_grid`:
OSRM car routes to the hospital precomputed for grid points about every 280 m
in the Calgary region and about every 1 km elsewhere in Alberta. Each location
is interpolated from its four surrounding grid points.

```r
events <- Moose_travel2FMC(events,
                           longitude = "Event_Longitude",
                           latitude = "Event_Latitude")
# Adds fmc_travel_time_minutes and fmc_travel_distance_km
```

Times are free-flow estimates without traffic. Locations outside the grids, or
with no road within 5 km, return `NA`. `fmc_travel_grid$validation` reports the
measured error against exact routes. Maintainers rebuild the grid on a computer
running the local Alberta OSRM server with
`source("data-raw/create-fmc-travel-grid.R")`.

To browse or export the precomputed values, use the bundled table
`fmc_travel_points`: one row per grid point, with the cell's longitude and
latitude range, driving time in minutes and distance in kilometres.

```r
View(fmc_travel_points)
write.csv(fmc_travel_points, "fmc_travel_points.csv", row.names = FALSE)
```

### Startup package loading

Load the default MooseR workflow package set in the current R session:

```r
Moose_load_mooser_packages()
```

The default set is:

```r
Moose_default_mooser_packages()
```

To make R or RStudio load those packages automatically every time it starts,
run this once:

```r
Moose_enable_mooser_startup_packages()
```

This writes a MooseR-managed block to `~/.Rprofile`. Restart R or RStudio after
enabling it. To remove the automatic startup loading later:

```r
Moose_disable_mooser_startup_packages()
```

### Functions

MooseR keeps its original function names for backward compatibility. New code
should use the `Moose_`-prefixed names. Older names remain available so
existing scripts do not break.

> **Development notice:** `Moose_google_travel()` is currently in development
> and has not been formally released. `Moose_travel()` also remains
> experimental. Their interfaces, routing behavior, and returned results may
> change while development and testing are in progress. Do not rely on them for
> safety-critical, clinical, or production decisions without independent
> validation.

| Recommended function | Older compatible name | Purpose |
| --- | --- | --- |
| `Moose_fix_colname()` | `BD_fix_colname()` | Clean column names by replacing spaces and removing selected special characters. |
| `Moose_get_duplicates()` | `BD_get_duplicates()` | Find duplicated rows by one or more key columns. |
| `Moose_google_travel()` | - | In development: add Google Routes API travel distance and travel time; current traffic is disabled by default. |
| `Moose_nearest_hospitals()` | - | Add the three nearest hospitals with route time and distance, plus fixed routes to Foothills Medical Centre and University of Alberta Hospital (13 columns). |
| `Moose_nearest_hospitals_2()` | - | Same 13 columns as `Moose_nearest_hospitals()`, built only on the `sf` and `osrm` packages and the `osrm` default server; also accepts `sf` points. |
| `Moose_travel2FMC()` | - | Add offline estimated driving time (minutes) and distance (km) to Foothills Medical Centre from a bundled precomputed grid. |
| `Moose_check_unique()` | `BD_check_unique()` | Check whether a column contains unique values. |
| `Moose_count_unique_categories()` | `BD_count_unique_categories()` | Count unique categories in a variable. |
| `Moose_cross_table()` | - | Build a two-variable cross table with counts and percentages. |
| `Moose_data_type()` | - | Classify selected columns as continuous, categorical, date, or other. |
| `Moose_quote_rm()` | `BD_quote_rm()` | Remove common quote characters from character and factor columns. |
| `Moose_1_cat()` | `BD_1_cat()` | Build a one-row count and percentage table for a categorical variable. |
| `Moose_1_cont()` | `BD_1_cont()` | Build a one-row summary table for a continuous variable. |
| `Moose_compare_balance()` | `BD_compare_balance()` | Compare covariate balance between two data frames. |
| `Moose_SID_creator()` | `BD_SID_creator()` | Create a stable de-identified SID from name, date of birth, and gender. |
| `Moose_today()` | `BD_today()` | Return today's date in underscore and compact formats. |
| `Moose_read_csv()` | - | Import one CSV file or all CSV files in a directory. |
| `Moose_read_xlsx()` | - | Import one XLSX workbook or all XLSX files in a directory. |
| `Moose_read_rds()` | - | Import one RDS object or all RDS files in a directory. |
| `Moose_SRds()` | - | Save an R object to an RDS file. |
| `Moose_LRds()` | - | Restore an R object from an RDS file. |
| `Moose_setup_name_masking()` | `setup_name_masking()` | Prepare the spaCy engine when available, or the pure R regex fallback. |
| `Moose_check_name_masking()` | `check_name_masking()` | Report the current Python, spaCy, and model setup status. |
| `Moose_mask()` | - | Mask complete values or a chosen number of characters from the front or back. |
| `Moose_mask_person_names()` | `mask_person_names()` | Replace detected personal names in text with a replacement string. |
| `Moose_mask_PHN()` | - | Mask nine-digit Personal Health Numbers near a `PHN` label. |
| `Moose_mask_PHN_flag()` | - | Return 1 when a PHN is detected and 0 otherwise. |
| `Moose_detect_person_names()` | `detect_person_names()` | Return an audit table of detected names and character offsets. |
| `Moose_name_flag()` | - | Return a 1/0 vector showing whether each text value contains a detected personal name. |
| `Moose_mask_person_names2()` | - | Mask only exact or similar names from row-aligned known-name columns. |
| `Moose_name_flag2()` | - | Flag only exact or similar names from row-aligned known-name columns. |
| `Moose_apply_name_masking_rules()` | `apply_name_masking_rules()` | Apply supplementary regex-based name-masking rules. |
| `Moose_todate()` | - | Convert common date inputs to R `Date` values. |
| `Moose_todatetime()` | - | Convert common date and date-time inputs to R `POSIXct` values. |
| `Moose_second2format()` | - | Format seconds as `HH:MM:SS`, with cumulative hours. |
| `Moose_similarscore()` | - | Compare strings or numbers with a similarity score from 0 to 1, allowing common typos. |
| `Moose_withintime()` | - | Return 1/0 for whether two date-times are within a chosen interval; missing times return 0. |
| `Moose_travel()` | - | Experimental: add OSRM road travel distance and travel time for coordinate pairs. |
| `Moose_boost_data()` | - | Detect and convert date-like columns in a data set. |
| `Moose_load_packages()` | `load_packages()` | Install missing packages and load a package list. |
| `Moose_load_mooser_packages()` | `load_mooser_packages()` | Load the default MooseR startup package set. |
| `Moose_enable_mooser_startup_packages()` | `enable_mooser_startup_packages()` | Enable automatic package loading at R startup. |
| `Moose_disable_mooser_startup_packages()` | `disable_mooser_startup_packages()` | Disable automatic package loading at R startup. |

### Google travel (in development)

`Moose_google_travel()` is in development and has not been formally released.
It sends each unique valid origin-destination coordinate pair to the Google
Routes API and adds distance in metres and travel time in seconds. The default
`TRAFFIC_UNAWARE` preference does not use current traffic.

For a direct request, store a restricted key outside your script:

```r
Sys.setenv(GOOGLE_MAPS_API_KEY = "your_restricted_key")

result <- Moose_google_travel(
  dataset = trips,
  start_latitude = "start_lat",
  start_longitude = "start_lon",
  end_latitude = "end_lat",
  end_longitude = "end_lon"
)
```

The direct backend is pinned to `https://routes.googleapis.com`; callers cannot
change that endpoint. For another computer that must not receive the Google API
key, use the separately deployed MooseR proxy. The client sends only Basic Auth
credentials to the fixed `https://google-routes.mooseweb3.com` HTTPS endpoint:

```r
Sys.setenv(
  MOOSER_GOOGLE_USER = "your_proxy_username",
  MOOSER_GOOGLE_PASSWORD = "your_proxy_password"
)

result <- Moose_google_travel(
  dataset = trips,
  start_latitude = "start_lat",
  start_longitude = "start_lon",
  end_latitude = "end_lat",
  end_longitude = "end_lon",
  backend = "mooser_proxy"
)
```

The proxy is not included in the R package and must be deployed before proxy
mode will work. The proxy must inject its Google key server-side, overwrite or
strip any client-supplied Google key header, restrict allowed routes and HTTP
methods, and apply appropriate rate limits. Coordinates are ultimately sent to
Google in both modes.
Traffic-aware preferences currently use the Compute Routes Pro tier, and
`TWO_WHEELER` currently uses the Enterprise tier. Review current
[Google pricing](https://developers.google.com/maps/billing-and-pricing/pricing),
[Routes API billing](https://developers.google.com/maps/documentation/routes/usage-and-billing),
and [Routes API policies](https://developers.google.com/maps/documentation/routes/policies)
before large jobs or storing/displaying results.

### Examples

Clean column names:

```r
df <- data.frame("Col (1)" = 1:3, "Name's-Age" = c(20, 25, 30))
Moose_fix_colname(df)
```

Summarize a categorical variable:

```r
df <- data.frame(group = c("A", "B", "A", NA, "C", "B", "B"))
Moose_1_cat(df, "group", display_name = "Group")
```

Summarize a continuous variable:

```r
df <- data.frame(age = c(21, 34, 45, 52, NA, 63))
Moose_1_cont(df, "age", display_name = "Age")
```

Find duplicate rows by key:

```r
Moose_get_duplicates(mtcars, cyl, gear, .keep_all = FALSE)
```

Check uniqueness:

```r
Moose_check_unique(iris, Species)
Moose_check_unique(iris, "Species", na.rm = TRUE)
```

Create stable de-identified SIDs:

```r
Moose_SID_creator(
  first_name = c("Ann", "Marie"),
  last_name = c("Martin", "Dubois"),
  DOB_ready = c("1990-07-03", "2000/01/02"),
  gender = c("F", "M")
)
```

Compare balance between two data frames:

```r
set.seed(1)
a <- data.frame(x = rnorm(100), g = sample(c("M", "F"), 100, TRUE))
b <- data.frame(x = rnorm(120, 0.2, 1.1), g = sample(c("M", "F"), 120, TRUE))

Moose_compare_balance(a, b, vars = c("x", "g"), include_smd = TRUE)
```

Get today's date:

```r
Moose_today()
```

Format a duration in seconds:

```r
Moose_second2format(1000)
# [1] "00:16:40"

Moose_second2format(c(60, 3661, 90061, NA))
# [1] "00:01:00" "01:01:01" "25:01:01" NA

trips <- data.frame(travel_time_seconds = c(1000, 3661, NA))
trips$travel_time_formatted <- Moose_second2format(trips$travel_time_seconds)
```

The result is a character vector. Hours accumulate past 24; missing values
remain `NA`. Fractional seconds are rounded to the nearest whole second, with
half seconds rounded up. Non-missing input must be numeric, finite and
non-negative. This also works with the travel-time columns returned by
`Moose_travel()` and `Moose_nearest_hospitals()`.

Compare strings or numeric identifiers:

```r
Moose_similarscore("E123456", "e1223456")
# [1] 0.875

Moose_similarscore(123456, "123456")
# [1] 1

Moose_similarscore("AB12", "AB21")
# [1] 0.75

Moose_similarscore("ABC", "abc", ignore_case = FALSE)
# [1] 0

records <- data.frame(
  original = c("E123456", "ABC", NA),
  entered = c("e1223456", "abc", "XYZ")
)
records$similarity <- Moose_similarscore(records$original, records$entered)
# Scores: 0.875, 1, NA
```

`Moose_similarscore()` converts numbers to strings and ignores case by default.
It uses normalized optimal string alignment (restricted Damerau-Levenshtein)
distance: `1 - edits / longer_string_length`. Each insertion, deletion,
substitution or adjacent swap costs one edit, without editing a substring more
than once. Thus `0.875` means 87.5% similarity under this rule; it is not a
probability that two identifiers belong to the same record.

Two vectors are compared row by row; a single value can be compared with every
element of a vector. Other unequal lengths are rejected. Missing values return
`NA`; two empty strings score `1`, and an empty/non-empty pair scores `0`.
Spaces and punctuation count as characters. Keep identifiers as strings when
leading zeros or exact long numbers matter: numeric conversion uses R's
`as.character()` formatting and cannot recover digits already lost on import.
See `?Moose_similarscore` for details.

Convert common date and date-time inputs:

```r
Moose_todate(c("2024-01-05", "01/06/2024", "20240107"))
Moose_todate(c("01/02/2026", "13/02/2026", "03/02/2026"))
Moose_todate("13-Jul-26") # 2026-07-13
Moose_todate(c("09/01/26", "Sep 1, 26", "260901"))
Moose_todate("09/01/26", two_digit_year_cutoff = 20) # 1926-09-01
Moose_todate(c(20240105, 45296))

Moose_todatetime(c("2024-01-05 13:30:00", "2024/01/06 8:05"))
Moose_todatetime("09/01/26 13:30:00")
Moose_todatetime(c(202401051330, 1704450600))
```

By default, two-digit years follow the R convention: `00`-`68` become
2000-2068 and `69`-`99` become 1969-1999. Set `two_digit_year_cutoff` to a
whole number from 0 to 99 to change the boundary: years at or below the cutoff
use the 2000s, while larger years use the 1900s. Prefer four-digit years when
the century must be unambiguous. Month names such as `Sep` use the current R
`LC_TIME` locale.

For ambiguous numeric dates, MooseR examines other values in the same vector.
Values such as `13/02/2026` support day/month/year, while `02/13/2026`
supports month/day/year. The order with more evidence is used; `day_first` is
the fallback for a tie. Inputs already stored with a year from 0000 to 0099
are also normalized using the two-digit-year cutoff.

Flag date-times that are within a chosen interval:

```r
# The third argument is the threshold; the default unit is hours.
Moose_withintime("2026-10-14 09:00", "2026-10-14 12:00", 3)
# [1] 1

Moose_withintime("2026-10-14 09:00", "2026-10-14 12:01", 3)
# [1] 0

Moose_withintime("2026-10-14 09:00", "2026-10-14 09:30", 30, unit = "minute")
# [1] 1

Moose_withintime(NA, "2026-10-14 09:00", 3)
# [1] 0

visits <- data.frame(
  arrival = c("2026-10-14 09:00", "2026-10-14 09:00", NA),
  assessment = c("2026-10-14 11:00", "2026-10-14 13:00", "2026-10-14 10:00")
)
visits$within_3h <- Moose_withintime(
  visits$arrival, visits$assessment, 3, tz = "America/Edmonton"
)
# Flags: 1, 0, 0
```

`Moose_withintime(time1, time2, threshold)` compares the **absolute** elapsed
time difference with an **inclusive** threshold. Units are `"day"`, `"hour"`,
`"minute"`, and `"second"`; fractional thresholds are allowed. A day means
24 elapsed hours. Either order of the two times gives the same result.
Vectors are compared row by row, and a scalar can be compared with an entire
column. Missing values always return integer `0`, even when both are missing.

Existing date-times are used directly. For text or factor inputs, each column's
first **50 non-missing values** are used to infer day/month order, then every
row is parsed using MooseR's supported date-time formats. Use `sample_size = 30`
to inspect 30 values instead. Unambiguous sampled dates determine the preferred
order; ties or no evidence use `day_first = FALSE` (month/day/year), or
`day_first = TRUE` for day/month/year. A different supported format appearing
after the sample is still parsed. Unparseable non-missing values return `0`
with a warning identifying the input and count.

Text without an explicit offset defaults to `tz = "UTC"`; use
`tz = "America/Edmonton"` for Alberta local time. `Date` inputs mean midnight
in that zone. Existing `POSIXct`/`POSIXlt` instants and explicit UTC offsets
are respected. Numeric date inputs use the same conversion as
`Moose_todatetime()`; set `numeric_origin` when the origin is known. Input
columns are retained unchanged. See `?Moose_withintime` for full details.

Automatically convert date-like columns in a data set:

```r
raw_data <- data.frame(
  visit_date = c("2024-01-05", "2024/01/06"),
  created_at = c("2024-01-05 13:30", "2024-01-06 08:05"),
  note = c("First visit", "Follow-up")
)

boosted_data <- Moose_boost_data(raw_data)
str(boosted_data)
```

`Moose_boost_data()` also accepts `two_digit_year_cutoff` and passes it to
both date converters.

Save and restore an R object in RDS format:

```r
Moose_SRds(boosted_data, "boosted_data")
restored_data <- Moose_LRds("boosted_data")
```

Import every supported file in a directory at once:

```r
Moose_read_csv("C:/data/csv")
Moose_read_xlsx("C:/data/xlsx")
Moose_read_rds("C:/data/rds")
```

Files are sorted by name and assigned in the calling environment as
`imported_data_001`, `imported_data_002`, and so on. Each function reports the
mapping, for example:

```text
the_data.csv is imported as imported_data_001
```

Directory imports refuse to replace existing objects by default. Use a
different `prefix`, or set `overwrite = TRUE` intentionally. XLSX imports
require `install.packages("readxl")` and read the first worksheet by default.
The older single-file CSV call remains supported:

```r
one_data_set <- Moose_read_csv("C:/data", "the_data.csv")
```

Set up personal-name masking. On normal computers, `engine = "auto"` tries spaCy
and falls back to regex if Python cannot be initialized:

```r
Moose_setup_name_masking()
Moose_check_name_masking()
```

On locked-down work computers where Python cannot be changed, use the pure R
engine directly:

```r
Moose_setup_name_masking(engine = "regex")
Moose_check_name_masking()
```

In regex mode, `Moose_check_name_masking()` should show `Engine: regex`. Python,
spaCy, and the spaCy model are not used in that mode.

The regex engine ignores standalone all-uppercase phrases such as
`MEDICAL RECORDS` or `THE PATIENT`. It accepts all-uppercase names only after a
supported title, such as `RN SMITH`, or a workflow phrase, such as
`Reviewed by JOHN SMITH`.
Healthcare organization names ending in words such as `Hospital`, `Clinic`,
`Centre`, `Health`, or `Foundation` are not treated as personal names. For
example, `St Mary Hospital` and `Vancouver General Hospital` are preserved.
Clinical phrases containing words such as `Chest`, `Pain`, `Disease`, or
`Syndrome` are also preserved; for example, `Cardia Chest Pain` is not masked.
Treatment phrases such as `Normal Saline IV` are also preserved.
Clinical document labels such as `RN Report` are also preserved.
The built-in medical whitelist also preserves title-cased phrases such as
`Chief Complaint`, `Present Illness`, `Code Status`, `On Arrival`, `En Route`,
`Public Assist`, `Covid Screen`, `Year Old`, `Community Paramedic`,
`Orange Event`, `Red Event`, `Yellow Event`,
`Interfacility Transfer`, `Transport Truck`, `Transport Cause`, `Ground Level`, `Nursing Home`, `Altered Mental Status`,
`Nausea Vomiting`, `Nose Bleed`, `Dog Bite`, `Urinary Issues`, `Patient Demographics`,
`Behavioural Problems`, `Substance Abuse`, `Heart Transplant`, `Seizure Activity`,
`Opioid Overdose`, `Heat Exhaustion`, `Dispatched`, `General Malaise`,
`Supportive Living`, `Wellness Check`, `Refill Prescription`, `Return Trip`,
`Edmonton General`, `Safety Alerted`, `Not Feeling`, `Bus Stop`, and
`Language Barrier`, `Cognitive Impairment`, `Emerge Call`, `Contact Droplet`,
`Patient Name`,
`Non Small Cell Lung`, as well as `Situational Crisis`.
This whitelist intentionally takes precedence over the title-case name pattern;
audit data where a real person's name could contain one of these terms.
Common shorthand such as `Hx`, `PMHx`, `HPI`, `ROS`, `PE`, `Dx`, `Rx`, `Tx`,
`Sx`, `GCS`, `SpO2`, `MVC`, and `IFT` are also preserved. The list follows common
clinical-context forms illustrated by the AHS Connect Care
[Smart Naming guide](https://publicshare.albertahealthservices.ca/Main/assets/cmio/AHS_CC_TIP_Smart-Naming.pdf).
It is a name-filtering list, not an approved clinical abbreviation policy;
organizations should apply their own standardized and prohibited-abbreviation
rules.
Comma-separated names are also detected, including `Smith, John`,
`SMITH, JOHN`, `Smith, J.`, and `O'Neil, Anne-Marie`. Canadian geographic
forms such as `Edmonton, Alberta` and `Vancouver, British Columbia` are
preserved. Address or location labels followed by an Alberta municipality,
such as `Avenue, Calgary`, are also preserved.
Location phrases such as `Private Residence`, `West Side`, `Costco Store`, and
`Edmonton International Airport`,
and clinical states such as `Pt Syncopal` and `Heavily Intoxicated`, are also
preserved. `Pt` is treated as the patient abbreviation: it remains visible in
`Pt Smith`, while the name is masked as `Pt [NAME]`.
These exclusions are applied to both the regex and spaCy engines.
MooseR also preserves all 334 official Alberta municipality names, including
`Medicine Hat`, `Red Deer`, and `Rocky Mountain House`. The registry follows
the Government of Alberta 2024 Municipal Codes and excludes the administrative
`Special Areas Board`. The Alberta place name `Fort McMurray` and the common
spelling `Fort McMurry` are also preserved.
MooseR also excludes the 1,150 unique facility names in the Alberta Health
Services [Find Healthcare directory](https://www.albertahealthservices.ca/findhealth/search.aspx),
including hospitals, health centres, clinics, continuing-care sites, and other
official service locations. The complete facility name must occur in the text:
`Peter Lougheed Centre`, `Grand Manor`, and `Chartwell Griesbach` are preserved,
while a standalone personal name is still detected.
MooseR also excludes all 2,616 unique school names in the Alberta Education
[School Information Report](https://education.alberta.ca/alberta-education/school-authority-index/),
covering public, separate, Francophone, charter, independent, First Nations,
ECS private-operator, and provincial schools. Matching is case-insensitive, and
the complete school name must occur in the text. A person's name that is also
part of a school name is still detected when the full school name is absent.
MooseR also preserves 12,435 English and French brand and active-ingredient
names for marketed or approved human drugs from the Health Canada
[Drug Product Database](https://www.canada.ca/en/health-canada/services/drugs-health-products/drug-products/drug-product-database/what-data-extract-drug-product-database.html).
Matching is case-insensitive and ignores accents and punctuation. A partial
match is excluded only when the complete registered drug name occurs in the
text, which limits collisions with personal names.

Mask complete values, or mask a chosen number of characters from either side:

```r
ids <- c("1023056", "98765", NA)

Moose_mask(ids)
#> [1] "*******" "*****"   NA

Moose_mask(ids, side = "front", n = 3)
#> [1] "***3056" "***65"   NA

Moose_mask(ids, side = "back", n = 3)
#> [1] "1023***" "98***"   NA
```

`Moose_mask()` always returns a character vector. Partial masking is not
anonymization, and even complete masking retains value length, missingness,
and any vector `names()`.

Mask names in a character vector:

```r
comments <- c(
  "John Smith spoke with Sarah Johnson in Vancouver.",
  "The patient was transported to Vancouver.",
  "Reviewed by Michael Brown.",
  "",
  NA
)

Moose_mask_person_names(comments)
```

Force the pure R regex engine:

```r
Moose_mask_person_names(comments, engine = "regex")
```

Keep the original and masked text side by side:

```r
Moose_mask_person_names(comments, keep_original = TRUE)
```

Use row-aligned name columns as an additional source of known names. Matching
is case-insensitive and includes individual fields, `First Last`, and
`Last, First` forms:

```r
records <- data.frame(
  comments = c("ALICE SMITH called.", "Spoke to Tremblay, Jean-Paul."),
  first_name = c("Alice", "Jean-Paul"),
  last_name = c("Smith", "Tremblay")
)

records$comments_masked <- Moose_mask_person_names(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
records$name_flag <- Moose_name_flag(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
```

Each comment is compared only with the name values in the same data-frame row.
This keeps the operation practical for large data sets and avoids treating
every name in the data set as a match for every comment.

Use the `2` functions when names not represented by the same row's known-name
columns must remain unchanged. They do not run spaCy or general name detection:

```r
records$known_names_masked <- Moose_mask_person_names2(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
records$known_name_flag <- Moose_name_flag2(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
```

The default similar-name rule allows one spelling edit only for known names
with at least five letters. Use `max_distance = 0L` for exact matching only.

Create an audit table of detected names:

```r
Moose_detect_person_names(comments, explain = TRUE)
```

The default `sensitivity = "high_recall"` preserves the broad legacy behavior
and prioritizes avoiding missed names. To reduce false positives from
uncontextualized title-case phrases such as `Home Support`, use
`sensitivity = "balanced"`. The stricter `"high_precision"` mode disables
those broad title-case pairs while retaining titles, workflow phrases,
patient abbreviations, comma-separated names, known-name columns, and spaCy
`PERSON` entities:

```r
Moose_mask_person_names(
  comments,
  engine = "regex",
  sensitivity = "balanced"
)
```

Add a row-level flag for detected personal names:

```r
records <- data.frame(comments = comments)
flagged_records <- dplyr::mutate(
  records,
  name_flag = Moose_name_flag(comments)
)
flagged_records
```

For large data sets, remove grouping first so the complete column is processed
in one call:

```r
flagged_records <- records |>
  dplyr::ungroup() |>
  dplyr::mutate(
    name_flag = Moose_name_flag(comments, batch_size = 2000L)
  )
```

Use supplementary regex rules after spaCy masking:

```r
masked <- Moose_mask_person_names(comments)
Moose_apply_name_masking_rules(masked)
```

For real medical or privacy-sensitive data, keep the audit table and
review a sample of the output. Named-entity recognition is helpful, but it is
not a guarantee that every personal name is found.

### License

MIT license. Copyright (c) 2026 MooseWeb3.

---

<a id="francais"></a>

### Routing on the road network of the time

`Moose_nearest_hospitals_history()` and `Moose_travel_history()` work like
`Moose_nearest_hospitals()` (OSRM engine) and `Moose_travel()`, but route each
row on the road network as it was in the week of the row's date. They need a
MooseR historical routing server, which holds one OSRM road network per week
built from OpenStreetMap as of that Monday. Put the server address and your
login in a private `.Renviron` file:

```
MOOSER_HISTORY_SERVER=<address of the history server>
MOOSER_ROUTING_USER=<username>
MOOSER_ROUTING_PASSWORD='<password>'
```

```r
hospitals <- Moose_nearest_hospitals_history(
  events, date = "event_date", longitude = "lon", latitude = "lat"
)
trips <- Moose_travel_history(
  events, date = "event_date",
  start_latitude = "dispatch_lat", start_longitude = "dispatch_lon",
  end_latitude = "lat", end_longitude = "lon"
)
```

The added `road_network_date` column records the version used for each row.
Rows dated outside the server's versions get `NA`. Travel times are OSRM
estimates without traffic, and the candidate hospitals are today's list unless
you supply `hospitals`.

## Français

MooseR est un petit package utilitaire R destiné aux tâches courantes de
nettoyage des données et de création de tableaux récapitulatifs. Il comprend
des fonctions pour nettoyer les noms de colonnes, détecter les doublons,
vérifier l'unicité, supprimer les guillemets, produire des résumés sur une
seule ligne pour les variables catégorielles et continues, comparer
l'équilibre des covariables, générer des identifiants SID stables et
désidentifiés, et convertir les dates.

Les principales fonctions de nettoyage des données sont volontairement
légères. Le processus de masquage des noms de personnes peut utiliser
`reticulate` et spaCy lorsque Python est disponible. Il comprend également une
solution de rechange entièrement en R utilisant des expressions régulières
pour les ordinateurs de travail verrouillés où Python ne peut pas être
modifié. MooseR nécessite R 4.1.0 ou une version ultérieure. Il est testé
avec R 4.6.1 (`R CMD check --as-cran` réussit sans erreur, avertissement ni
note) et n'utilise que des fonctions et arguments de R de base qui existent
déjà dans R 4.3.0.

### Installation

Installez la version de développement depuis GitHub :

```r
install.packages("remotes")
remotes::install_github("MooseWEB3/MooseR", upgrade = "never")
```

Chargez le package :

```r
library(MooseR)
```

Pour réinstaller la dernière version GitHub par-dessus une copie locale
existante :

```r
remotes::install_github("MooseWEB3/MooseR", force = TRUE, upgrade = "never")
```

### Chargement des packages au démarrage

Chargez l'ensemble de packages MooseR par défaut dans la session R actuelle :

```r
Moose_load_mooser_packages()
```

Pour afficher la liste par défaut :

```r
Moose_default_mooser_packages()
```

Pour que R ou RStudio charge automatiquement ces packages à chaque démarrage,
exécutez cette commande une seule fois :

```r
Moose_enable_mooser_startup_packages()
```

Cette commande ajoute un bloc géré par MooseR dans `~/.Rprofile`. Redémarrez R
ou RStudio après l'activation. Pour désactiver ultérieurement le chargement
automatique :

```r
Moose_disable_mooser_startup_packages()
```

### Fonctions

MooseR conserve les noms de fonctions d'origine pour assurer la
rétrocompatibilité. Le nouveau code devrait utiliser les noms commençant par
`Moose_`. Les anciens noms restent disponibles afin de ne pas interrompre les
scripts existants.

| Fonction recommandée | Ancien nom compatible | Rôle |
| --- | --- | --- |
| `Moose_fix_colname()` | `BD_fix_colname()` | Nettoyer les noms de colonnes en remplaçant les espaces et en supprimant certains caractères spéciaux. |
| `Moose_get_duplicates()` | `BD_get_duplicates()` | Trouver les lignes en double à partir d'une ou de plusieurs colonnes clés. |
| `Moose_check_unique()` | `BD_check_unique()` | Vérifier si une colonne contient des valeurs uniques. |
| `Moose_count_unique_categories()` | `BD_count_unique_categories()` | Compter les catégories uniques d'une variable. |
| `Moose_quote_rm()` | `BD_quote_rm()` | Supprimer les guillemets courants des colonnes de type caractère ou facteur. |
| `Moose_1_cat()` | `BD_1_cat()` | Créer un tableau d'effectifs et de pourcentages sur une seule ligne pour une variable catégorielle. |
| `Moose_1_cont()` | `BD_1_cont()` | Créer un tableau récapitulatif sur une seule ligne pour une variable continue. |
| `Moose_compare_balance()` | `BD_compare_balance()` | Comparer l'équilibre des covariables entre deux jeux de données. |
| `Moose_SID_creator()` | `BD_SID_creator()` | Créer un SID stable et désidentifié à partir du nom, de la date de naissance et du genre. |
| `Moose_today()` | `BD_today()` | Retourner la date du jour avec des traits de soulignement et dans un format compact. |
| `Moose_read_csv()` | - | Importer un fichier CSV ou tous les fichiers CSV d'un dossier. |
| `Moose_read_xlsx()` | - | Importer un classeur XLSX ou tous les fichiers XLSX d'un dossier. |
| `Moose_read_rds()` | - | Importer un objet RDS ou tous les fichiers RDS d'un dossier. |
| `Moose_SRds()` | - | Enregistrer un objet R dans un fichier RDS. |
| `Moose_LRds()` | - | Restaurer un objet R à partir d'un fichier RDS. |
| `Moose_setup_name_masking()` | `setup_name_masking()` | Préparer le moteur spaCy lorsqu'il est disponible, ou la solution de rechange en expressions régulières R. |
| `Moose_check_name_masking()` | `check_name_masking()` | Afficher l'état actuel de la configuration Python, spaCy et du modèle. |
| `Moose_mask()` | - | Masquer des valeurs entières ou un nombre choisi de caractères depuis le début ou la fin. |
| `Moose_mask_person_names()` | `mask_person_names()` | Remplacer les noms de personnes détectés dans un texte par une chaîne de remplacement. |
| `Moose_detect_person_names()` | `detect_person_names()` | Retourner un tableau d'audit des noms détectés et de leur position dans le texte. |
| `Moose_name_flag()` | - | Retourner un vecteur 1/0 précisant si chaque texte contient un nom de personne détecté. |
| `Moose_mask_person_names2()` | - | Masquer uniquement les noms exacts ou similaires provenant de colonnes de noms alignées par ligne. |
| `Moose_name_flag2()` | - | Signaler uniquement les noms exacts ou similaires provenant de colonnes de noms alignées par ligne. |
| `Moose_apply_name_masking_rules()` | `apply_name_masking_rules()` | Appliquer des règles supplémentaires de masquage des noms avec des expressions régulières. |
| `Moose_todate()` | - | Convertir les formats de date courants en valeurs R `Date`. |
| `Moose_todatetime()` | - | Convertir les formats courants de date et heure en valeurs R `POSIXct`. |
| `Moose_second2format()` | - | Formater une durée en secondes en `HH:MM:SS`, avec des heures cumulées. |
| `Moose_similarscore()` | - | Comparer des chaînes ou des nombres avec un score de similarité de 0 à 1, en tenant compte des fautes de frappe. |
| `Moose_withintime()` | - | Renvoyer 1/0 selon que deux dates-heures sont dans l'intervalle choisi ; les valeurs manquantes donnent 0. |
| `Moose_boost_data()` | - | Détecter et convertir les colonnes qui ressemblent à des dates dans un jeu de données. |
| `Moose_load_packages()` | `load_packages()` | Installer les packages manquants et charger une liste de packages. |
| `Moose_load_mooser_packages()` | `load_mooser_packages()` | Charger l'ensemble de packages MooseR par défaut. |
| `Moose_enable_mooser_startup_packages()` | `enable_mooser_startup_packages()` | Activer le chargement automatique des packages au démarrage de R. |
| `Moose_disable_mooser_startup_packages()` | `disable_mooser_startup_packages()` | Désactiver le chargement automatique des packages au démarrage de R. |

### Exemples

Nettoyer les noms de colonnes :

```r
df <- data.frame("Col (1)" = 1:3, "Name's-Age" = c(20, 25, 30))
Moose_fix_colname(df)
```

Résumer une variable catégorielle :

```r
df <- data.frame(group = c("A", "B", "A", NA, "C", "B", "B"))
Moose_1_cat(df, "group", display_name = "Group")
```

Résumer une variable continue :

```r
df <- data.frame(age = c(21, 34, 45, 52, NA, 63))
Moose_1_cont(df, "age", display_name = "Age")
```

Trouver les lignes en double à partir de colonnes clés :

```r
Moose_get_duplicates(mtcars, cyl, gear, .keep_all = FALSE)
```

Vérifier l'unicité :

```r
Moose_check_unique(iris, Species)
Moose_check_unique(iris, "Species", na.rm = TRUE)
```

Créer des SID stables et désidentifiés :

```r
Moose_SID_creator(
  first_name = c("Ann", "Marie"),
  last_name = c("Martin", "Dubois"),
  DOB_ready = c("1990-07-03", "2000/01/02"),
  gender = c("F", "M")
)
```

Comparer l'équilibre entre deux jeux de données :

```r
set.seed(1)
a <- data.frame(x = rnorm(100), g = sample(c("M", "F"), 100, TRUE))
b <- data.frame(x = rnorm(120, 0.2, 1.1), g = sample(c("M", "F"), 120, TRUE))

Moose_compare_balance(a, b, vars = c("x", "g"), include_smd = TRUE)
```

Obtenir la date du jour :

```r
Moose_today()
```

Convertir les formats courants de date et de date et heure :

```r
Moose_todate(c("2024-01-05", "01/06/2024", "20240107"))
Moose_todate(c("01/02/2026", "13/02/2026", "03/02/2026"))
Moose_todate("13-Jul-26") # 2026-07-13
Moose_todate(c("09/01/26", "Sep 1, 26", "260901"))
Moose_todate("09/01/26", two_digit_year_cutoff = 20) # 1926-09-01
Moose_todate(c(20240105, 45296))

Moose_todatetime(c("2024-01-05 13:30:00", "2024/01/06 8:05"))
Moose_todatetime("09/01/26 13:30:00")
Moose_todatetime(c(202401051330, 1704450600))
```

Par défaut, les années sur deux chiffres suivent la convention de R :
`00`-`68` correspondent à 2000-2068 et `69`-`99` à 1969-1999. Définissez
`two_digit_year_cutoff` sur un entier de 0 à 99 pour modifier cette limite :
les années inférieures ou égales à la limite utilisent les années 2000, et les
autres les années 1900. Préférez les années sur quatre chiffres lorsque le
siècle doit être sans ambiguïté. Les noms de mois comme `Sep` utilisent les
paramètres régionaux `LC_TIME` actuels de R.

Pour les dates numériques ambiguës, MooseR examine les autres valeurs du même
vecteur. `13/02/2026` appuie l'ordre jour/mois/année, tandis que `02/13/2026`
appuie mois/jour/année. L'ordre ayant le plus d'éléments probants est utilisé;
`day_first` sert en cas d'égalité. Les entrées déjà stockées avec une année de
0000 à 0099 sont aussi normalisées selon la limite des années à deux chiffres.

Convertir automatiquement les colonnes qui ressemblent à des dates :

```r
raw_data <- data.frame(
  visit_date = c("2024-01-05", "2024/01/06"),
  created_at = c("2024-01-05 13:30", "2024-01-06 08:05"),
  note = c("First visit", "Follow-up")
)

boosted_data <- Moose_boost_data(raw_data)
str(boosted_data)
```

`Moose_boost_data()` accepte également `two_digit_year_cutoff` et le transmet
aux deux fonctions de conversion de dates.

Enregistrer et restaurer un objet R au format RDS :

```r
Moose_SRds(boosted_data, "boosted_data")
restored_data <- Moose_LRds("boosted_data")
```

Importer en une seule fois tous les fichiers pris en charge dans un dossier :

```r
Moose_read_csv("C:/data/csv")
Moose_read_xlsx("C:/data/xlsx")
Moose_read_rds("C:/data/rds")
```

Les fichiers sont triés par nom et créés dans l'environnement appelant sous
les noms `imported_data_001`, `imported_data_002`, etc. Chaque fonction affiche
la correspondance, par exemple :

```text
the_data.csv is imported as imported_data_001
```

Par défaut, l'importation d'un dossier refuse d'écraser les objets existants.
Utilisez un autre `prefix` ou définissez volontairement `overwrite = TRUE`.
L'importation XLSX nécessite `install.packages("readxl")` et lit par défaut la
première feuille. L'ancien appel CSV pour un seul fichier reste pris en charge :

```r
one_data_set <- Moose_read_csv("C:/data", "the_data.csv")
```

Préparer le masquage des noms de personnes. Sur un ordinateur standard,
`engine = "auto"` essaie spaCy et utilise les expressions régulières si Python
ne peut pas être initialisé :

```r
Moose_setup_name_masking()
Moose_check_name_masking()
```

Sur un ordinateur de travail verrouillé où Python ne peut pas être modifié,
utilisez directement le moteur entièrement en R :

```r
Moose_setup_name_masking(engine = "regex")
Moose_check_name_masking()
```

En mode regex, `Moose_check_name_masking()` devrait afficher `Engine: regex`.
Python, spaCy et le modèle spaCy ne sont pas utilisés dans ce mode.

Le moteur regex ignore les expressions autonomes entièrement en majuscules,
comme `MEDICAL RECORDS` ou `THE PATIENT`. Il accepte les noms entièrement en
majuscules uniquement après un titre reconnu, comme `RN SMITH`, ou une phrase
de travail, comme `Reviewed by JOHN SMITH`.
Les noms d'organismes de santé se terminant par des mots comme `Hospital`,
`Clinic`, `Centre`, `Health` ou `Foundation` ne sont pas considérés comme des
noms de personnes. Par exemple, `St Mary Hospital` et
`Vancouver General Hospital` sont conservés.
Les expressions cliniques contenant des mots comme `Chest`, `Pain`, `Disease`
ou `Syndrome` sont également conservées ; par exemple, `Cardia Chest Pain`
n'est pas masqué.
Les expressions de traitement comme `Normal Saline IV` sont aussi conservées.
Les libellés de documents cliniques comme `RN Report` sont aussi conservés.
La liste blanche médicale intégrée conserve aussi les expressions avec
majuscules initiales comme `Chief Complaint`, `Present Illness`, `Code Status`, `En Route`,
`Public Assist`, `Covid Screen`, `Year Old`, `Community Paramedic`,
`Orange Event`, `Red Event`, `Yellow Event`,
`On Arrival`, `Interfacility Transfer`, `Transport Truck`, `Transport Cause`, `Ground Level`, `Nursing Home`,
`Altered Mental Status`,
`Nausea Vomiting`, `Nose Bleed`, `Dog Bite`, `Urinary Issues`, `Patient Demographics`,
`Behavioural Problems`, `Substance Abuse`, `Heart Transplant`, `Seizure Activity` et
`Opioid Overdose`, ainsi que `Heat Exhaustion`, `Dispatched`, `General Malaise`,
`Supportive Living`, `Wellness Check`, `Refill Prescription`, `Return Trip` et
`Edmonton General`, ainsi que `Safety Alerted`, `Not Feeling`, `Bus Stop` et
`Language Barrier`, `Cognitive Impairment`, `Emerge Call`, `Contact Droplet`,
`Patient Name`,
`Non Small Cell Lung`, ainsi que `Situational Crisis`.
Cette liste blanche a volontairement priorité sur le modèle de nom avec
majuscules initiales ; vérifiez les données lorsqu'un vrai nom de personne peut
contenir l'un de ces termes.
Les abréviations courantes comme `Hx`, `PMHx`, `HPI`, `ROS`, `PE`, `Dx`, `Rx`,
`Tx`, `Sx`, `GCS`, `SpO2`, `MVC` et `IFT` sont aussi conservées. La liste suit les
formes de contexte clinique illustrées dans le
[guide Smart Naming](https://publicshare.albertahealthservices.ca/Main/assets/cmio/AHS_CC_TIP_Smart-Naming.pdf)
de Connect Care d'AHS. Il s'agit d'une liste de filtrage des noms, et non d'une
politique d'abréviations cliniques approuvées ; chaque organisation doit
appliquer ses propres règles normalisées et interdites.
Les noms séparés par une virgule sont également détectés, notamment
`Smith, John`, `SMITH, JOHN`, `Smith, J.` et `O'Neil, Anne-Marie`. Les formes
géographiques canadiennes comme `Edmonton, Alberta` et
`Vancouver, British Columbia` sont conservées. Les libellés d'adresse ou de
lieu suivis d'une municipalité albertaine, comme `Avenue, Calgary`, sont aussi
conservés.
Les expressions de lieu comme `Private Residence`, `West Side`, `Costco Store`
et `Edmonton International Airport`, ainsi que les états cliniques comme `Pt Syncopal` et
`Heavily Intoxicated`, sont également conservés. `Pt` est traité comme
l'abréviation de patient : dans `Pt Smith`, seul le nom est masqué (`Pt [NAME]`).
Ces exclusions s'appliquent aux moteurs regex et spaCy.
MooseR conserve également les 334 noms officiels des municipalités de
l'Alberta, notamment `Medicine Hat`, `Red Deer` et `Rocky Mountain House`. Le
registre suit les codes municipaux 2024 du gouvernement de l'Alberta et exclut
l'organisme administratif `Special Areas Board`. Le nom de lieu albertain
`Fort McMurray` et l'orthographe courante `Fort McMurry` sont également
conservés.
MooseR exclut aussi les 1 150 noms uniques du répertoire
[Find Healthcare](https://www.albertahealthservices.ca/findhealth/search.aspx)
d'Alberta Health Services, notamment les hôpitaux, centres de santé, cliniques,
établissements de soins continus et autres lieux de service officiels. Le nom
complet de l'établissement doit figurer dans le texte : `Peter Lougheed Centre`,
`Grand Manor` et `Chartwell Griesbach` sont conservés, tandis qu'un nom de
personne isolé reste détecté.
MooseR exclut également les 2 616 noms uniques d'écoles du
[School Information Report](https://education.alberta.ca/alberta-education/school-authority-index/)
de l'Alberta Education, couvrant les écoles publiques, séparées, francophones,
à charte, indépendantes, des Premières Nations, les opérateurs privés de
services à la petite enfance et les écoles provinciales. La comparaison ne
tient pas compte de la casse et le nom complet de l'école doit figurer dans le
texte. Un nom de personne qui fait partie d'un nom d'école reste détecté lorsque
le nom complet de l'école est absent.
MooseR conserve aussi 12 435 noms anglais et français de marques et
d'ingrédients actifs de médicaments humains commercialisés ou approuvés,
provenant de la
[Base de données sur les produits pharmaceutiques](https://www.canada.ca/fr/sante-canada/services/medicaments-produits-sante/medicaments/base-donnees-produits-pharmaceutiques/extrait-donnees-base-donnees-produits-pharmaceutiques.html)
de Santé Canada. La comparaison ne tient pas compte de la casse, des accents
ni de la ponctuation. Une correspondance partielle n'est exclue que lorsque le
nom complet du médicament enregistré figure dans le texte, afin de limiter les
conflits avec les noms de personnes.

Masquer les noms dans un vecteur de caractères :

```r
comments <- c(
  "John Smith spoke with Sarah Johnson in Vancouver.",
  "The patient was transported to Vancouver.",
  "Reviewed by Michael Brown.",
  "",
  NA
)

Moose_mask_person_names(comments)
```

Forcer l'utilisation du moteur entièrement en R :

```r
Moose_mask_person_names(comments, engine = "regex")
```

Conserver le texte original et le texte masqué côte à côte :

```r
Moose_mask_person_names(comments, keep_original = TRUE)
```

Utiliser des colonnes de noms alignées par ligne comme source supplémentaire
de noms connus. La correspondance ne tient pas compte de la casse et reconnaît
les champs individuels ainsi que les formes `Prénom Nom` et `Nom, Prénom` :

```r
records <- data.frame(
  comments = c("ALICE SMITH called.", "Spoke to Tremblay, Jean-Paul."),
  first_name = c("Alice", "Jean-Paul"),
  last_name = c("Smith", "Tremblay")
)

records$comments_masked <- Moose_mask_person_names(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
records$name_flag <- Moose_name_flag(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
```

Chaque commentaire est comparé uniquement aux noms figurant dans la même
ligne. Cette approche convient aux grands jeux de données et évite de comparer
chaque commentaire à tous les noms du jeu de données.

Utilisez les fonctions se terminant par `2` lorsque les noms absents des
colonnes connues de la même ligne doivent rester inchangés. Elles n'utilisent
ni spaCy ni la détection générale des noms :

```r
records$known_names_masked <- Moose_mask_person_names2(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
records$known_name_flag <- Moose_name_flag2(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
```

Par défaut, une seule modification orthographique est permise uniquement pour
les noms connus comportant au moins cinq lettres. Utilisez
`max_distance = 0L` pour une correspondance exacte uniquement.

Créer un tableau d'audit des noms détectés :

```r
Moose_detect_person_names(comments)
```

Ajouter un indicateur par ligne pour les noms de personnes détectés :

```r
records <- data.frame(comments = comments)
flagged_records <- dplyr::mutate(
  records,
  name_flag = Moose_name_flag(comments)
)
flagged_records
```

Pour les grands jeux de données, supprimez d'abord les regroupements afin que
la colonne complète soit traitée en un seul appel :

```r
flagged_records <- records |>
  dplyr::ungroup() |>
  dplyr::mutate(
    name_flag = Moose_name_flag(comments, batch_size = 2000L)
  )
```

Appliquer des règles supplémentaires après le masquage spaCy :

```r
masked <- Moose_mask_person_names(comments)
Moose_apply_name_masking_rules(masked)
```

Pour les données médicales réelles ou les données sensibles sur le plan de la
confidentialité, conservez le tableau d'audit et examinez un échantillon du
résultat. La reconnaissance des entités nommées est utile, mais elle ne
garantit pas que tous les noms de personnes seront détectés.

### Licence

Licence MIT. Copyright (c) 2026 MooseWeb3.

---

<a id="portugues"></a>

## Português

MooseR é um pequeno pacote utilitário de R para tarefas comuns de limpeza de
dados e criação de tabelas de resumo. Inclui funções para limpar nomes de
colunas, detetar duplicados, verificar a unicidade, remover aspas, produzir
resumos numa única linha para variáveis categóricas e contínuas, comparar o
equilíbrio das covariáveis, gerar identificadores SID estáveis e
desidentificados, e converter datas.

As principais funções de limpeza de dados são intencionalmente leves. O
processo de mascaramento de nomes de pessoas pode utilizar `reticulate` e spaCy
quando Python está disponível. Também inclui uma alternativa integralmente em
R, baseada em expressões regulares, para computadores de trabalho bloqueados
onde Python não pode ser alterado. MooseR requer R 4.1.0 ou uma versão
posterior. É testado com R 4.6.1 (`R CMD check --as-cran` passa sem erros,
avisos ou notas) e utiliza apenas funções e argumentos do R base que já
existem no R 4.3.0.

### Instalação

Instale a versão de desenvolvimento a partir do GitHub:

```r
install.packages("remotes")
remotes::install_github("MooseWEB3/MooseR", upgrade = "never")
```

Carregue o pacote:

```r
library(MooseR)
```

Para reinstalar a versão mais recente do GitHub sobre uma cópia local
existente:

```r
remotes::install_github("MooseWEB3/MooseR", force = TRUE, upgrade = "never")
```

### Carregamento de pacotes no arranque

Carregue o conjunto predefinido de pacotes do fluxo de trabalho MooseR na
sessão R atual:

```r
Moose_load_mooser_packages()
```

Para ver a lista predefinida:

```r
Moose_default_mooser_packages()
```

Para que R ou RStudio carregue automaticamente estes pacotes sempre que
iniciar, execute este comando uma única vez:

```r
Moose_enable_mooser_startup_packages()
```

Este comando adiciona um bloco gerido pelo MooseR ao ficheiro `~/.Rprofile`.
Reinicie R ou RStudio após a ativação. Para desativar posteriormente o
carregamento automático:

```r
Moose_disable_mooser_startup_packages()
```

### Funções

MooseR mantém os nomes originais das funções para garantir a
retrocompatibilidade. O código novo deve utilizar os nomes com o prefixo
`Moose_`. Os nomes antigos continuam disponíveis para não interromper scripts
existentes.

| Função recomendada | Nome antigo compatível | Finalidade |
| --- | --- | --- |
| `Moose_fix_colname()` | `BD_fix_colname()` | Limpar nomes de colunas, substituindo espaços e removendo determinados caracteres especiais. |
| `Moose_get_duplicates()` | `BD_get_duplicates()` | Encontrar linhas duplicadas através de uma ou mais colunas-chave. |
| `Moose_check_unique()` | `BD_check_unique()` | Verificar se uma coluna contém valores únicos. |
| `Moose_count_unique_categories()` | `BD_count_unique_categories()` | Contar as categorias únicas de uma variável. |
| `Moose_quote_rm()` | `BD_quote_rm()` | Remover caracteres comuns de aspas das colunas de texto e fator. |
| `Moose_1_cat()` | `BD_1_cat()` | Criar uma tabela de contagens e percentagens numa única linha para uma variável categórica. |
| `Moose_1_cont()` | `BD_1_cont()` | Criar uma tabela de resumo numa única linha para uma variável contínua. |
| `Moose_compare_balance()` | `BD_compare_balance()` | Comparar o equilíbrio das covariáveis entre dois conjuntos de dados. |
| `Moose_SID_creator()` | `BD_SID_creator()` | Criar um SID estável e desidentificado a partir do nome, data de nascimento e género. |
| `Moose_today()` | `BD_today()` | Devolver a data atual nos formatos com sublinhados e compacto. |
| `Moose_read_csv()` | - | Importar um ficheiro CSV ou todos os ficheiros CSV de uma pasta. |
| `Moose_read_xlsx()` | - | Importar um livro XLSX ou todos os ficheiros XLSX de uma pasta. |
| `Moose_read_rds()` | - | Importar um objeto RDS ou todos os ficheiros RDS de uma pasta. |
| `Moose_SRds()` | - | Guardar um objeto R num ficheiro RDS. |
| `Moose_LRds()` | - | Restaurar um objeto R a partir de um ficheiro RDS. |
| `Moose_setup_name_masking()` | `setup_name_masking()` | Preparar o motor spaCy quando disponível, ou a alternativa em R baseada em expressões regulares. |
| `Moose_check_name_masking()` | `check_name_masking()` | Apresentar o estado atual da configuração de Python, spaCy e do modelo. |
| `Moose_mask()` | - | Mascarar valores completos ou um número escolhido de caracteres a partir do início ou do fim. |
| `Moose_mask_person_names()` | `mask_person_names()` | Substituir os nomes de pessoas detetados num texto por uma cadeia de substituição. |
| `Moose_detect_person_names()` | `detect_person_names()` | Devolver uma tabela de auditoria dos nomes detetados e das respetivas posições no texto. |
| `Moose_name_flag()` | - | Devolver um vetor 1/0 que mostra se cada texto contém um nome de pessoa detetado. |
| `Moose_mask_person_names2()` | - | Mascarar apenas nomes exatos ou semelhantes provenientes de colunas de nomes alinhadas por linha. |
| `Moose_name_flag2()` | - | Sinalizar apenas nomes exatos ou semelhantes provenientes de colunas de nomes alinhadas por linha. |
| `Moose_apply_name_masking_rules()` | `apply_name_masking_rules()` | Aplicar regras adicionais de mascaramento de nomes com expressões regulares. |
| `Moose_todate()` | - | Converter formatos comuns de data em valores R `Date`. |
| `Moose_todatetime()` | - | Converter formatos comuns de data e hora em valores R `POSIXct`. |
| `Moose_second2format()` | - | Formatar segundos como `HH:MM:SS`, com horas acumuladas. |
| `Moose_similarscore()` | - | Comparar cadeias ou números com uma pontuação de semelhança de 0 a 1, considerando erros de digitação. |
| `Moose_withintime()` | - | Devolver 1/0 conforme duas datas-horas estejam no intervalo escolhido; valores em falta devolvem 0. |
| `Moose_boost_data()` | - | Detetar e converter colunas semelhantes a datas num conjunto de dados. |
| `Moose_load_packages()` | `load_packages()` | Instalar os pacotes em falta e carregar uma lista de pacotes. |
| `Moose_load_mooser_packages()` | `load_mooser_packages()` | Carregar o conjunto predefinido de pacotes MooseR. |
| `Moose_enable_mooser_startup_packages()` | `enable_mooser_startup_packages()` | Ativar o carregamento automático de pacotes no arranque do R. |
| `Moose_disable_mooser_startup_packages()` | `disable_mooser_startup_packages()` | Desativar o carregamento automático de pacotes no arranque do R. |

### Exemplos

Limpar nomes de colunas:

```r
df <- data.frame("Col (1)" = 1:3, "Name's-Age" = c(20, 25, 30))
Moose_fix_colname(df)
```

Resumir uma variável categórica:

```r
df <- data.frame(group = c("A", "B", "A", NA, "C", "B", "B"))
Moose_1_cat(df, "group", display_name = "Group")
```

Resumir uma variável contínua:

```r
df <- data.frame(age = c(21, 34, 45, 52, NA, 63))
Moose_1_cont(df, "age", display_name = "Age")
```

Encontrar linhas duplicadas através de colunas-chave:

```r
Moose_get_duplicates(mtcars, cyl, gear, .keep_all = FALSE)
```

Verificar a unicidade:

```r
Moose_check_unique(iris, Species)
Moose_check_unique(iris, "Species", na.rm = TRUE)
```

Criar SID estáveis e desidentificados:

```r
Moose_SID_creator(
  first_name = c("Ann", "Marie"),
  last_name = c("Martin", "Dubois"),
  DOB_ready = c("1990-07-03", "2000/01/02"),
  gender = c("F", "M")
)
```

Comparar o equilíbrio entre dois conjuntos de dados:

```r
set.seed(1)
a <- data.frame(x = rnorm(100), g = sample(c("M", "F"), 100, TRUE))
b <- data.frame(x = rnorm(120, 0.2, 1.1), g = sample(c("M", "F"), 120, TRUE))

Moose_compare_balance(a, b, vars = c("x", "g"), include_smd = TRUE)
```

Obter a data atual:

```r
Moose_today()
```

Converter formatos comuns de data e de data e hora:

```r
Moose_todate(c("2024-01-05", "01/06/2024", "20240107"))
Moose_todate(c("01/02/2026", "13/02/2026", "03/02/2026"))
Moose_todate("13-Jul-26") # 2026-07-13
Moose_todate(c("09/01/26", "Sep 1, 26", "260901"))
Moose_todate("09/01/26", two_digit_year_cutoff = 20) # 1926-09-01
Moose_todate(c(20240105, 45296))

Moose_todatetime(c("2024-01-05 13:30:00", "2024/01/06 8:05"))
Moose_todatetime("09/01/26 13:30:00")
Moose_todatetime(c(202401051330, 1704450600))
```

Por predefinição, os anos com dois dígitos seguem a convenção do R: `00`-`68`
correspondem a 2000-2068 e `69`-`99` a 1969-1999. Defina
`two_digit_year_cutoff` como um número inteiro de 0 a 99 para alterar o limite:
os anos iguais ou inferiores ao limite usam os anos 2000, e os restantes usam
os anos 1900. Prefira anos com quatro dígitos quando o século tiver de ser
inequívoco. Os nomes de meses, como `Sep`, usam a configuração regional
`LC_TIME` atual do R.

Para datas numéricas ambíguas, o MooseR examina os outros valores do mesmo
vetor. `13/02/2026` apoia dia/mês/ano, enquanto `02/13/2026` apoia
mês/dia/ano. É usada a ordem com mais evidência; `day_first` é o critério de
desempate. Entradas já armazenadas com um ano entre 0000 e 0099 também são
normalizadas usando o limite de anos com dois dígitos.

Converter automaticamente colunas semelhantes a datas:

```r
raw_data <- data.frame(
  visit_date = c("2024-01-05", "2024/01/06"),
  created_at = c("2024-01-05 13:30", "2024-01-06 08:05"),
  note = c("First visit", "Follow-up")
)

boosted_data <- Moose_boost_data(raw_data)
str(boosted_data)
```

`Moose_boost_data()` também aceita `two_digit_year_cutoff` e transmite-o às
duas funções de conversão de datas.

Guardar e restaurar um objeto R no formato RDS:

```r
Moose_SRds(boosted_data, "boosted_data")
restored_data <- Moose_LRds("boosted_data")
```

Importar de uma só vez todos os ficheiros suportados numa pasta:

```r
Moose_read_csv("C:/data/csv")
Moose_read_xlsx("C:/data/xlsx")
Moose_read_rds("C:/data/rds")
```

Os ficheiros são ordenados por nome e criados no ambiente chamador como
`imported_data_001`, `imported_data_002` e assim por diante. Cada função mostra
a correspondência, por exemplo:

```text
the_data.csv is imported as imported_data_001
```

Por predefinição, a importação de uma pasta recusa substituir objetos
existentes. Utilize outro `prefix` ou defina intencionalmente
`overwrite = TRUE`. A importação XLSX requer `install.packages("readxl")` e lê
a primeira folha por predefinição. A chamada CSV antiga para um único ficheiro
continua disponível:

```r
one_data_set <- Moose_read_csv("C:/data", "the_data.csv")
```

Preparar o mascaramento de nomes de pessoas. Num computador normal,
`engine = "auto"` tenta utilizar spaCy e recorre às expressões regulares se
Python não puder ser inicializado:

```r
Moose_setup_name_masking()
Moose_check_name_masking()
```

Num computador de trabalho bloqueado onde Python não pode ser alterado, utilize
diretamente o motor integralmente em R:

```r
Moose_setup_name_masking(engine = "regex")
Moose_check_name_masking()
```

No modo regex, `Moose_check_name_masking()` deve apresentar `Engine: regex`.
Python, spaCy e o modelo spaCy não são utilizados neste modo.

O motor regex ignora expressões isoladas totalmente em maiúsculas, como
`MEDICAL RECORDS` ou `THE PATIENT`. Aceita nomes totalmente em maiúsculas
apenas depois de um título reconhecido, como `RN SMITH`, ou de uma expressão de
trabalho, como `Reviewed by JOHN SMITH`.
Os nomes de organizações de saúde terminados em palavras como `Hospital`,
`Clinic`, `Centre`, `Health` ou `Foundation` não são tratados como nomes de
pessoas. Por exemplo, `St Mary Hospital` e `Vancouver General Hospital` são
preservados.
As expressões clínicas que contêm palavras como `Chest`, `Pain`, `Disease` ou
`Syndrome` também são preservadas; por exemplo, `Cardia Chest Pain` não é
mascarado.
As expressões de tratamento como `Normal Saline IV` também são preservadas.
Os rótulos de documentos clínicos como `RN Report` também são preservados.
A lista médica integrada também preserva expressões iniciadas por maiúsculas,
como `Chief Complaint`, `Present Illness`, `Code Status`, `On Arrival`, `En Route`,
`Public Assist`, `Covid Screen`, `Year Old`, `Community Paramedic`,
`Orange Event`, `Red Event`, `Yellow Event`,
`Interfacility Transfer`, `Transport Truck`, `Transport Cause`, `Ground Level`, `Nursing Home`, `Altered Mental Status`,
`Nausea Vomiting`, `Nose Bleed`, `Dog Bite`, `Urinary Issues`, `Patient Demographics`,
`Behavioural Problems`, `Substance Abuse`,
`Heart Transplant`, `Seizure Activity`, `Opioid Overdose`, `Heat Exhaustion`,
`Dispatched`, `General Malaise`, `Supportive Living`, `Wellness Check`,
`Refill Prescription`, `Return Trip`, `Edmonton General`, `Safety Alerted` e
`Not Feeling`, `Bus Stop`, `Language Barrier`, `Cognitive Impairment`,
`Emerge Call`, `Contact Droplet`, `Patient Name`, `Non Small Cell Lung` e
`Situational Crisis`.
Esta lista tem prioridade intencional sobre o padrão de nome com iniciais
maiúsculas; audite os dados quando um nome real puder conter um destes termos.
Abreviaturas comuns como `Hx`, `PMHx`, `HPI`, `ROS`, `PE`, `Dx`, `Rx`, `Tx`,
`Sx`, `GCS`, `SpO2`, `MVC` e `IFT` também são preservadas. A lista segue formas de
contexto clínico ilustradas no
[guia Smart Naming](https://publicshare.albertahealthservices.ca/Main/assets/cmio/AHS_CC_TIP_Smart-Naming.pdf)
do Connect Care da AHS. Esta é uma lista para filtragem de nomes, não uma
política aprovada de abreviaturas clínicas; cada organização deve aplicar as
suas próprias regras padronizadas e proibidas.
Os nomes separados por vírgula também são detetados, incluindo `Smith, John`,
`SMITH, JOHN`, `Smith, J.` e `O'Neil, Anne-Marie`. Formas geográficas canadianas
como `Edmonton, Alberta` e `Vancouver, British Columbia` são preservadas.
Rótulos de endereço ou localização seguidos por um município de Alberta,
como `Avenue, Calgary`, também são preservados.
As expressões de local como `Private Residence`, `West Side`, `Costco Store` e
`Edmonton International Airport`,
bem como os estados clínicos como `Pt Syncopal` e `Heavily Intoxicated`, também
são preservados. `Pt` é tratado como abreviatura de paciente: em `Pt Smith`,
apenas o nome é mascarado (`Pt [NAME]`).
Estas exclusões aplicam-se aos motores regex e spaCy.
O MooseR também preserva os 334 nomes oficiais dos municípios de Alberta,
incluindo `Medicine Hat`, `Red Deer` e `Rocky Mountain House`. O registo segue
os Códigos Municipais de 2024 do Governo de Alberta e exclui o órgão
administrativo `Special Areas Board`. O nome do local de Alberta
`Fort McMurray` e a grafia comum `Fort McMurry` também são preservados.
O MooseR também exclui os 1.150 nomes únicos do diretório
[Find Healthcare](https://www.albertahealthservices.ca/findhealth/search.aspx)
da Alberta Health Services, incluindo hospitais, centros de saúde, clínicas,
unidades de cuidados continuados e outros locais oficiais de serviço. O nome
completo da instituição deve aparecer no texto: `Peter Lougheed Centre`,
`Grand Manor` e `Chartwell Griesbach` são preservados, enquanto um nome pessoal
isolado continua a ser detetado.
O MooseR também exclui os 2.616 nomes únicos de escolas do
[School Information Report](https://education.alberta.ca/alberta-education/school-authority-index/)
da Alberta Education, abrangendo escolas públicas, separadas, francófonas,
charter, independentes, das Primeiras Nações, operadores privados de educação
infantil e escolas provinciais. A correspondência não diferencia maiúsculas de
minúsculas e o nome completo da escola deve aparecer no texto. Um nome pessoal
que também faça parte do nome de uma escola continua a ser detetado quando o
nome completo da escola não está presente.
O MooseR também preserva 12.435 nomes em inglês e francês de marcas e
ingredientes ativos de medicamentos humanos comercializados ou aprovados,
obtidos da
[Drug Product Database](https://www.canada.ca/en/health-canada/services/drugs-health-products/drug-products/drug-product-database/what-data-extract-drug-product-database.html)
da Health Canada. A correspondência não diferencia maiúsculas de minúsculas e
ignora acentos e pontuação. Uma correspondência parcial só é excluída quando o
nome completo do medicamento registado aparece no texto, reduzindo conflitos
com nomes de pessoas.

Mascarar nomes num vetor de texto:

```r
comments <- c(
  "John Smith spoke with Sarah Johnson in Vancouver.",
  "The patient was transported to Vancouver.",
  "Reviewed by Michael Brown.",
  "",
  NA
)

Moose_mask_person_names(comments)
```

Forçar a utilização do motor integralmente em R:

```r
Moose_mask_person_names(comments, engine = "regex")
```

Manter o texto original e o texto mascarado lado a lado:

```r
Moose_mask_person_names(comments, keep_original = TRUE)
```

Utilizar colunas de nomes alinhadas por linha como fonte adicional de nomes
conhecidos. A correspondência ignora maiúsculas e minúsculas e reconhece os
campos individuais, `Nome Apelido` e `Apelido, Nome`:

```r
records <- data.frame(
  comments = c("ALICE SMITH called.", "Spoke to Tremblay, Jean-Paul."),
  first_name = c("Alice", "Jean-Paul"),
  last_name = c("Smith", "Tremblay")
)

records$comments_masked <- Moose_mask_person_names(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
records$name_flag <- Moose_name_flag(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
```

Cada comentário é comparado apenas com os nomes existentes na mesma linha.
Isto mantém a operação adequada para grandes conjuntos de dados e evita
comparar cada comentário com todos os nomes do conjunto.

Use as funções terminadas em `2` quando os nomes que não constam das colunas
conhecidas da mesma linha devem permanecer inalterados. Estas funções não
executam o spaCy nem a deteção geral de nomes:

```r
records$known_names_masked <- Moose_mask_person_names2(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
records$known_name_flag <- Moose_name_flag2(
  records$comments,
  data = records,
  name_columns = c("first_name", "last_name")
)
```

Por predefinição, é permitida uma única alteração ortográfica apenas para
nomes conhecidos com pelo menos cinco letras. Use `max_distance = 0L` para
correspondência exclusivamente exata.

Criar uma tabela de auditoria dos nomes detetados:

```r
Moose_detect_person_names(comments)
```

Adicionar um indicador por linha para nomes de pessoas detetados:

```r
records <- data.frame(comments = comments)
flagged_records <- dplyr::mutate(
  records,
  name_flag = Moose_name_flag(comments)
)
flagged_records
```

Para conjuntos de dados grandes, remova primeiro os agrupamentos para que a
coluna completa seja processada numa única chamada:

```r
flagged_records <- records |>
  dplyr::ungroup() |>
  dplyr::mutate(
    name_flag = Moose_name_flag(comments, batch_size = 2000L)
  )
```

Aplicar regras adicionais depois do mascaramento com spaCy:

```r
masked <- Moose_mask_person_names(comments)
Moose_apply_name_masking_rules(masked)
```

Para dados médicos reais ou dados sensíveis em termos de privacidade, mantenha
a tabela de auditoria e reveja uma amostra do resultado. O reconhecimento de
entidades nomeadas é útil, mas não garante que todos os nomes de pessoas sejam
detetados.

### Licença

Licença MIT. Copyright (c) 2026 MooseWeb3.
