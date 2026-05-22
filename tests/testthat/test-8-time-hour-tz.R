context("flights_time_hour_to_utc")

# A small in-memory airports lookup so these tests don't hit the network.
mock_airports <- function() {
  dplyr::tibble(
    faa   = c("PDX", "JFK", "DEN", "HNL", "XYZ"),
    tzone = c(
      "America/Los_Angeles",
      "America/New_York",
      "America/Denver",
      "Pacific/Honolulu",
      NA_character_
    )
  )
}

test_that("airport-local wall clocks become correct UTC instants", {
  # Simulates raw flights data: airport-local wall clock implicitly tagged UTC.
  flights <- dplyr::tibble(
    origin    = c("PDX", "JFK", "DEN"),
    time_hour = lubridate::make_datetime(2023, 1, 1, c(9, 9, 9), 0, 0)
  )

  out <- flights_time_hour_to_utc(flights, mock_airports())

  expect_setequal(colnames(out), c("origin", "time_hour"))
  expect_s3_class(out$time_hour, "POSIXct")

  # Each row's instant equals "9am at airport local tz" expressed as UTC
  expected <- c(
    PDX = as.numeric(as.POSIXct("2023-01-01 09:00:00", tz = "America/Los_Angeles")),
    JFK = as.numeric(as.POSIXct("2023-01-01 09:00:00", tz = "America/New_York")),
    DEN = as.numeric(as.POSIXct("2023-01-01 09:00:00", tz = "America/Denver"))
  )
  by_origin <- stats::setNames(as.numeric(out$time_hour), out$origin)
  expect_equal(by_origin[names(expected)], expected)
})

test_that("flights and weather time_hour join across multiple time zones (issue #28)", {
  airports <- mock_airports()
  origins  <- c("PDX", "JFK", "DEN", "HNL")

  # Flights data: airport-local 9am scheduled departure
  flights <- dplyr::tibble(
    origin    = origins,
    time_hour = lubridate::make_datetime(2023, 1, 1, 9, 0, 0)
  ) %>%
    flights_time_hour_to_utc(airports)

  # Weather data: UTC observation at the corresponding instant (as produced by
  # get_weather_for_station with `tz = "GMT"`)
  utc_hour <- c(PDX = 17L, JFK = 14L, DEN = 16L, HNL = 19L)
  weather <- dplyr::tibble(
    origin    = names(utc_hour),
    year      = 2023L, month = 1L, day = 1L,
    hour      = unname(utc_hour),
    time_hour = ISOdatetime(2023, 1, 1, unname(utc_hour), 0, 0, tz = "GMT")
  )

  joined <- dplyr::inner_join(flights, weather, by = c("origin", "time_hour"))
  expect_equal(nrow(joined), length(origins))
  expect_setequal(joined$origin, origins)
})

test_that("origins with NA tzone leave time_hour unchanged", {
  raw <- dplyr::tibble(
    origin    = c("XYZ", "XYZ"),
    time_hour = lubridate::make_datetime(2023, 1, 1, c(9, 10), 0, 0)
  )

  out <- flights_time_hour_to_utc(raw, mock_airports())
  expect_equal(as.numeric(out$time_hour), as.numeric(raw$time_hour))
})

test_that("row order is preserved across multi-tz input", {
  flights <- dplyr::tibble(
    origin    = c("JFK", "PDX", "DEN", "JFK", "PDX"),
    time_hour = lubridate::make_datetime(2023, 1, 1, c(6, 7, 8, 9, 10), 0, 0)
  )

  out <- flights_time_hour_to_utc(flights, mock_airports())
  expect_equal(out$origin, flights$origin)
})

test_that("output column is tagged UTC even for single-tz input", {
  flights <- dplyr::tibble(
    origin    = c("JFK", "JFK", "JFK"),
    time_hour = lubridate::make_datetime(2023, 6, 15, c(8, 12, 20), 0, 0)
  )
  airports <- dplyr::tibble(
    faa   = "JFK",
    tzone = "America/New_York"
  )

  out <- flights_time_hour_to_utc(flights, airports)

  expect_equal(lubridate::tz(out$time_hour), "UTC")
  # 8am EDT == 12:00 UTC on June 15 (DST in effect)
  expect_equal(
    as.numeric(out$time_hour[1]),
    as.numeric(as.POSIXct("2023-06-15 08:00:00", tz = "America/New_York"))
  )
})

test_that("DST shift is respected within a single airport (EST vs EDT)", {
  # 9am at JFK is UTC-5 in January but UTC-4 in July; if the helper used a
  # fixed offset instead of an IANA tz, both rows would land at the same UTC
  # hour.
  flights <- dplyr::tibble(
    origin    = c("JFK", "JFK"),
    time_hour = c(
      lubridate::make_datetime(2023, 1, 15, 9, 0, 0),
      lubridate::make_datetime(2023, 7, 15, 9, 0, 0)
    )
  )
  airports <- dplyr::tibble(faa = "JFK", tzone = "America/New_York")

  out <- flights_time_hour_to_utc(flights, airports)

  expect_equal(lubridate::hour(out$time_hour), c(14L, 13L))
})

test_that("round-tripping UTC back to each origin's local tz recovers the input wall clock", {
  airports <- mock_airports()
  raw <- dplyr::tibble(
    origin    = c("PDX", "JFK", "DEN", "HNL"),
    time_hour = lubridate::make_datetime(2023, 6, 15, c(6, 9, 12, 15), 30, 0)
  )

  out <- flights_time_hour_to_utc(raw, airports)

  tz_lookup <- airports$tzone[match(out$origin, airports$faa)]
  recovered_hour <- purrr::map2_int(out$time_hour, tz_lookup, function(t, tz) {
    as.integer(lubridate::hour(lubridate::with_tz(t, tz)))
  })
  recovered_minute <- purrr::map2_int(out$time_hour, tz_lookup, function(t, tz) {
    as.integer(lubridate::minute(lubridate::with_tz(t, tz)))
  })

  expect_equal(recovered_hour, c(6L, 9L, 12L, 15L))
  expect_equal(recovered_minute, rep(30L, 4))
})

test_that("empty input returns an empty data frame with a UTC time_hour column", {
  empty <- dplyr::tibble(
    origin    = character(0),
    time_hour = as.POSIXct(character(0), tz = "UTC")
  )

  out <- flights_time_hour_to_utc(empty, mock_airports())

  expect_equal(nrow(out), 0L)
  expect_s3_class(out$time_hour, "POSIXct")
  expect_equal(lubridate::tz(out$time_hour), "UTC")
})
