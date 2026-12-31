
tcx_point <- function(time, lat = 38.01, lon = 23.80, alt = 200, dist = 10, hr = 100) {
  paste0(
    "<Trackpoint><Time>", time, "</Time>",
    if (!is.na(lat)) paste0("<Position><LatitudeDegrees>", lat, "</LatitudeDegrees><LongitudeDegrees>", lon, "</LongitudeDegrees></Position>"),
    "<AltitudeMeters>", alt, "</AltitudeMeters><DistanceMeters>", dist, "</DistanceMeters>",
    if (!is.na(hr)) paste0("<HeartRateBpm><Value>", hr, "</Value></HeartRateBpm>"),
    "</Trackpoint>"
  )
}

tcx_write <- function(laps) {
  tcx_file <- tempfile(fileext = ".tcx")
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8"?><TrainingCenterDatabase xmlns="http://www.garmin.com/xmlschemas/TrainingCenterDatabase/v2">',
    '<Activities><Activity Sport="Running"><Id>2021-03-13T10:00:00.000+02:00</Id>',
    paste0(vapply(laps, function(l) paste0('<Lap StartTime="2021-03-13T10:00:00.000+02:00"><TotalTimeSeconds>60</TotalTimeSeconds><Track>', paste(l, collapse = ""), "</Track></Lap>"), character(1)), collapse = ""),
    "</Activity></Activities></TrainingCenterDatabase>"
  ), tcx_file)
  tcx_file
}

times <- sprintf("2021-03-13T10:%02d:00.000+02:00", 0:9)


testthat::test_that("'GPS_TCX_data' reads the sample file: all laps, without the track point that has no GPS position", {
  res <- fitbitViz::GPS_TCX_data(tcx_file = sample_file("sample_activity.tcx"), time_zone = "Europe/Athens")

  testthat::expect_s3_class(res, "data.table")
  testthat::expect_identical(colnames(res), c("latitude", "longitude", "AltitudeMeters", "DistanceMeters", "HeartRate_Bpm", "Date", "Time"))
  testthat::expect_equal(nrow(res), 59) # 2 laps of 30 track points, 1 track point without a position
  testthat::expect_false(anyNA(res$latitude) || anyNA(res$longitude))
  testthat::expect_equal(c(res$latitude[1], res$longitude[1]), c(40.085, 22.3632))
  testthat::expect_true(all(res$latitude > 40.08 & res$latitude < 40.09 & res$longitude > 22.35 & res$longitude < 22.37))
  testthat::expect_true(all(res$AltitudeMeters >= 1100 & res$AltitudeMeters <= 1220))
  testthat::expect_identical(as.character(unique(res$Date)), "2021-06-12")
  testthat::expect_identical(as.character(res$Time[c(1, 59)]), c("09:00:00", "09:19:40")) # the file gives the time as +03:00, which is the time of Athens in June
  testthat::expect_false(is.unsorted(as.numeric(res$Time)))

  res_utc <- fitbitViz::GPS_TCX_data(tcx_file = sample_file("sample_activity.tcx"), time_zone = "UTC")
  testthat::expect_identical(as.character(res_utc$Time[1]), "06:00:00")
})


testthat::test_that("'GPS_TCX_data' returns the track points of every lap", {
  one <- fitbitViz::GPS_TCX_data(tcx_write(list(tcx_point(times[1:5], alt = 201:205))), time_zone = "Europe/Athens")
  two <- fitbitViz::GPS_TCX_data(tcx_write(list(tcx_point(times[1:5], alt = 201:205), tcx_point(times[6:10], alt = 206:210))), time_zone = "Europe/Athens")

  testthat::expect_equal(nrow(one), 5)
  testthat::expect_equal(nrow(two), 10)
  testthat::expect_equal(two$AltitudeMeters, 201:210)
  testthat::expect_equal(two[1:5, ], one)
})


testthat::test_that("'GPS_TCX_data' keeps the values in their columns if a track point has no heart rate or no GPS position", {
  no_hr <- fitbitViz::GPS_TCX_data(tcx_write(list(c(tcx_point(times[1], hr = 100), tcx_point(times[2], hr = NA), tcx_point(times[3], hr = 120)))), time_zone = "Europe/Athens")
  testthat::expect_equal(no_hr$HeartRate_Bpm, c(100, NA, 120))
  testthat::expect_equal(no_hr$latitude, rep(38.01, 3))

  no_gps <- testthat::expect_no_warning(fitbitViz::GPS_TCX_data(tcx_write(list(c(tcx_point(times[1], lat = 38.01, alt = 201), tcx_point(times[2], lat = NA, alt = 222), tcx_point(times[3], lat = 38.03, alt = 203)))), time_zone = "Europe/Athens"))
  testthat::expect_equal(nrow(no_gps), 2)
  testthat::expect_equal(no_gps$latitude, c(38.01, 38.03))
  testthat::expect_equal(no_gps$longitude, c(23.80, 23.80))
  testthat::expect_equal(no_gps$AltitudeMeters, c(201, 203))
})


testthat::test_that("'GPS_TCX_data' gives an error for a missing file and NULL for a file without track points", {
  testthat::expect_error(fitbitViz::GPS_TCX_data(tcx_file = file.path(tempdir(), "does_not_exist.tcx")), "does not exist")

  empty <- tempfile(fileext = ".tcx")
  writeLines('<?xml version="1.0" encoding="UTF-8"?><TrainingCenterDatabase><Activities><Activity Sport="Other"><Id>x</Id><Lap StartTime="x"><TotalTimeSeconds>60</TotalTimeSeconds></Lap></Activity></Activities></TrainingCenterDatabase>', empty)
  testthat::expect_null(fitbitViz::GPS_TCX_data(tcx_file = empty))

  testthat::expect_null(fitbitViz::GPS_TCX_data(tcx_write(list(tcx_point(times[1:2], lat = NA)))))
})
