
dat_tcx <- readRDS(sample_file("res_tcx.RDS"))

# the real distance in meters that the buffer adds to the west and to the south of a small area

buffer_added <- function(lon, lat, buffer) {
  pts <- data.table::data.table(longitude = c(lon, lon + 0.01), latitude = c(lat, lat + 0.01))
  bbx <- fitbitViz::extend_AOI_buffer(dat_gps_tcx = pts, buffer_in_meters = buffer)$buffer_bbox
  pnt <- function(x, y) sf::st_sfc(sf::st_point(c(x, y)), crs = 4326)
  c(
    west = as.numeric(sf::st_distance(pnt(bbx[["xmin"]], lat), pnt(lon, lat))),
    south = as.numeric(sf::st_distance(pnt(lon, bbx[["ymin"]]), pnt(lon, lat)))
  )
}


testthat::test_that("'extend_AOI_buffer' extends the area by the given meters everywhere (not only close to Greece)", {
  testthat::skip_if_not(sf::sf_use_s2(), "the distances of this test are computed with s2")

  places <- list(Athens = c(23.7, 38.0), Oslo = c(10.7, 59.9), `New York` = c(-74.0, 40.7), Tokyo = c(139.7, 35.7), Sydney = c(151.2, -33.9), `Cape Town` = c(18.4, -33.9), Quito = c(-78.5, -0.2))

  for (nm in names(places)) {
    added <- buffer_added(places[[nm]][1], places[[nm]][2], buffer = 1000)
    testthat::expect_true(all(abs(added - 1000) < 10), info = paste(nm, paste(round(added), collapse = " / "))) # within 1 %
  }

  added <- buffer_added(151.2, -33.9, buffer = 250)
  testthat::expect_true(all(abs(added - 250) < 3))
})


testthat::test_that("'extend_AOI_buffer' returns the same objects as before", {
  res <- fitbitViz::extend_AOI_buffer(dat_gps_tcx = dat_tcx, buffer_in_meters = 1000, CRS = 4326, verbose = FALSE)

  testthat::expect_identical(names(res), c("buffer_bbox", "sfc_obj", "raster_obj_extent", "centroid_buffer"))
  testthat::expect_s3_class(res$buffer_bbox, "bbox")
  testthat::expect_s3_class(res$sfc_obj, "sfc")
  testthat::expect_s4_class(res$raster_obj_extent, "Extent")
  testthat::expect_identical(colnames(res$centroid_buffer), c("longitude", "latitude"))
  testthat::expect_true(res$buffer_bbox[["xmin"]] < min(dat_tcx$longitude) && res$buffer_bbox[["xmax"]] > max(dat_tcx$longitude))
  testthat::expect_true(res$buffer_bbox[["ymin"]] < min(dat_tcx$latitude) && res$buffer_bbox[["ymax"]] > max(dat_tcx$latitude))
})


testthat::test_that("'gps_lat_lon_to_LINESTRING' splits the route at the highest point", {
  res <- fitbitViz::gps_lat_lon_to_LINESTRING(dat_gps_tcx = dat_tcx)
  idx_max <- which.max(dat_tcx[order(dat_tcx$Time), ]$AltitudeMeters)

  testthat::expect_identical(names(res), c("line_ASC", "line_DESC"))
  testthat::expect_equal(nrow(sf::st_coordinates(res$line_ASC)), idx_max)
  testthat::expect_equal(nrow(sf::st_coordinates(res$line_DESC)), nrow(dat_tcx) - idx_max)
})


testthat::test_that("'gps_lat_lon_to_LINESTRING' returns a single line for a route that only ascends or only descends", {
  n <- 200
  up <- dat_tcx[1:n, ]
  up$AltitudeMeters <- seq(100, 500, length.out = n)
  res_up <- fitbitViz::gps_lat_lon_to_LINESTRING(dat_gps_tcx = up)
  testthat::expect_null(res_up$line_DESC)
  testthat::expect_equal(nrow(sf::st_coordinates(res_up$line_ASC)), n)

  down <- dat_tcx[1:n, ]
  down$AltitudeMeters <- seq(500, 100, length.out = n)
  res_down <- fitbitViz::gps_lat_lon_to_LINESTRING(dat_gps_tcx = down)
  testthat::expect_null(res_down$line_ASC)
  testthat::expect_equal(nrow(sf::st_coordinates(res_down$line_DESC)), n)

  res_late <- fitbitViz::gps_lat_lon_to_LINESTRING(dat_gps_tcx = dat_tcx, time_split_asc_desc = lubridate::hms("23:59:00")) # later than the end of the activity
  testthat::expect_null(res_late$line_DESC)
  testthat::expect_equal(nrow(sf::st_coordinates(res_late$line_ASC)), nrow(dat_tcx))

  res_early <- fitbitViz::gps_lat_lon_to_LINESTRING(dat_gps_tcx = dat_tcx, time_split_asc_desc = lubridate::hms("00:00:01")) # earlier than the begin
  testthat::expect_null(res_early$line_ASC)

  testthat::expect_error(fitbitViz::gps_lat_lon_to_LINESTRING(dat_gps_tcx = dat_tcx[1, ]), "at least 2 rows")
})
