
dat_heart <- readRDS(sample_file("heart_dat.RDS"))


testthat::test_that("the plots of the heart rate functions can be drawn", {
  res <- fitbitViz::heart_rate_time_series(heart_rate_intraday_list = dat_heart$heart_rate_intraday, heart_rate = dat_heart$heart_rate, ggplot_intraday = TRUE)
  testthat::expect_true(draw_plot(res$plt, width = 1600, height = 1200) > 0)

  testthat::expect_true(draw_plot(fitbitViz::heart_rate_heatmap(heart_rate_intraday_data = dat_heart$heart_rate_intraday)) > 0)

  hr_var <- suppressWarnings(fitbitViz::heart_rate_variability_sleep_time(heart_rate_data = dat_heart)) # the function is deprecated
  testthat::expect_true(draw_plot(hr_var$hr_var_plot) > 0)
  testthat::expect_equal(nrow(hr_var$hr_var_data), length(dat_heart$heart_rate_intraday))
})


testthat::test_that("'heart_rate_heatmap' has a colour for heart rates outside of 40 to 220", {
  low <- dat_heart$heart_rate_intraday[1:2]
  low[[1]]$value[1:5] <- 36L

  bld <- ggplot2::ggplot_build(fitbitViz::heart_rate_heatmap(heart_rate_intraday_data = low))
  testthat::expect_false(any(bld$data[[1]]$fill == "grey50" | is.na(bld$data[[1]]$fill)))

  bld_sample <- ggplot2::ggplot_build(fitbitViz::heart_rate_heatmap(heart_rate_intraday_data = dat_heart$heart_rate_intraday))
  testthat::expect_false(any(bld_sample$data[[1]]$fill == "grey50"))
})


testthat::test_that("'fitbit_data_type_by_date' returns the data of each type and draws the 'spo2' and 'hrv' plots", {
  minutes <- format(as.POSIXct("2021-03-09 01:00:00", tz = "UTC") + (0:11) * 300, "%Y-%m-%dT%H:%M:%S")

  spo2 <- list(dateTime = "2021-03-09", minutes = data.frame(value = seq(94.5, 97.25, length.out = 12), minute = minutes, stringsAsFactors = FALSE))
  hrv_min <- data.frame(minute = minutes, stringsAsFactors = FALSE)
  hrv_min$value <- data.frame(rmssd = seq(20, 42, length.out = 12), coverage = seq(0.9, 1, length.out = 12), hf = seq(100, 320, length.out = 12), lf = seq(200, 90, length.out = 12))
  hrv <- list(hrv = list(minutes = list(hrv_min), dateTime = "2021-03-09"))

  png_file <- tempfile(fileext = ".png")
  grDevices::png(png_file)
  res_spo2 <- fitbitViz::fitbit_data_type_by_date(data = spo2, type = "spo2", plot = TRUE)
  res_hrv <- fitbitViz::fitbit_data_type_by_date(data = hrv, type = "hrv", plot = TRUE)
  grDevices::dev.off()
  unlink(png_file)

  testthat::expect_identical(res_spo2, spo2$minutes)
  testthat::expect_identical(colnames(res_hrv), c("rmssd", "coverage", "hf", "lf", "minute"))
  testthat::expect_equal(nrow(res_hrv), 12)

  br <- list(br = list(list(value = list(deepSleepSummary = list(breathingRate = 13.2), remSleepSummary = list(breathingRate = 15.1)), dateTime = "2021-03-09")))
  res_br <- fitbitViz::fitbit_data_type_by_date(data = br, type = "br")
  testthat::expect_equal(as.numeric(res_br[1, ]), c(13.2, 15.1))

  testthat::expect_identical(fitbitViz::fitbit_data_type_by_date(data = list(tempSkin = "a"), type = "temp"), "a")
  testthat::expect_identical(fitbitViz::fitbit_data_type_by_date(data = list(cardioScore = "b"), type = "cardioscore"), "b")
  testthat::expect_error(fitbitViz::fitbit_data_type_by_date(data = spo2, type = "steps"), "valid 'type'")
})
