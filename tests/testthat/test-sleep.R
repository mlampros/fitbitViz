
sleep_input <- readRDS(sample_file("sleep_input.RDS"))

total_seconds <- function(x) sum(unlist(lapply(x$sleep, function(r) vapply(r$levels$data, function(z) z$seconds, numeric(1)))))


testthat::test_that("'sleep_single_day' returns the levels of a day with one sleep record and the plot can be drawn", {
  day <- sleep_input[["2021-03-09"]]
  res <- fitbitViz::sleep_single_day(sleep_data = day, date = "2021-03-09")

  testthat::expect_identical(names(res), c("init_data", "grouped_data", "level_accum", "plt"))
  testthat::expect_equal(nrow(res$init_data), 18)
  testthat::expect_identical(colnames(res$init_data), c("dateTime_start", "level_start", "dateTime_end", "level_end", "seconds"))
  testthat::expect_equal(length(unique(res$grouped_data$GROUP)), 17)
  testthat::expect_equal(sum(as.numeric(res$level_accum$seconds)), total_seconds(day))
  testthat::expect_equal(sum(as.numeric(res$level_accum$percent)), 100, tolerance = 0.05)
  testthat::expect_equal(as.numeric(difftime(res$init_data$dateTime_end, res$init_data$dateTime_start, units = "secs")), as.numeric(res$init_data$seconds))
  testthat::expect_true(draw_plot(res$plt) > 0)
})


testthat::test_that("'sleep_single_day' uses all sleep records of a day (the night sleep and a nap)", {
  day <- sleep_input[["2021-03-10"]]
  testthat::expect_equal(length(day$sleep), 2)

  res <- fitbitViz::sleep_single_day(sleep_data = day, date = "2021-03-10")

  testthat::expect_equal(nrow(res$init_data), 23)
  testthat::expect_equal(sum(as.numeric(res$level_accum$seconds)), total_seconds(day))
  testthat::expect_equal(length(unique(res$grouped_data$GROUP)), (3 - 1) + (20 - 1)) # the levels of 2 records are not connected with each other
  testthat::expect_false(is.unsorted(res$init_data$dateTime_start)) # the records are sorted by time (the nap comes first in the input)
  testthat::expect_true(draw_plot(res$plt) > 0)
})


testthat::test_that("'sleep_single_day' gives the same result for a response that was parsed to data.frames", {
  for (date in names(sleep_input)) {
    res_lists <- fitbitViz::sleep_single_day(sleep_data = sleep_input[[date]], date = date)
    res_dfs <- fitbitViz::sleep_single_day(sleep_data = sleep_as_data_frames(sleep_input[[date]]), date = date)

    testthat::expect_equal(res_dfs$init_data, res_lists$init_data)
    testthat::expect_equal(res_dfs$grouped_data, res_lists$grouped_data)
    testthat::expect_equal(res_dfs$level_accum, res_lists$level_accum)
  }
})


testthat::test_that("'sleep_single_day' works for a sleep record with a single level and for a day without sleep data", {
  one <- list(sleep = list(list(levels = list(data = list(list(dateTime = "2021-03-09T00:40:00.000", level = "light", seconds = 600))))))
  res <- fitbitViz::sleep_single_day(sleep_data = one, date = "2021-03-09")

  testthat::expect_equal(nrow(res$init_data), 1)
  testthat::expect_equal(nrow(res$grouped_data), 0)
  testthat::expect_equal(as.numeric(res$level_accum$percent), 100)
  testthat::expect_true(draw_plot(res$plt) > 0)

  none <- fitbitViz::sleep_single_day(sleep_data = list(sleep = list()), date = "2021-03-09")
  testthat::expect_true(all(vapply(none, is.null, logical(1))))
})


testthat::test_that("'sleep_time_series' returns 2 plots and the data of the heatmap, and both plots can be drawn", {
  res <- fitbitViz::sleep_time_series(sleep_data_list = sleep_input)

  testthat::expect_identical(names(res), c("plt_lev_segments", "plt_lev_heatmap", "heatmap_data"))
  testthat::expect_identical(sort(unique(as.character(res$heatmap_data$Date))), names(sleep_input))
  testthat::expect_equal(as.numeric(res$heatmap_data[, sum(as.numeric(percent)), by = "Date"]$V1), c(100, 100), tolerance = 0.05)
  testthat::expect_true(draw_plot(res$plt_lev_segments) > 0)
  testthat::expect_true(draw_plot(res$plt_lev_heatmap) > 0) # this plot gave an error with 'ggplot2' (>= 4.0.0)

  testthat::expect_error(fitbitViz::sleep_time_series(sleep_data_list = list(`2021-03-09` = list(sleep = list()))), "no remaining data")
})


testthat::test_that("the internal 'sleep_heatmap' draws the heatmap data of the previous versions (columns of class 'Period')", {
  dat_sleep <- readRDS(sample_file("sleep_ts.RDS"))
  testthat::expect_s4_class(dat_sleep$heatmap_data$percent, "Period")

  plt <- fitbitViz:::sleep_heatmap(level_data = dat_sleep$heatmap_data, angle_x_axis = 0)
  testthat::expect_true(draw_plot(plt) > 0)
  testthat::expect_s4_class(dat_sleep$heatmap_data$percent, "Period") # the input is not modified
})
