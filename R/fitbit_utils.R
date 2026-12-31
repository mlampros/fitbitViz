utils::globalVariables(c(
  "time",
  "value",
  "level_data",
  "..cols_breaks",
  ".",
  "weekday",
  "Date",
  "level",
  "heart_rate",
  "hr_variability",
  "level_start",
  "percent",
  "dateTime_end",
  "level_end",
  "dateTime_start",
  "GROUP",
  "..cols_accum",
  ".SD",
  "minute"
))


#' inner function of 'compute_elapsed_time'
#'
#' @param secs a numeric value specifying the seconds
#' @param estimated a boolean. If TRUE then the output label becomes the 'Estimated time'
#' @return a character string showing the estimated or elapsed time
#'
#' @keywords internal

inner_elapsed_time <- function(secs, estimated = FALSE) {
  tmp_hours <- as.integer((secs / 60) / 60)
  tmp_hours_minutes <- (secs / 60) %% 60
  tmp_seconds <- secs %% 60
  est_verb <- ifelse(estimated, "Estimated time: ", "Elapsed time: ")
  res_out <- paste(c(est_verb, tmp_hours, " hours and ", as.integer(tmp_hours_minutes), " minutes and ", as.integer(tmp_seconds), " seconds."), collapse = "")
  return(res_out)
}


#' elapsed time in hours & minutes & seconds
#'
#' @param time_start a numeric value specifying the start time
#' @return It does not return a value but only prints the time in form of a character string in the R session
#'
#' @keywords internal

compute_elapsed_time <- function(time_start) {
  t_end <- proc.time()
  time_total <- as.numeric((t_end - time_start)["elapsed"])
  time_ <- inner_elapsed_time(time_total)
  cat(time_, "\n")
}


#' function for the weeks (including the date-from and date-to)
#'
#' @param year an integer value specifying the year
#' @return a sequence of Dates of class 'Date'
#'
#' @keywords internal
#'
#' @importFrom glue glue
#'
#' @references
#'
#' https://statistics.berkeley.edu/computing/faqs/dates-and-times-r

split_year_in_weeks <- function(year) {
  weeks_data <- seq(from = as.Date(glue::glue("{year}-01-01")), to = as.Date(glue::glue("{year}-12-31")), by = "1 week")
  return(weeks_data)
}





#' plot function for a single day (heart rate)
#'
#' @param date_intraday a data.table of Intraday Dates of heart rate measurements
#' @param date a character string specifying a Date
#' @return a plot object of class ggplot2
#'
#' @import ggplot2
#' @importFrom lubridate wday
#'
#' @keywords internal

ggplot_each_date <- function(date_intraday, date) {
  date_intraday$time <- as.POSIXct(date_intraday$time, tz = "UTC")
  MAX_heart_rate <- max(date_intraday$value)
  idx_max <- which(date_intraday$value == MAX_heart_rate)
  max_time <- date_intraday$time[idx_max]

  plt <- ggplot2::ggplot(date_intraday, ggplot2::aes(x = time, y = value, group = 1)) +
    ggplot2::geom_line(color = "green") +
    ggplot2::ggtitle(glue::glue("Heart-Rate value at {date} ( '{as.character(lubridate::wday(date, label = TRUE))}' )")) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")) +
    ggplot2::geom_hline(yintercept = MAX_heart_rate, linetype = "dotted", colour = "blue") +
    ggplot2::scale_y_continuous(breaks = sort(c(seq(min(date_intraday$value), MAX_heart_rate, length.out = 5), MAX_heart_rate))) +
    ggplot2::scale_x_datetime(date_breaks = "3 hours", date_labels = "%H:%M") +
    ggplot2::geom_vline(xintercept = max_time, linetype = "dotted", colour = "blue")

  return(plt)
}


#' heart rate activity time series
#'
#' @param heart_rate_intraday_list a named list of data.tables with the intraday heart rate data. Each element is a data.table
#'   with columns \code{time} (character, format "YYYY-MM-DD HH:MM:SS") and \code{value} (numeric heart rate).
#'   Names must be dates in "YYYY-MM-DD" format. This is the pre-downloaded intraday heart rate data.
#' @param heart_rate either NULL or a data.frame with the daily heart rate summary data
#' @param detail_level a character string specifying the detail level of the heart rate time series. It can be either '1min' or '1sec', for 1-minute and 1-second intervals
#' @param ggplot_intraday a boolean. If TRUE then the ggplot of the heart rate time series will be returned too
#' @param ggplot_ncol either NULL or an integer specifying the number of columns of the output ggplot
#' @param ggplot_nrow either NULL or an integer specifying the number of rows of the output ggplot
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return an object of class list
#'
#' @export
#'
#' @importFrom patchwork wrap_plots
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # load pre-downloaded intraday heart rate data (one data.table per day, named by date)
#' # heart_rate_intraday_list is a named list where each element has columns 'time' and 'value'
#'
#' heart_dat <- heart_rate_time_series(
#'   heart_rate_intraday_list = heart_rate_intraday_list,
#'   heart_rate = heart_rate_daily,
#'   detail_level = "1min",
#'   ggplot_intraday = TRUE,
#'   verbose = TRUE
#' )
#' heart_dat$plt
#' heart_dat$heart_rate
#' heart_dat$heart_rate_intraday
#' }
heart_rate_time_series <- function(heart_rate_intraday_list,
                                   heart_rate = NULL,
                                   detail_level = "1min",
                                   ggplot_intraday = FALSE,
                                   ggplot_ncol = NULL,
                                   ggplot_nrow = NULL,
                                   verbose = FALSE) {
  if (verbose) t_start <- proc.time()

  heart_rate_intraday <- heart_rate_intraday_list

  all_dat <- list(heart_rate = heart_rate, heart_rate_intraday = heart_rate_intraday)

  if (ggplot_intraday) {
    plt <- NULL

    if (length(heart_rate_intraday) > 0) {
      NAMS_dates <- names(heart_rate_intraday)
      lst_plt <- list()

      for (idx_plt in 1:length(heart_rate_intraday)) {
        dat_iter <- heart_rate_intraday[[NAMS_dates[idx_plt]]]
        plt_iter <- ggplot_each_date(date_intraday = dat_iter, date = NAMS_dates[idx_plt])
        lst_plt[[idx_plt]] <- plt_iter
      }

      plt_all <- patchwork::wrap_plots(lst_plt,
        ncol = ggplot_ncol,
        nrow = ggplot_nrow
      )
      all_dat[["plt"]] <- plt_all
    }
  }

  all_dat[["detail_level"]] <- detail_level

  if (verbose) compute_elapsed_time(t_start)

  return(all_dat)
}





#' This plot function is used in the 'fitbit_data_type_by_date' internally to plot the 'spo2' and 'hrv' data types
#'
#' @keywords internal
#' @importFrom glue glue
#' @importFrom lubridate ymd_hms
#' @importFrom ggplot2 ggplot aes geom_line scale_x_datetime ylab xlab ggtitle theme element_text element_rect facet_wrap coord_cartesian scale_y_continuous
#' @importFrom scales date_breaks


plot_data_type <- function(dat_type_min, type) {
  ylab_name <- ifelse(type == "spo2", "Blood Oxygen Saturation", "Heart Rate Variability")
  x_lab_interval <- ifelse(type == "spo2", "30 mins", "1 hour")
  line_type <- ifelse(type == "spo2", "dashed", "solid")

  dat_type_min$minute <- lubridate::ymd_hms(dat_type_min$minute)

  plt <- ggplot2::ggplot(dat_type_min, ggplot2::aes(x = minute, y = value)) +
    ggplot2::geom_line(linetype = line_type, linewidth = 1, color = "purple") +
    ggplot2::scale_x_datetime(breaks = scales::date_breaks(x_lab_interval), date_labels = "%H:%M") +
    ggplot2::ylab(type) +
    ggplot2::xlab("Hour & Minutes") +
    ggplot2::ggtitle(glue::glue("{ylab_name} ('{type}')")) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 16, hjust = 0.5, face = "bold", colour = "blue"),
      strip.background = ggplot2::element_rect(fill = "blue", colour = "black"),
      strip.text.x = ggplot2::element_text(size = 16, colour = "orange", face = "bold"),
      axis.title.x = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
      axis.title.y = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
      axis.text.x = ggplot2::element_text(size = 12, face = "bold", colour = "black", angle = 35, vjust = 1, hjust = 1),
      axis.text.y = ggplot2::element_text(size = 12, face = "bold", colour = "black")
    )

  if (type == "hrv") {
    plt <- plt +
      ggplot2::facet_wrap(~variable, scales = "free")
  } else {
    BEGIN <- min(dat_type_min$value) - 1
    END <- max(dat_type_min$value) + 1.0

    plt <- plt +
      ggplot2::coord_cartesian(ylim = c(BEGIN, END)) +
      ggplot2::scale_y_continuous(breaks = seq(from = BEGIN, to = END, by = 0.5))
  }

  return(plt)
}



#' Process pre-downloaded Fitbit data for Blood Oxygen Saturation, Heart Rate Variability, Breathing Rate, Temperature and Cardio Fitness Score (or VO2 Max) by Date
#'
#' @param data a list object containing the pre-downloaded Fitbit data for the specified \code{type}. This is the parsed
#'   JSON response from the Fitbit Web API endpoint for that type and date. See the 'references' section for the
#'   expected structure of each data type.
#' @param type a character string specifying the fitbit data type. One of 'spo2', 'hrv', 'br', 'temp', 'cardioscore'. See the 'details' and 'references' sections for more information
#' @param plot a boolean. If TRUE then the minutes data will be plotted. This parameter is applicable only to the 'spo2' and 'hrv' types because they return minute data (see the details section for more information). The remaining types ('br', 'temp', 'cardioscore') return daily data.
#' @return a data.frame
#'
#' @details
#'
#' \describe{
#'  \item{'spo2' (\emph{Blood Oxygen Saturation})}{This endpoint returns the SpO2 intraday data for a single date. SpO2 applies specifically to a user's "main sleep", which is the longest single period of time asleep on a given date. Spo2 values are calculated on a 5-minute exponentially-moving average}
#'  \item{'hrv' (\emph{Heart Rate Variability})}{This endpoint returns the Heart Rate Variability (HRV) intraday data for a single date. HRV data applies specifically to a user's "main sleep", which is the longest single period of time asleep on a given date. It measures the HRV rate at various times and returns Root Mean Square of Successive Differences (rmssd), Low Frequency (LF), High Frequency (HF), and Coverage data for a given measurement. Rmssd measures short-term variability in your heart rate while asleep. LF and HF capture the power in interbeat interval fluctuations within either high frequency or low frequency bands. Finally, coverage refers to data completeness in terms of the number of interbeat intervals}
#'  \item{'br' (\emph{Breathing Rate})}{This endpoint returns intraday breathing rate data for a specified date. It measures the average breathing rate throughout the day and categories your breathing rate by sleep stage. Sleep stages vary between light sleep, deep sleep, REM sleep, and full sleep}
#'  \item{'temp' (\emph{Temperature})}{This endpoint returns the Temperature (Skin) data for a single date. It only returns a value for dates on which the Fitbit device was able to record Temperature (skin) data. Temperature (Skin) data applies specifically to a user's "main sleep", which is the longest single period of time asleep on a given date}
#'  \item{'cardioscore' (\emph{Cardio Fitness Score or VO2 Max})}{The Cardio Fitness Score (also known as VO2 Max) endpoints are used for querying the maximum or optimum rate at which the user's heart, lungs, and muscles can effectively use oxygen during exercise}
#'  }
#'
#'  If the 'type' parameter is one of 'spo2' or 'hrv' and the 'plot' parameter is set to TRUE then the results will appear as a line plot. In case of 'hrv' a multiplot with the following variables will be displayed:
#'
#' \describe{
#'  \item{'rmssd'}{\emph{The Root Mean Square of Successive Differences (RMSSD) between heart beats. It measures short-term variability in the user's heart rate in milliseconds (ms)}}
#'  \item{'coverage'}{\emph{Data completeness in terms of the number of interbeat intervals}}
#'  \item{'hf'}{\emph{The power in interbeat interval fluctuations within the high frequency band (0.15 Hz - 0.4 Hz)}}
#'  \item{'lf'}{\emph{The power in interbeat interval fluctuations within the low frequency band (0.04 Hz - 0.15 Hz)}}
#'  }
#'
#' @references
#'
#' https://dev.fitbit.com/build/reference/web-api/intraday/get-spo2-intraday-by-date/
#'
#' https://dev.fitbit.com/build/reference/web-api/intraday/get-hrv-intraday-by-date/
#'
#' https://dev.fitbit.com/build/reference/web-api/intraday/get-br-intraday-by-date/
#'
#' https://dev.fitbit.com/build/reference/web-api/temperature/get-temperature-skin-summary-by-date
#'
#' https://dev.fitbit.com/build/reference/web-api/cardio-fitness-score/get-vo2max-summary-by-date/
#'
#' @export
#' @importFrom glue glue
#' @importFrom reshape2 melt
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # 'spo2_data' is the parsed JSON list from the Fitbit SpO2 intraday endpoint for a single date
#' # (i.e. the result of jsonlite::fromJSON() on the API response for that date)
#'
#' res_type <- fitbit_data_type_by_date(
#'   data = spo2_data,
#'   type = "spo2",
#'   plot = TRUE
#' )
#' res_type
#' }
fitbit_data_type_by_date <- function(data,
                                     type = "spo2",
                                     plot = FALSE) {
  all_types <- c("spo2", "hrv", "br", "temp", "cardioscore")
  if (!type %in% all_types) stop(glue::glue("A valid 'type' parameter is one of {paste(all_types, collapse = ', ' )}"))

  dat_type <- data

  if (type == "spo2") {
    dat_min <- dat_type$minutes
    if (plot) {
      print(plot_data_type(dat_type_min = dat_min, type = "spo2"))
    }
    return(dat_min)
  } else if (type == "hrv") {
    dat_min <- dat_type$hrv$minutes[[1]]$value
    dat_min$minute <- dat_type$hrv$minutes[[1]]$minute
    if (plot) {
      mlt <- reshape2::melt(data = dat_min, id.vars = "minute")
      print(plot_data_type(dat_type_min = mlt, type = "hrv"))
    }
    return(dat_min)
  } else if (type == "br") {
    vec <- unlist(dat_type$br[[1]]$value)
    nams <- names(vec)
    vals <- as.vector(vec)
    df_br <- data.frame(matrix(vals, nrow = 1, ncol = length(vals)))
    colnames(df_br) <- nams
    return(df_br)
  } else if (type == "temp") {
    return(dat_type$tempSkin)
  } else { # cardioscore
    return(dat_type$cardioScore)
  }
}



#' Heart Rate Intraday Heatmap (by extracting the 'min.', 'median' and 'max.' values of the day)
#'
#' @param heart_rate_intraday_data a list object specifying the intraday heart rate data (this is one of the sublists returned from the 'heart_rate_time_series' function)
#' @param angle_x_axis an integer specifying the angle of the x-axis labels. The default values is 0 (it can take for instance values such as 45, 90 etc.)
#' @return a plot object of class ggplot2
#'
#' @export
#'
#' @importFrom lubridate wday
#' @importFrom data.table setDT rbindlist
#' @importFrom stats median
#' @importFrom viridis scale_fill_viridis
#' @importFrom scales date_format
#' @importFrom ggthemes theme_tufte
#' @import ggplot2
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # ..................................................................
#' # the pre-downloaded heart rate intraday data (here the sample data
#' # of the package): a named list with one data.table for each date
#' # ..................................................................
#'
#' file_heart <- system.file("tests_vignette_rds", "heart_dat.RDS", package = "fitbitViz")
#' heart_dat <- readRDS(file_heart)
#'
#' heart_dat <- heart_rate_time_series(
#'   heart_rate_intraday_list = heart_dat$heart_rate_intraday,
#'   heart_rate = heart_dat$heart_rate,
#'   detail_level = "1min",
#'   ggplot_intraday = TRUE,
#'   verbose = TRUE
#' )
#'
#' # ..........................................
#' # use the heart-rate-intraday data as input
#' # to the 'heart_rate_heatmap' function
#' # ..........................................
#'
#' hrt_heat <- heart_rate_heatmap(
#'   heart_rate_intraday_data = heart_dat$heart_rate_intraday,
#'   angle_x_axis = 0
#' )
#' hrt_heat
#' }
heart_rate_heatmap <- function(heart_rate_intraday_data,
                               angle_x_axis = 0) {
  data_heart <- lapply(1:length(heart_rate_intraday_data), function(x) {
    iter_date <- names(heart_rate_intraday_data)[x]
    wday <- as.character(lubridate::wday(iter_date, label = TRUE))
    min_med_max <- c("min", "median", "max")

    iter <- data.table::setDT(list(
      level = factor(min_med_max, levels = rev(sort(min_med_max))), # reverse the order of the levels so that max. appears at the top of the heatmap, see: https://stackoverflow.com/a/30293853/8302386
      heart_rate = c(
        min(heart_rate_intraday_data[[x]]$value),
        stats::median(heart_rate_intraday_data[[x]]$value),
        max(heart_rate_intraday_data[[x]]$value)
      ),
      Date = as.Date(rep(iter_date, 3)),
      weekday = rep(wday, 3)
    ))
    iter
  })

  data_heart <- data.table::rbindlist(data_heart)

  cols_breaks <- c("Date", "weekday")
  dat_lev_breaks <- data_heart[, ..cols_breaks]
  dat_lev_breaks <- dat_lev_breaks[, .(weekday = unique(weekday)), by = "Date"]
  dat_lev_breaks <- dat_lev_breaks[order(dat_lev_breaks$Date, decreasing = F), ]

  hr_low <- min(40, floor(min(data_heart$heart_rate, na.rm = TRUE) / 20) * 20) # the colour scale covers 40 to 220 and is extended if the data includes lower or higher values
  hr_high <- max(220, ceiling(max(data_heart$heart_rate, na.rm = TRUE) / 20) * 20)

  plt <- ggplot2::ggplot(data = data_heart, ggplot2::aes(x = Date, y = level)) +
    ggplot2::geom_tile(ggplot2::aes(fill = heart_rate)) +
    ggplot2::coord_equal(ratio = 1) +
    viridis::scale_fill_viridis(option = "magma", limits = c(hr_low, hr_high), breaks = round(seq(hr_low, hr_high, by = 20))) +
    ggthemes::theme_tufte(base_family = "Helvetica") +
    ggplot2::geom_text(ggplot2::aes(label = heart_rate, fontface = 2), color = "yellow", size = 4) + # fontface:  2 (bold), 3 (italic), 4 (bold.italic)
    ggplot2::scale_x_date(breaks = dat_lev_breaks$Date, labels = scales::date_format("%Y-%m-%d"), sec.axis = ggplot2::dup_axis(labels = dat_lev_breaks$weekday)) +
    ggplot2::ylab("Level") +
    ggplot2::ggtitle("Heart Rate Level Heatmap") +
    ggplot2::theme(
      strip.placement = "outside",
      plot.title = ggplot2::element_text(size = 16, hjust = 0.5, face = "bold", colour = "blue"),
      axis.title.x = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
      axis.title.y = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
      axis.text.x = ggplot2::element_text(size = 12, face = "bold", colour = "black", angle = angle_x_axis, vjust = 1.0, hjust = 1.0),
      axis.text.y = ggplot2::element_text(size = 12, face = "bold", colour = "black")
    )
  return(plt)
}



#' Heart Rate Variability during Sleep Time (the root mean square of successive differences)
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' This function was deprecated, so please use the 'fitbit_data_type_by_date()' function instead with the 'type' parameter set to 'hrv' (Heart Rate Variability). See the documentation and the example section of the 'fitbit_data_type_by_date()' function for more details.
#'
#' @param heart_rate_data a list object. This is the output of the 'heart_rate_time_series()' function
#' @param sleep_begin a character string specifying the begin of the sleep time. For instance, the time "00H 40M 0S" where the input order is 'hours-minutes-seconds' and the format corresponds to the 'lubridate::hms()' function
#' @param sleep_end a character string specifying the end of the sleep time. For instance, the time "08H 00M 0S" where the input order is 'hours-minutes-seconds' and the format corresponds to the 'lubridate::hms()' function
#' @param ggplot_hr_var a boolean. If TRUE then the ggplot of the heart rate variability will be returned
#' @param angle_x_axis an integer specifying the angle of the x-axis labels. The default values is 45 (it can take for instance values such as 0, 90 etc.)
#' @return an object of class list
#'
#' @export
#'
#' @details
#'
#' I use the '1min' rather than the '1sec' interval because it is consistent (it shows the 1-minute differences), whereas in case of '1sec' the difference between observations varies between 1 second and less than 60 seconds
#'
#' This function calculates the root mean square of successive differences (RMSSD) and a higher heart rate variability is linked with better health
#'
#' Based on the Fitbit application information weblink and the Wikipedia article (https://en.wikipedia.org/wiki/Heart_rate_variability) the heart rate variability is computed normally in ms (milliseconds)
#'
#' @importFrom lubridate hms
#' @importFrom data.table setDT
#' @import ggplot2
#' @importFrom lifecycle badge deprecate_warn
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # ..................................................................
#' # the pre-downloaded heart rate intraday data (here the sample data
#' # of the package): a named list with one data.table for each date
#' # ..................................................................
#'
#' file_heart <- system.file("tests_vignette_rds", "heart_dat.RDS", package = "fitbitViz")
#' heart_dat <- readRDS(file_heart)
#'
#' heart_dat <- heart_rate_time_series(
#'   heart_rate_intraday_list = heart_dat$heart_rate_intraday,
#'   heart_rate = heart_dat$heart_rate,
#'   detail_level = "1min",
#'   ggplot_intraday = TRUE,
#'   verbose = TRUE
#' )
#'
#' # .......................
#' # heart rate variability
#' # .......................
#'
#' hrt_rt_var <- heart_rate_variability_sleep_time(
#'   heart_rate_data = heart_dat,
#'   sleep_begin = "00H 40M 0S",
#'   sleep_end = "08H 00M 0S",
#'   ggplot_hr_var = TRUE,
#'   angle_x_axis = 25
#' )
#'
#' hrt_rt_var
#' }
heart_rate_variability_sleep_time <- function(heart_rate_data,
                                              sleep_begin = "00H 40M 0S",
                                              sleep_end = "08H 00M 0S",
                                              ggplot_hr_var = TRUE,
                                              angle_x_axis = 45) {
  lifecycle::deprecate_warn(when = "1.0.5", what = "heart_rate_variability_sleep_time()", with = "fitbit_data_type_by_date()")

  if (heart_rate_data$detail_level != "1min") stop("You have to run the 'heart_rate_time_series' function first with 'detail_level' set to '1min'!", call. = F)

  heart_rate_intraday <- heart_rate_data$heart_rate_intraday
  LEN <- length(heart_rate_intraday)
  nams <- names(heart_rate_intraday)
  hr_var <- rep(NA_real_, LEN)

  for (i in 1:LEN) {
    iter_dat <- heart_rate_intraday[[i]]
    iter_time <- as.vector(unlist(lapply(strsplit(iter_dat$time, " "), function(x) x[2])))
    iter_time <- lubridate::hms(iter_time)
    idx_night <- which(iter_time >= lubridate::hms(sleep_begin) & iter_time < lubridate::hms(sleep_end))
    hr_var[i] <- sqrt(mean(diff(iter_dat$value[idx_night])^2, na.rm = TRUE))
  }

  lst_out <- list()
  hr_var <- data.table::setDT(list(Date = as.Date(nams), hr_variability = hr_var))
  lst_out[["hr_var_data"]] <- hr_var

  if (ggplot_hr_var) {
    plt <- ggplot2::ggplot(hr_var, ggplot2::aes(x = Date, y = hr_variability)) +
      ggplot2::geom_line(linetype = "dashed", linewidth = 1, color = "purple") +
      ggplot2::coord_cartesian(ylim = c(min(hr_var$hr_variability) - 1, max(hr_var$hr_variability) + 1.0)) +
      ggplot2::scale_x_date(date_breaks = "1 day") +
      ggplot2::ylab("heart rate var.") +
      ggplot2::xlab("Date") +
      ggplot2::ggtitle("Heart Rate Variability (root mean square of successive differences) per minute") +
      ggplot2::labs(color = "Heart Rate Variability (during sleep") +
      ggplot2::geom_point(color = "green", size = 3) +
      ggplot2::geom_text(ggplot2::aes(label = round(hr_var$hr_variability, 3), fontface = 2), color = "maroon", size = 4, vjust = -2) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 16, hjust = 0.5, face = "bold", colour = "blue"),
        axis.title.x = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
        axis.title.y = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
        axis.text.x = ggplot2::element_text(size = 12, face = "bold", colour = "black", angle = angle_x_axis, vjust = 1, hjust = 1),
        axis.text.y = ggplot2::element_text(size = 12, face = "bold", colour = "black")
      )

    lst_out[["hr_var_plot"]] <- plt
  }

  return(lst_out)
}



#' The sleep levels of all sleep records of a pre-downloaded sleep response
#'
#' @param sleep_data the parsed JSON response of the Fitbit 'Get Sleep Log by Date' endpoint, either as nested lists (for instance \code{jsonlite::fromJSON(txt, simplifyVector = FALSE)}) or with data.frames (\code{jsonlite::fromJSON(txt)})
#' @return a list with one data.frame (columns 'dateTime', 'level' and 'seconds') for each sleep record that includes levels, sorted by the begin of the sleep
#'
#' @importFrom lubridate ymd_hms
#'
#' @keywords internal

sleep_records <- function(sleep_data) {
  recs <- sleep_data$sleep
  if (length(recs) == 0) {
    return(list())
  }

  if (is.data.frame(recs)) { # the response was parsed to data.frames: one row for each sleep record
    lst_levels <- recs$levels$data
  } else {
    lst_levels <- lapply(recs, function(x) x$levels$data)
  }

  out <- list()
  for (lev in lst_levels) {
    if (length(lev) == 0) next
    if (is.data.frame(lev)) {
      if (nrow(lev) == 0) next
      sleep <- data.frame(dateTime = as.character(lev$dateTime), level = as.character(lev$level), seconds = as.character(lev$seconds), stringsAsFactors = F)
    } else {
      sleep <- lapply(lev, function(x) unlist(x)[c("dateTime", "level", "seconds")])
      sleep <- data.frame(do.call(rbind, sleep), stringsAsFactors = F)
      colnames(sleep) <- c("dateTime", "level", "seconds")
    }
    sleep$dateTime <- lubridate::ymd_hms(sleep$dateTime)
    sleep$seconds <- as.numeric(sleep$seconds)
    out[[length(out) + 1]] <- sleep
  }

  if (length(out) > 1) {
    out <- out[order(vapply(out, function(x) as.numeric(min(x$dateTime)), numeric(1)))]
  }
  return(out)
}


#' Sleep Data of single day
#'
#' @param sleep_data a list object containing the pre-downloaded sleep data for the specified date. This is the parsed
#'   JSON response from the Fitbit sleep endpoint (e.g. \code{jsonlite::fromJSON()} on the API response for
#'   \code{/1.2/user/[user-id]/sleep/date/[date]/[date].json}). The list must have a \code{$sleep} element.
#'   Both forms of the parsed response are accepted: nested lists (\code{jsonlite::fromJSON(txt, simplifyVector = FALSE)})
#'   and data.frames (\code{jsonlite::fromJSON(txt)}). All sleep records of the date are used (for instance the night
#'   sleep and a nap), up to version 1.0.8 only the first one was used. The 'sleep_input.RDS' file of the
#'   'tests_vignette_rds' directory of the package includes a sample input.
#' @param date a character string specifying the Date for which the sleep data should be returned. For instance, the date '2021-12-31' where the input order is 'year-month-day'
#' @param ggplot_color_palette a character string specifying the color palette to be used. For a full list of palettes used in the ggplot see:  https://pmassicotte.github.io/paletteer_gallery/ The following color-palettes were tested and work well: "rcartocolor::Purp", "rcartocolor::Teal"
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return an object of class list
#'
#' @export
#'
#' @importFrom glue glue
#' @importFrom lubridate ymd_hms seconds wday
#' @importFrom data.table setDT rbindlist
#' @importFrom paletteer scale_color_paletteer_d
#' @import ggplot2
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # 'sleep_data_day' is the parsed JSON list for a single date from the Fitbit sleep endpoint
#' # (here the first date of the sample input of the package)
#'
#' file_sleep <- system.file("tests_vignette_rds", "sleep_input.RDS", package = "fitbitViz")
#' sleep_data_list <- readRDS(file_sleep)
#' sleep_data_day <- sleep_data_list[["2021-03-09"]]
#'
#' lst_out <- sleep_single_day(
#'   sleep_data = sleep_data_day,
#'   date = "2021-03-09",
#'   ggplot_color_palette = "ggsci::blue_material",
#'   verbose = TRUE
#' )
#' str(lst_out)
#' }
sleep_single_day <- function(sleep_data,
                             date = "2021-03-09",
                             ggplot_color_palette = "ggsci::blue_material",
                             verbose = FALSE) {
  if (verbose) t_start <- proc.time()

  sleep_recs <- sleep_records(sleep_data)

  if (length(sleep_recs) == 0) {
    lst_dat <- list(
      init_data = NULL,
      grouped_data = NULL,
      level_accum = NULL,
      plt = NULL
    )
  } else {
    if (verbose) cat(glue::glue("The sleep-time of {length(sleep_recs)} sleep record(s) will be transformed ..."), "\n")
    lst_dtbl <- lst_dtbl_group <- list()
    idx_row <- idx_group <- 0

    for (sleep in sleep_recs) { # all sleep records of the day (for instance the night sleep and a nap)

      for (ROW_outer in 1:nrow(sleep)) {
        iter_row <- sleep[ROW_outer, , drop = F]
        iter_row_begin <- iter_row$dateTime + lubridate::seconds(iter_row$seconds) # Initially I subtracted 1 second in this line so that it can serve as the end of the duration BUT then the levels are not connected

        iter_dat <- data.table::setDT(list(
          dateTime_start = iter_row$dateTime,
          level_start = iter_row$level,
          dateTime_end = iter_row_begin,
          level_end = iter_row$level,
          seconds = lubridate::seconds(iter_row$seconds)
        ))
        idx_row <- idx_row + 1
        lst_dtbl[[idx_row]] <- iter_dat
      }

      if (nrow(sleep) > 1) { # a sleep record with a single level has no changes of the level to connect
        for (ROW in 1:(nrow(sleep) - 1)) {
          iter_row <- sleep[ROW, , drop = F]
          iter_row$dateTime_end <- iter_row$dateTime + lubridate::seconds(iter_row$seconds)
          iter_row$level_end <- iter_row$level
          COLNAMS <- colnames(iter_row)

          iter_row_next <- sleep[ROW + 1, , drop = F]
          iter_row_next$dateTime_end <- iter_row_next$dateTime + lubridate::seconds(iter_row_next$seconds)
          iter_row_next$level_end <- iter_row_next$level
          colnames(iter_row_next) <- c("dateTime_end", "level", "seconds", "dateTime", "level_end")
          iter_row_next <- iter_row_next[, COLNAMS]

          idx_group <- idx_group + 1
          iter_row$seconds <- NULL
          iter_row$GROUP <- as.character(idx_group)

          iter_row_next$seconds <- NULL
          iter_row_next$GROUP <- as.character(idx_group)

          dat_iter <- data.table::rbindlist(list(iter_row, iter_row_next))
          colnames(dat_iter) <- c("dateTime_start", "level_start", "dateTime_end", "level_end", "GROUP")

          lst_dtbl_group[[idx_group]] <- dat_iter
        }
      }
    }

    lst_dtbl <- data.table::rbindlist(lst_dtbl)

    if (verbose) cat("Groups for the sleep-time will be created ...\n")
    if (length(lst_dtbl_group) > 0) {
      lst_dtbl_group <- data.table::rbindlist(lst_dtbl_group)
    } else {
      lst_dtbl_group <- data.table::data.table(
        dateTime_start = lst_dtbl$dateTime_start[0], level_start = character(0),
        dateTime_end = lst_dtbl$dateTime_start[0], level_end = character(0), GROUP = character(0)
      )
    }

    if (verbose) cat(glue::glue("The 'ggplot' for day '{date}' will be created ..."), "\n")

    plt <- ggplot2::ggplot(lst_dtbl, ggplot2::aes(
      x = dateTime_end,
      y = level_end,
      xend = dateTime_start,
      yend = level_start,
      group = level_start,
      colour = level_start
    )) +
      ggplot2::geom_segment(linewidth = 2, ggplot2::aes(colour = level_end))

    if (nrow(lst_dtbl_group) > 0) {
      plt <- plt +
        ggplot2::geom_line(data = lst_dtbl_group, ggplot2::aes(group = GROUP), linewidth = 2)
    }

    plt <- plt +
      paletteer::scale_color_paletteer_d(ggplot_color_palette, direction = -1) +
      ggplot2::ggtitle(glue::glue("Sleep value at {date} ( '{as.character(lubridate::wday(date, label = TRUE))}' )")) +
      ggplot2::scale_x_datetime(date_breaks = "30 min", date_labels = "%H:%M") +
      ggplot2::ylab(glue::glue("Sleep Level")) +
      ggplot2::xlab("Time") +
      ggplot2::labs(color = "Sleep Level") +
      ggplot2::theme(
        plot.title = ggplot2::element_text(hjust = 0.5, face = "bold", colour = "dark green"),
        axis.title.x = ggplot2::element_text(size = 10, face = "bold", colour = "dark green"),
        axis.title.y = ggplot2::element_text(size = 10, face = "bold", colour = "dark green"),
        axis.text.x = ggplot2::element_text(size = 10, face = "bold", colour = "black", angle = 30, vjust = 1.0, hjust = 1.0),
        axis.text.y = ggplot2::element_text(size = 10, face = "bold", colour = "black")
      )

    cols_accum <- c("level_start", "seconds")
    level_accum <- lst_dtbl[, ..cols_accum]
    level_accum <- level_accum[, lapply(.SD, sum), by = "level_start"]
    level_accum$percent <- round((level_accum$seconds / sum(level_accum$seconds)) * 100.0, 2)
    level_accum$Date <- as.Date(rep(date, nrow(level_accum)))
    level_accum$weekday <- lubridate::wday(level_accum$Date, label = T, abbr = T)

    lst_dat <- list(
      init_data = lst_dtbl,
      grouped_data = lst_dtbl_group,
      level_accum = level_accum,
      plt = plt
    )
  }

  if (verbose) compute_elapsed_time(t_start)

  return(lst_dat)
}



#' sleep data heatmap
#'
#' @param level_data a data.table specifying the input level data
#' @param angle_x_axis a float number specifying the angle of the x-axis text of the output ggplot
#' @return a plot object of class ggplot2
#'
#' @importFrom viridis scale_fill_viridis
#' @importFrom ggthemes theme_tufte
#' @import ggplot2
#'
#' @keywords internal

sleep_heatmap <- function(level_data,
                          angle_x_axis = 0) {
  level_data <- data.table::copy(data.table::as.data.table(level_data))
  level_data$seconds <- as.numeric(level_data$seconds) # the 'seconds' and 'percent' columns are of class 'Period' (lubridate), which 'ggplot2' (>= 4.0.0) can not map to an aesthetic
  level_data$percent <- as.numeric(level_data$percent)

  y_labels <- sort(unique(as.character(level_data$level_start))) # one colour for each label of the y-axis, in the order of the labels
  y_colours <- as.character(level_data$colour_y_axis)[match(y_labels, as.character(level_data$level_start))]
  if (length(y_colours) == 0) y_colours <- "black"

  cols_breaks <- c("Date", "weekday")
  dat_lev_breaks <- level_data[, ..cols_breaks]
  dat_lev_breaks <- dat_lev_breaks[, .(weekday = unique(weekday)), by = "Date"]
  dat_lev_breaks <- dat_lev_breaks[order(dat_lev_breaks$Date, decreasing = F), ]

  plt <- ggplot2::ggplot(data = level_data, ggplot2::aes(x = Date, y = level_start)) +
    ggplot2::geom_tile(ggplot2::aes(fill = percent)) +
    ggplot2::coord_equal(ratio = 1) +
    viridis::scale_fill_viridis(option = "magma", limits = c(0.0, 100.0), breaks = round(seq(0.0, 100.0, by = 10))) +
    ggthemes::theme_tufte(base_family = "Helvetica") +
    ggplot2::geom_text(ggplot2::aes(label = glue::glue("min: {round(as.integer(level_data$seconds) / 60.0, 1)} \n ({round(as.numeric(level_data$percent), 2)}%)"), fontface = 2), color = "yellow", size = 4) + # fontface:  2 (bold), 3 (italic), 4 (bold.italic)
    ggplot2::scale_x_date(breaks = dat_lev_breaks$Date, labels = scales::date_format("%Y-%m-%d"), sec.axis = ggplot2::dup_axis(labels = dat_lev_breaks$weekday)) +
    ggplot2::ylab("Level") +
    ggplot2::ggtitle("Sleep Level Heatmap (Minutes & Percentage of sleep)") +
    ggplot2::theme(
      strip.placement = "outside",
      plot.title = ggplot2::element_text(size = 16, hjust = 0.5, face = "bold", colour = "blue"),
      axis.title.x = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
      axis.title.y = ggplot2::element_text(size = 12, face = "bold", colour = "blue"),
      axis.text.x = ggplot2::element_text(size = 12, face = "bold", colour = "black", angle = angle_x_axis, vjust = 1.0, hjust = 1.0),
      axis.text.y = suppressWarnings(ggplot2::element_text(size = 12, face = "bold", colour = y_colours))
    )
  return(plt)
}


#' Sleep Data Time Series
#'
#' @param sleep_data_list a named list of pre-downloaded sleep data, one element per day. Names must be dates in
#'   "YYYY-MM-DD" format. Each element is the parsed JSON response from the Fitbit sleep endpoint for that date
#'   (the same structure as the \code{sleep_data} parameter of \code{sleep_single_day()}).
#' @param ggplot_color_palette a character string specifying the color palette to be used. For a full list of palettes used in the ggplot see:  https://pmassicotte.github.io/paletteer_gallery/ The following color-palettes were tested and work well: "rcartocolor::Purp", "rcartocolor::Teal"
#' @param ggplot_ncol either NULL or an integer specifying the number of columns of the output ggplot
#' @param ggplot_nrow either NULL or an integer specifying the number of rows of the output ggplot
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return an object of class list
#'
#' @export
#'
#' @importFrom glue glue
#' @importFrom data.table rbindlist
#' @importFrom patchwork wrap_plots
#' @importFrom paletteer paletteer_c
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # 'sleep_data_list' is a named list (names = dates "YYYY-MM-DD")
#' # of parsed Fitbit sleep endpoint responses (here the sample input
#' # of the package)
#'
#' file_sleep <- system.file("tests_vignette_rds", "sleep_input.RDS", package = "fitbitViz")
#' sleep_data_list <- readRDS(file_sleep)
#'
#' sleep_ts <- sleep_time_series(
#'   sleep_data_list = sleep_data_list,
#'   ggplot_color_palette = "ggsci::blue_material",
#'   verbose = TRUE
#' )
#'
#' sleep_ts$plt_lev_segments
#' sleep_ts$plt_lev_heatmap
#' sleep_ts$heatmap_data
#'
#'
#' # ...........................................
#' # (option to) save the ggplot to a .png file
#' # ...........................................
#'
#' png_file <- tempfile(fileext = ".png")
#'
#' ggplot2::ggsave(
#'   filename = png_file,
#'   plot = sleep_ts$plt_lev_segments,
#'   device = "png",
#'   scale = 1,
#'   width = 35,
#'   height = 25,
#'   limitsize = TRUE
#' )
#' }
sleep_time_series <- function(sleep_data_list,
                              ggplot_color_palette = "ggsci::blue_material",
                              ggplot_ncol = NULL,
                              ggplot_nrow = NULL,
                              verbose = FALSE) {
  if (verbose) t_start <- proc.time()
  seq_dates <- names(sleep_data_list)

  sleep_intraday_plt <- level_accum_lst <- list()

  for (idx in 1:length(seq_dates)) {
    if (verbose) {
      cat("-----------------------------------------\n")
      cat(glue::glue("Day:  '{seq_dates[idx]}'  will be processed ..."), "\n")
    }

    sleep_ggplt <- sleep_single_day(
      sleep_data = sleep_data_list[[seq_dates[idx]]],
      date = seq_dates[idx],
      ggplot_color_palette = ggplot_color_palette,
      verbose = FALSE
    ) # disable verbose

    sleep_intraday_plt[[idx]] <- sleep_ggplt$plt
    level_accum_lst[[idx]] <- sleep_ggplt$level_accum
  }

  idx_not_null <- as.vector(unlist(lapply(level_accum_lst, function(x) !is.null(x))))
  level_accum_lst <- level_accum_lst[idx_not_null]
  if (length(level_accum_lst) == 0) stop("It seems that after removing the NULL sublists there are no remaining data available!", call. = F)

  if (verbose) cat("The sleep data heatmap will be added ...\n")
  level_accum_lst <- data.table::rbindlist(level_accum_lst)

  if (verbose) cat("Assign color to the y-axis labels ..\n")
  unq_labs <- sort(unique(level_accum_lst$level_start))
  pal_y_axis <- paletteer::paletteer_c(palette = "grDevices::Blues 3", n = length(unq_labs) + 2, direction = 1)
  pal_y_axis <- as.character(pal_y_axis)[3:length(pal_y_axis)]
  level_accum_lst$colour_y_axis <- as.factor(pal_y_axis[match(level_accum_lst$level_start, unq_labs)])

  if (verbose) cat("Create the sleep heatmap ..\n")
  heat_map <- sleep_heatmap(level_data = level_accum_lst, angle_x_axis = 0)

  if (verbose) cat("Wrap all plots into a single one multiplot ...\n")
  plt_all <- patchwork::wrap_plots(sleep_intraday_plt[idx_not_null], # !! remove potential NULL sublists
    ncol = ggplot_ncol,
    nrow = ggplot_nrow
  ) # / heat_map          # although this is feasible it somehow shrinks the maps, therefore return the 'intraday' plots and the 'heatmap' separately

  if (verbose) compute_elapsed_time(t_start)

  return(list(
    plt_lev_segments = plt_all,
    plt_lev_heatmap = heat_map,
    heatmap_data = level_accum_lst
  ))
}





#' The GPS-TCX data as a formated data.table
#'
#' @param tcx_file a character string specifying the path to a TCX file exported from the Fitbit app or website.
#'   TCX (Training Center XML) files can be exported from the Fitbit website under account settings or from the
#'   Fitbit app by sharing a specific activity. The track points of all laps of the file are returned. Track points
#'   without a GPS position (latitude and longitude) are removed. The 'sample_activity.tcx' file of the
#'   'tests_vignette_rds' directory of the package is a small sample file.
#' @param time_zone a character string specifying the time zone parameter ('tz') as is defined in the 'lubridate::ymd_hms()' function
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return either NULL or an object of class data.table
#'
#' @export
#'
#' @importFrom glue glue
#' @importFrom XML xmlParse xmlToList
#' @importFrom data.table data.table
#' @importFrom lubridate ymd_hms
#' @importFrom hms as_hms
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # export the TCX file from the Fitbit website or app for the desired activity
#' # then pass the file path to GPS_TCX_data() (here a small sample file of the package)
#'
#' file_tcx <- system.file("tests_vignette_rds", "sample_activity.tcx", package = "fitbitViz")
#'
#' res_tcx <- GPS_TCX_data(
#'   tcx_file = file_tcx,
#'   time_zone = "Europe/Athens",
#'   verbose = TRUE
#' )
#' str(res_tcx)
#' }
GPS_TCX_data <- function(tcx_file,
                         time_zone = "Europe/Athens",
                         verbose = FALSE) {
  if (verbose) t_start <- proc.time()

  if (!file.exists(tcx_file)) stop(glue::glue("The TCX file '{tcx_file}' does not exist!"), call. = F)

  if (verbose) cat("Use XML to traverse the data ...\n")
  tcx_dat <- XML::xmlParse(tcx_file)
  tcx_lst <- XML::xmlToList(tcx_dat)
  if (length(tcx_lst) == 0) stop("The 'XML::xmlToList()' function returned an emtpy list!", call. = F)

  # all track points of all laps (and tracks) of all activities of the file
  only_named <- function(x, nm) {
    if (!is.list(x) || is.null(names(x))) {
      return(list())
    }
    x[names(x) == nm]
  }
  field <- function(x) {
    if (is.null(x)) {
      return(NA_character_)
    }
    x <- unlist(x)
    if (length(x) == 0) NA_character_ else as.character(x[1])
  }

  dat_tcx <- list()
  for (activity in only_named(tcx_lst$Activities, "Activity")) {
    for (lap in only_named(activity, "Lap")) {
      for (track in only_named(lap, "Track")) {
        dat_tcx <- c(dat_tcx, only_named(track, "Trackpoint"))
      }
    }
  }
  if (length(dat_tcx) == 0) {
    return(NULL)
  }

  # every value is taken by its name, so that a track point without a GPS position or without a heart rate gives a missing value (and not a value of another column)
  dat_tcx_df <- data.table::data.table(
    Time = vapply(dat_tcx, function(x) field(x$Time), character(1)),
    latitude = suppressWarnings(as.numeric(vapply(dat_tcx, function(x) field(x$Position$LatitudeDegrees), character(1)))),
    longitude = suppressWarnings(as.numeric(vapply(dat_tcx, function(x) field(x$Position$LongitudeDegrees), character(1)))),
    AltitudeMeters = suppressWarnings(as.numeric(vapply(dat_tcx, function(x) field(x$AltitudeMeters), character(1)))),
    DistanceMeters = suppressWarnings(as.numeric(vapply(dat_tcx, function(x) field(x$DistanceMeters), character(1)))),
    HeartRate_Bpm = suppressWarnings(as.numeric(vapply(dat_tcx, function(x) field(x$HeartRateBpm$Value), character(1)))),
    stringsAsFactors = F
  )
  if (verbose) cat(glue::glue("The created data.table includes {nrow(dat_tcx_df)} rows and {ncol(dat_tcx_df)} columns"), "\n")

  idx_no_gps <- which(is.na(dat_tcx_df$latitude) | is.na(dat_tcx_df$longitude))
  if (length(idx_no_gps) > 0) {
    if (verbose) cat(glue::glue("{length(idx_no_gps)} track point(s) without a GPS position will be removed ..."), "\n")
    dat_tcx_df <- dat_tcx_df[-idx_no_gps, ]
    if (nrow(dat_tcx_df) == 0) {
      return(NULL)
    }
  }

  if (verbose) cat("The data will be formated and the columns will be renamed ...\n")
  date_time <- suppressMessages(lubridate::ymd_hms(dat_tcx_df$Time, tz = time_zone)) # specify region to get the correct time once converted to 'ymd_hms()' using lubridate  [ the time of the file is either UTC or it includes the difference to UTC ]
  vec_date <- as.Date(date_time, tz = time_zone)
  vec_time <- hms::as_hms(date_time)
  dat_tcx_df$Time <- NULL
  dat_tcx_df$Date <- vec_date
  dat_tcx_df$Time <- vec_time

  if (verbose) compute_elapsed_time(t_start)

  return(dat_tcx_df)
}



#' Create a Leafet map (including information pop-ups)
#'
#' @param dat_gps_tcx this parameter corresponds to the output data.table of the 'GPS_TCX_data()' function
#' @param color_points_column a character string specifying the column of the output data.table ('GPS_TCX_data()' function) that is used in the map-markers. The default value is 'AltitudeMeters' but it can be any column of type numeric
#' @param provider either a character string specifying a leaflet provider (such as 'Esri.WorldImagery') or a direct call to the leaflet provider list (such as leaflet::providers$Esri.WorldImagery). The default value is leaflet::providers$Esri.WorldImagery
#' @param option_viewer either NULL or rstudioapi::viewer. If NULL then the output map will be shown in the web browser
#' @param CRS an integer specifying the Coordinates Reference System. The recommended value for this data is 4326 (which is also the default value)
#' @return a leaflet map of class 'leaflet'
#'
#' @export
#'
#' @importFrom leaflet providers leaflet addProviderTiles colorNumeric fitBounds addLegend
#' @importFrom sf st_as_sf st_set_crs st_bbox
#' @importFrom rstudioapi viewer
#' @importFrom grDevices heat.colors
#' @importFrom glue glue
#' @importFrom leafgl addGlPoints
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # export the TCX file from the Fitbit website or app for the desired activity
#'
#' res_tcx <- GPS_TCX_data(
#'   tcx_file = "/path/to/activity.tcx",
#'   time_zone = "Europe/Athens",
#'   verbose = TRUE
#' )
#' str(res_tcx)
#'
#'
#' # ........................
#' # then visualize the data
#' # ........................
#'
#' res_lft <- leafGL_point_coords(
#'   dat_gps_tcx = res_tcx,
#'   color_points_column = "AltitudeMeters",
#'   provider = leaflet::providers$Esri.WorldImagery,
#'   option_viewer = rstudioapi::viewer,
#'   CRS = 4326
#' )
#' res_lft
#' }
leafGL_point_coords <- function(dat_gps_tcx,
                                color_points_column = "AltitudeMeters",
                                provider = leaflet::providers$Esri.WorldImagery,
                                option_viewer = rstudioapi::viewer,
                                CRS = 4326) {
  # .............................  reset the options on.exit()
  init_options <- options()
  on.exit(options(init_options))
  # .............................

  options(viewer = option_viewer)

  dat_gps_tcx <- sf::st_as_sf(dat_gps_tcx, coords = c("longitude", "latitude")) # create a simple feature from lat, lon
  dat_gps_tcx <- sf::st_set_crs(dat_gps_tcx, CRS)

  bbox_vec <- sf::st_bbox(dat_gps_tcx)
  bbox_vec <- as.vector(bbox_vec)

  lft <- leaflet::leaflet()
  lft <- leaflet::addProviderTiles(map = lft, provider = provider)

  heat_pal <- leaflet::colorNumeric(palette = as.character(grDevices::heat.colors(n = 9, alpha = 1, rev = TRUE)), domain = dat_gps_tcx[[color_points_column]])
  COLOR <- heat_pal(dat_gps_tcx[[color_points_column]])

  popup_info <- sprintf(
    glue::glue("<b>Time: </b>%s<br><b> Altitude: </b>%g<br><b> Distance: </b>%g<br><b> HeartRate_Bpm: </b>%g"),
    dat_gps_tcx$Time,
    round(dat_gps_tcx$AltitudeMeters, 2),
    round(dat_gps_tcx$DistanceMeters, 2),
    dat_gps_tcx$HeartRate_Bpm
  )

  lft <- leafgl::addGlPoints(
    map = lft,
    data = dat_gps_tcx,
    opacity = 1.0,
    fillColor = COLOR,
    popup = popup_info
  )

  def_lft <- leaflet::fitBounds(
    map = lft,
    lng1 = bbox_vec[1],
    lat1 = bbox_vec[2],
    lng2 = bbox_vec[3],
    lat2 = bbox_vec[4]
  )

  def_lft <- leaflet::addLegend(
    map = def_lft,
    pal = heat_pal,
    values = dat_gps_tcx[[color_points_column]],
    opacity = 0.7,
    position = "bottomright",
    title = color_points_column
  )
  return(def_lft)
}



#' Extract the sf-object and raster extent based on a buffer (in meters)
#'
#' @param dat_gps_tcx this parameter corresponds to the output data.table of the 'GPS_TCX_data()' function
#' @param buffer_in_meters an integer value specifying the buffer in meters. The bounding box of the input coordinates (longitudes, latitudes) will be extended by that many meters. The default value is 1000 meters.
#' @param CRS an integer specifying the Coordinates Reference System. The recommended value for this data is 4326 (which is also the default value)
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return an object of class list
#'
#' @details
#'
#' To create the buffer in meters using the 'sf' package I had to transform to another projection as suggested in the following stackoverflow thread, https://stackoverflow.com/a/54754935/8302386. The projection is the UTM zone of the centre of the input coordinates (up to version 1.0.8 it was always EPSG:7801, a projection for Bulgaria, which gave too small buffers far from it, for instance approximately 420 instead of 1000 meters in the southern hemisphere)
#'
#' @export
#'
#' @importFrom glue glue
#' @importFrom raster extent
#' @importFrom data.table data.table
#' @importFrom sf st_as_sf st_bbox st_as_sfc st_transform st_buffer st_centroid st_coordinates
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # export the TCX file from the Fitbit website or app for the desired activity
#'
#' res_tcx <- GPS_TCX_data(
#'   tcx_file = "/path/to/activity.tcx",
#'   time_zone = "Europe/Athens",
#'   verbose = TRUE
#' )
#' str(res_tcx)
#'
#' # ....................................................
#' # then compute the sf-object buffer and raster-extend
#' # ....................................................
#'
#' sf_rst_ext <- extend_AOI_buffer(
#'   dat_gps_tcx = res_tcx,
#'   buffer_in_meters = 1000,
#'   CRS = 4326,
#'   verbose = TRUE
#' )
#' sf_rst_ext
#' }
extend_AOI_buffer <- function(dat_gps_tcx,
                              buffer_in_meters = 1000,
                              CRS = 4326,
                              verbose = FALSE) {
  if (verbose) {
    t_start <- proc.time()
    cat("Convert the data.table to an 'sf' object ...\n")
  }

  dat_gps_tcx <- sf::st_as_sf(dat_gps_tcx, coords = c("longitude", "latitude"), crs = CRS)
  dat_gps_tcx <- sf::st_bbox(dat_gps_tcx)
  dat_gps_tcx <- sf::st_as_sfc(dat_gps_tcx)

  # a projection in meters for the 'dist' parameter of the buffer: the UTM zone of the centre of the area (the previously used EPSG:7801 is a projection for Bulgaria and gave too small buffers far from it)
  aoi_centre <- as.numeric(sf::st_bbox(sf::st_transform(dat_gps_tcx, crs = 4326)))
  aoi_centre <- c((aoi_centre[1] + aoi_centre[3]) / 2, (aoi_centre[2] + aoi_centre[4]) / 2)
  crs_meters <- ifelse(aoi_centre[2] >= 0, 32600, 32700) + (floor((aoi_centre[1] + 180) / 6) %% 60) + 1

  if (verbose) cat(glue::glue("Transform the projection of the 'sf' object from  {CRS}  to {crs_meters} ..."), "\n")
  dat_gps_tcx <- sf::st_transform(dat_gps_tcx, crs = crs_meters)

  if (verbose) cat(glue::glue("Create a buffer of  {buffer_in_meters}  meters using as input the initial sf object ..."), "\n")
  buffer <- sf::st_buffer(dat_gps_tcx,
    dist = buffer_in_meters,
    endCapStyle = "SQUARE"
  )

  if (verbose) cat("Back-tranformation of the projection and computation of the bounding box ...\n")
  buffer_trans <- sf::st_transform(buffer, crs = CRS)
  buf_bbx <- sf::st_bbox(buffer_trans)
  dat_buf_bbx <- sf::st_as_sfc(buf_bbx, crs = CRS)
  # cat(sf::st_as_text(dat_buf_bbx))

  if (verbose) cat("Use the bounding box to extract the raster extent ...\n")
  # ............................................................................  keep this as a reference in case that I switch to terra
  # inp_sf = sf::st_as_sf(x = sf::st_as_sfc(x = buf_bbx))                       # use an 'sf' object as input to 'terra::ext()', otherwise it won't work
  # rst_ext = terra::ext(x = inp_sf)
  # ............................................................................
  rst_ext <- raster::extent(x = buf_bbx)

  if (verbose) cat("Compute the centroid of the sf-buffer object ...\n")
  buf_centr <- suppressWarnings(sf::st_centroid(dat_buf_bbx))
  buf_centr <- sf::st_coordinates(buf_centr)
  buf_centr <- data.table::data.table(buf_centr)
  colnames(buf_centr) <- c("longitude", "latitude")

  lst_out <- list(
    buffer_bbox = buf_bbx,
    sfc_obj = dat_buf_bbx,
    raster_obj_extent = rst_ext,
    centroid_buffer = buf_centr
  )

  if (verbose) compute_elapsed_time(t_start)

  return(lst_out)
}



#' Function to crop the AOI from the downloaded DEM .tif file
#'
#' @param tif_or_vrt_dem_file a valid path to the elevation .tif or .vrt file
#' @param sf_buffer_obj a simple features ('sf') object that will be used to crop the input elevation raster file ('tif_or_vrt_dem_file' parameter)
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return an object of class SpatRaster
#'
#' @export
#'
#' @importFrom terra rast crs vect crop
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # export the TCX file from the Fitbit website or app for the desired activity
#'
#' res_tcx <- GPS_TCX_data(
#'   tcx_file = "/path/to/activity.tcx",
#'   time_zone = "Europe/Athens",
#'   verbose = TRUE
#' )
#' str(res_tcx)
#'
#' # ....................................................
#' # then compute the sf-object buffer and raster-extend
#' # ....................................................
#'
#' sf_rst_ext <- extend_AOI_buffer(
#'   dat_gps_tcx = res_tcx,
#'   buffer_in_meters = 1000,
#'   CRS = 4326,
#'   verbose = TRUE
#' )
#' sf_rst_ext
#'
#' # ...............................................................
#' # Download the Copernicus DEM 30m elevation data because it has
#' # a better resolution, it takes a bit longer to download because
#' # the .tif file size is bigger
#' # ...............................................................
#'
#' dem_dir <- tempdir()
#' # dem_dir
#'
#' dem30 <- CopernicusDEM::aoi_geom_save_tif_matches(
#'   sf_or_file = sf_rst_ext$sfc_obj,
#'   dir_save_tifs = dem_dir,
#'   resolution = 30,
#'   crs_value = 4326,
#'   threads = parallel::detectCores(),
#'   verbose = TRUE
#' )
#'
#' TIF <- list.files(dem_dir, pattern = ".tif", full.names = T)
#' # TIF
#'
#' if (length(TIF) > 1) {
#'   # ....................................................
#'   # create a .VRT file if I have more than 1 .tif files
#'   # ....................................................
#'
#'   file_out <- file.path(dem_dir, "VRT_mosaic_FILE.vrt")
#'
#'   vrt_dem30 <- create_VRT_from_dir(
#'     dir_tifs = dem_dir,
#'     output_path_VRT = file_out,
#'     verbose = TRUE
#'   )
#' }
#'
#' if (length(TIF) == 1) {
#'   # ..................................................
#'   # if I have a single .tif file keep the first index
#'   # ..................................................
#'
#'   file_out <- TIF[1]
#' }
#'
#' raysh_rst <- crop_DEM(
#'   tif_or_vrt_dem_file = file_out,
#'   sf_buffer_obj = sf_rst_ext$sfc_obj,
#'   verbose = TRUE
#' )
#'
#' terra::plot(raysh_rst)
#' }
crop_DEM <- function(tif_or_vrt_dem_file,
                     sf_buffer_obj,
                     verbose = FALSE) {
  if (!file.exists(tif_or_vrt_dem_file)) stop(glue::glue("The  '{tif_or_vrt_dem_file}'  file does not exist or is not a valid one!"), call. = F)

  if (verbose) cat("The raster will be uploaded ...\n")
  rst <- terra::rast(x = tif_or_vrt_dem_file)
  proj_rst <- trimws(terra::crs(x = rst, proj = TRUE), which = "both")

  if (verbose) cat("The 'sf' object will be converted to a spatial vector ...\n")
  vec_crop <- terra::vect(x = sf_buffer_obj)
  proj_vec <- trimws(terra::crs(x = vec_crop, proj = TRUE), which = "both")
  if (proj_rst != proj_vec) warning("The projection of the 'tif_or_vrt_dem_file' is not the same with the 'sf_buffer_obj'!")

  if (verbose) cat("The raster will be cropped ...\n")
  rst_crop <- terra::crop(
    x = rst,
    y = vec_crop,
    snap = "out"
  ) # snap = "in" gives NA's
  return(rst_crop)
}


# ................................................................................ Previous Function [ required more time and memory usage ]
# crop_DEM = function(tif_or_vrt_dem_file,
#                     sf_buffer_obj,
#                     CRS = 4326,
#                     digits = 6,
#                     verbose = FALSE) {
#
#   if (!file.exists(tif_or_vrt_dem_file)) stop(glue::glue("The  '{tif_or_vrt_dem_file}'  file does not exist or is not a valid one!"), call. = F)
#
#   if (verbose) cat("The raster will be red ...\n")
#   rst_elev = raster::raster(tif_or_vrt_dem_file)
#
#   if (verbose) cat("The AOI will be extracted from the raster DEM ...\n")
#   extr_buf = tryCatch(exactextractr::exact_extract(x = rst_elev,
#                                                    y = sf_buffer_obj,
#                                                    fun = function(value, cov_frac) value,
#                                                    progress = F,
#                                                    include_xy = TRUE),
#                       error = function(e) e)
#
#   crs = sp::CRS(glue::glue("+init=epsg:{CRS}"))
#
#   if (verbose) cat("A data.table will be created from the x,y,z vectors ...\n")
#   mt_upd = data.table::setDT(list(x = extr_buf$x,
#                                   y = extr_buf$y,
#                                   z = extr_buf$value))
#   mt_upd = as.matrix(mt_upd)
#   dimnames(mt_upd) = NULL
#
#   if (verbose) cat("A raster will be created from the x,y,z data.table ...\n")
#   rst_upd = raster::rasterFromXYZ(xyz = mt_upd, res = raster::res(rst_elev), crs = crs, digits = digits)
#   return(rst_upd)
# }
# ................................................................................



#' Convert the GPS, TCX data to a LINESTRING
#'
#' @param dat_gps_tcx this parameter corresponds to the output data.table of the 'GPS_TCX_data()' function
#' @param CRS an integer specifying the Coordinates Reference System. The recommended value for this data is 4326 (which is also the default value)
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @param time_split_asc_desc if NULL then the maximum altitude coordinates point will be used as a split point of the route, otherwise the user can give a lubridate 'hours-minutes-seconds' object such as: lubridate::hms('17:05:00'). If the route only ascends or only descends (the split point is at the end or at the begin of the route) then the whole route is returned as a single line and the other line is NULL
#' @return an object of class list
#'
#' @import magrittr
#' @importFrom sf st_as_sf st_combine st_cast
#'
#' @export
#'
#' @details
#'
#' Separate the Ascending and Descending coordinate points into 2 groups and give a different color to the Ascending and Descending routes
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # export the TCX file from the Fitbit website or app for the desired activity
#'
#' res_tcx <- GPS_TCX_data(
#'   tcx_file = "/path/to/activity.tcx",
#'   time_zone = "Europe/Athens",
#'   verbose = TRUE
#' )
#' str(res_tcx)
#'
#'
#' # ..................................................................
#' # By using using the maximum altitude as a split point of the route
#' # ..................................................................
#'
#' linestring_dat_init <- gps_lat_lon_to_LINESTRING(
#'   dat_gps_tcx = res_tcx,
#'   CRS = 4326,
#'   time_split_asc_desc = NULL,
#'   verbose = TRUE
#' )
#'
#' # .................................................................
#' # By using a customized split of the route (ascending, descending)
#' # .................................................................
#'
#' linestring_dat_lubr <- gps_lat_lon_to_LINESTRING(
#'   dat_gps_tcx = res_tcx,
#'   CRS = 4326,
#'   time_split_asc_desc = lubridate::hms("17:05:00"),
#'   verbose = TRUE
#' )
#' }
gps_lat_lon_to_LINESTRING <- function(dat_gps_tcx,
                                      CRS = 4326,
                                      verbose = FALSE,
                                      time_split_asc_desc = NULL) {
  dat_gps_tcx <- dat_gps_tcx[order(dat_gps_tcx$Time, decreasing = F), ] #  sort by time in case that rows are not already sorted

  if (is.null(time_split_asc_desc)) {
    idx_max <- which.max(dat_gps_tcx$AltitudeMeters)
  } else {
    idx_max <- which(dat_gps_tcx$Time >= time_split_asc_desc) # find the observations that have a time greater or equal to the input parameter 'time_split_asc_desc'
    idx_max <- idx_max[1] # and then set as the split index the first observation of the extracted indices
  }

  N_ROWS <- nrow(dat_gps_tcx)
  if (N_ROWS < 2) stop("The 'dat_gps_tcx' parameter must include at least 2 rows (GPS points) to create a line!", call. = F)
  if (is.na(idx_max)) idx_max <- N_ROWS # the 'time_split_asc_desc' is later than the last GPS point: the whole route is the ascending part

  if (verbose) {
    min_t <- as.character(dat_gps_tcx$Time[which.min(dat_gps_tcx$Time)])
    max_t <- as.character(dat_gps_tcx$Time[which.max(dat_gps_tcx$Time)])
    spl_t <- as.character(dat_gps_tcx$Time[idx_max])

    cat(glue::glue("The time  '{spl_t}'  was picked as a split point [ with minimum  '{min_t}'  and maximum  '{max_t}'  time ]"), "\n")
  }

  # a line needs at least 2 points: a route that only ascends (the split point is one of the last 2 points) or only descends (the split point is the first point) gives a single line and the other one is NULL
  color_line <- rep("blue", N_ROWS)
  if (idx_max <= 1) {
    color_line <- rep("red", N_ROWS)
  } else if (idx_max < N_ROWS - 1) {
    color_line[(idx_max + 1):N_ROWS] <- "red"
  }

  dat_gps_tcx$color_line <- color_line
  dat_gps_tcx <- split(dat_gps_tcx, by = "color_line")

  dat_line_str_ASC <- dat_line_str_DESC <- NULL

  if (!is.null(dat_gps_tcx$blue)) {
    dat_line_str_ASC <- sf::st_as_sf(dat_gps_tcx$blue, coords = c("longitude", "latitude"), crs = CRS) %>%
      sf::st_combine() %>%
      sf::st_cast("LINESTRING") # see: https://github.com/r-spatial/sf/issues/321#issuecomment-489045859
  }
  if (!is.null(dat_gps_tcx$red)) {
    dat_line_str_DESC <- sf::st_as_sf(dat_gps_tcx$red, coords = c("longitude", "latitude"), crs = CRS) %>%
      sf::st_combine() %>%
      sf::st_cast("LINESTRING")
  }

  return(list(
    line_ASC = dat_line_str_ASC,
    line_DESC = dat_line_str_DESC
  ))
}



# #........................................................................................ No longer required after the adjustment in the 'rayshader_3d_DEM()' function to accept 'long', 'lat' rather than 'x', 'y'
# #' Find the image (x,y)-coordinates using meshgrids of (lat,lon)-coordinates
# #'
# #' @param longitude a numeric value specifying the longitude
# #' @param latitude a numeric value specifying the latitude
# #' @param buffer_raster an object of class raster
# #' @param buffer_bbox a numeric vector specifying the bounding box
# #' @param distance_metric a character string specifying the distance metric, one of "haversine" "vincenty", "geodesic" or "cheap" (see the 'geodist::geodist()' function of the 'geodist' package)
# #' @param digits an integer value specifying the number of digits
# #' @return an object of class list
# #'
# #' @keywords internal
# #'
# #' @import OpenImageR
# #' @importFrom data.table setDT
# #' @importFrom geodist geodist
# #' @importFrom utils getFromNamespace
# #'
# #' @details
# #'
# #' I've used this workaround to label the rayshader 3d-plot because the 'lat', 'lon' parameters did not work properly
#
# meshgrids_XY_LatLon = function(longitude,
#                                latitude,
#                                buffer_raster,
#                                buffer_bbox,
#                                distance_metric = "vincenty",
#                                digits = 8) {
#
#   #.............................  reset the options on.exit()
#   init_options <- options()
#   on.exit(options(init_options))
#   #.............................
#
#   options(digits = digits)
#
#   DIMS = dim(buffer_raster)[1:2]
#
#   meshgrid_x_openim = utils::getFromNamespace(x = "meshgrid_x", ns = "OpenImageR")
#   meshgrid_y_openim = utils::getFromNamespace(x = "meshgrid_y", ns = "OpenImageR")
#
#   x = meshgrid_x_openim(rows = DIMS[1], cols = DIMS[2]) + 1
#   y = meshgrid_y_openim(rows = DIMS[1], cols = DIMS[2]) + 1
#
#   # grid_lat_lon = HiClimR::grid2D(lon = c(buffer_bbox['xmin'], buffer_bbox['xmax']),
#   #                                lat = c(buffer_bbox['ymin'], buffer_bbox['ymax']))               # it is not required, keep it as a reference
#
#   lon_seq = seq(from = buffer_bbox['xmin'], to = buffer_bbox['xmax'], length.out = DIMS[2])         # computation of longitudes column-wise (you can verify the direction on the web browser consulting a map)
#   lon_seq = lapply(1:DIMS[1], function(x) {
#     lon_seq
#   })
#   lon_seq = do.call(rbind, lon_seq)
#
#   lat_seq = seq(from = buffer_bbox['ymin'], to = buffer_bbox['ymax'], length.out = DIMS[1])         # computation of latitudes row-wise (you can verify the direction on the web browser consulting a map)
#   lat_seq = lapply(1:DIMS[2], function(x) {
#     lat_seq
#   })
#   lat_seq = do.call(cbind, lat_seq)
#
#   seq_mt_coords = data.table::setDT(list(x = as.vector(x),
#                                          y = as.vector(y),
#                                          longitude = as.vector(lon_seq),
#                                          latitude = as.vector(lat_seq)))
#
#   mt_input_coords = matrix(c(longitude, latitude), nrow = 1, ncol = 2)
#
#   dist_coords = suppressMessages(geodist::geodist(x = seq_mt_coords[, 3:4],
#                                                   y = mt_input_coords,
#                                                   paired = FALSE,
#                                                   sequential = FALSE,
#                                                   pad = TRUE,
#                                                   measure = distance_metric))
#
#   idx_min = which.min(dist_coords[, 1])[1]                        # keep the 1st. index in case that more than 1 coordinate pairs are close to the input (lat, lon) pair
#   return(list(coords_row = seq_mt_coords[idx_min, ],
#               dist_meters = dist_coords[idx_min, 1]))
# }
# #........................................................................................



#' Rayshader 3-dimensional using the Copernicus DEM elevation data
#'
#' @param rst_buf this parameter corresponds to the 'sfc_obj' object of the 'extend_AOI_buffer()' function
#' @param rst_ext this parameter corresponds to the 'raster_obj_extent' object of the 'extend_AOI_buffer()' function
#' @param linestring_ASC_DESC If NULL then this parameter will be ignored. Otherwise, it can be an 'sf' object or a named list of length 2 (that corresponds to the output of the 'gps_lat_lon_to_LINESTRING()' function)
#' @param elevation_sample_points if NULL then this parameter will be ignored. Otherwise, it corresponds to a data.table with column names 'latitude', 'longitude' and 'AltitudeMeters'. For instance, it can consist of 3 or 4 rows that will be displayed as vertical lines in the 3-dimensionsal map to visualize sample locations of the route (the latitudes and longitudes must exist in the output data.table of the 'GPS_TCX_data()' function)
#' @param zoom a float number. Lower values increase the 3-dimensional DEM output. The default value is 0.5
#' @param windowsize a numeric vector specifying the window dimensions (x,y) of the output 3-dimensional map. The default vector is c(1600, 1000)
#' @param add_shadow_rescale_original a boolean. If TRUE, then 'hillshade' will be scaled to match the dimensions of 'shadowmap'. See also the 'rayshader::add_shadow()' function for more information.
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return it doesn't return an object but it displays a 3-dimensional 'rayshader' object
#'
#' @export
#'
#' @references
#'
#' https://www.tylermw.com/a-step-by-step-guide-to-making-3d-maps-with-satellite-imagery-in-r/
#'
#' @importFrom sf st_bbox
#' @importFrom glue glue
#' @importFrom raster extent
#'
#' @examples
#' \dontrun{
#'
#' require(fitbitViz)
#'
#' # export the TCX file from the Fitbit website or app for the desired activity
#'
#' res_tcx <- GPS_TCX_data(
#'   tcx_file = "/path/to/activity.tcx",
#'   time_zone = "Europe/Athens",
#'   verbose = TRUE
#' )
#' str(res_tcx)
#'
#' # ....................................................
#' # then compute the sf-object buffer and raster-extend
#' # ....................................................
#'
#' sf_rst_ext <- extend_AOI_buffer(
#'   dat_gps_tcx = res_tcx,
#'   buffer_in_meters = 1000,
#'   CRS = 4326,
#'   verbose = TRUE
#' )
#' sf_rst_ext
#'
#' # ...............................................................
#' # Download the Copernicus DEM 30m elevation data because it has
#' # a better resolution, it takes a bit longer to download because
#' # the .tif file size is bigger
#' # ...............................................................
#'
#' dem_dir <- tempdir()
#' # dem_dir
#'
#' dem30 <- CopernicusDEM::aoi_geom_save_tif_matches(
#'   sf_or_file = sf_rst_ext$sfc_obj,
#'   dir_save_tifs = dem_dir,
#'   resolution = 30,
#'   crs_value = 4326,
#'   threads = parallel::detectCores(),
#'   verbose = TRUE
#' )
#'
#' TIF <- list.files(dem_dir, pattern = ".tif", full.names = T)
#' # TIF
#'
#' if (length(TIF) > 1) {
#'   # ....................................................
#'   # create a .VRT file if I have more than 1 .tif files
#'   # ....................................................
#'
#'   file_out <- file.path(dem_dir, "VRT_mosaic_FILE.vrt")
#'
#'   vrt_dem30 <- create_VRT_from_dir(
#'     dir_tifs = dem_dir,
#'     output_path_VRT = file_out,
#'     verbose = TRUE
#'   )
#' }
#'
#' if (length(TIF) == 1) {
#'   # ..................................................
#'   # if I have a single .tif file keep the first index
#'   # ..................................................
#'
#'   file_out <- TIF[1]
#' }
#'
#' raysh_rst <- crop_DEM(
#'   tif_or_vrt_dem_file = file_out,
#'   sf_buffer_obj = sf_rst_ext$sfc_obj,
#'   verbose = TRUE
#' )
#'
#' # terra::plot(raysh_rst)
#'
#'
#' # ................................................................
#' # create the 'elevation_sample_points' data.table parameter based
#' # on the min., middle  and max. altitude of the 'res_tcx' data
#' # ................................................................
#'
#' idx_3m <- c(
#'   which.min(res_tcx$AltitudeMeters),
#'   as.integer(length(res_tcx$AltitudeMeters) / 2),
#'   which.max(res_tcx$AltitudeMeters)
#' )
#'
#' cols_3m <- c("latitude", "longitude", "AltitudeMeters")
#' dat_3m <- res_tcx[idx_3m, ..cols_3m]
#' # dat_3m
#'
#' # ...............................................................
#' # Split the route in 2 parts based on the maximum altitude value
#' # ...............................................................
#'
#' linestring_dat <- gps_lat_lon_to_LINESTRING(
#'   dat_gps_tcx = res_tcx,
#'   CRS = 4326,
#'   time_split_asc_desc = NULL,
#'   verbose = TRUE
#' )
#'
#' # .....................................................
#' # Conversion of the 'SpatRaster' to a raster object
#' # because the 'rayshader' package accepts only rasters
#' # .....................................................
#'
#' rst_obj <- raster::raster(raysh_rst)
#' raster::projection(rst_obj) <- terra::crs(raysh_rst, proj = TRUE)
#'
#'
#' # .....................................
#' # open the 3-dimensional rayshader map
#' # .....................................
#'
#' ray_out <- rayshader_3d_DEM(
#'   rst_buf = rst_obj,
#'   rst_ext = sf_rst_ext$raster_obj_extent,
#'   linestring_ASC_DESC = linestring_dat,
#'   elevation_sample_points = dat_3m,
#'   zoom = 0.5,
#'   windowsize = c(1600, 1000),
#'   add_shadow_rescale_original = FALSE,
#'   verbose = TRUE
#' )
#' }
rayshader_3d_DEM <- function(rst_buf,
                             rst_ext,
                             linestring_ASC_DESC = NULL,
                             elevation_sample_points = NULL,
                             zoom = 0.5,
                             windowsize = c(1600, 1000),
                             add_shadow_rescale_original = FALSE,
                             verbose = FALSE) {
  if (!requireNamespace("rayshader", quietly = TRUE)) {
    stop("The 'rayshader' package is required for this function. Install it with: install.packages('rayshader')", call. = FALSE)
  }
  elevation_aoi <- rayshader::raster_to_matrix(raster = rst_buf, verbose = verbose)
  rayshade_3d <- rayshader::sphere_shade(heightmap = elevation_aoi, zscale = 0.95, texture = "desert", progbar = verbose)
  rayshade_3d <- rayshader::add_water(hillshade = rayshade_3d, watermap = rayshader::detect_water(elevation_aoi), color = "desert")
  rayshade_3d <- rayshader::add_shadow(hillshade = rayshade_3d, shadowmap = rayshader::ray_shade(elevation_aoi, zscale = 3, maxsearch = 65), max_darken = 0.5, rescale_original = add_shadow_rescale_original)

  if (!is.null(linestring_ASC_DESC)) {
    if (inherits(linestring_ASC_DESC, "list")) {
      if (!all(names(linestring_ASC_DESC) %in% c("line_ASC", "line_DESC"))) stop("The named list must include the 'line_ASC', 'line_DESC' sublists!", call. = F)

      if (!is.null(linestring_ASC_DESC$line_ASC)) rayshade_3d <- rayshader::add_overlay(
        hillshade = rayshade_3d, overlay = rayshader::generate_line_overlay(linestring_ASC_DESC$line_ASC,
          linewidth = 3,
          color = "blue",
          extent = rst_ext,
          heightmap = elevation_aoi
        ),
        alphalayer = 0.8
      )

      if (!is.null(linestring_ASC_DESC$line_DESC)) rayshade_3d <- rayshader::add_overlay(
        hillshade = rayshade_3d, overlay = rayshader::generate_line_overlay(linestring_ASC_DESC$line_DESC,
          linewidth = 3,
          color = "red",
          extent = rst_ext,
          heightmap = elevation_aoi
        ),
        alphalayer = 0.8
      )
    } else if (inherits(linestring_ASC_DESC, c("sfc", "sf"))) {
      rayshade_3d <- rayshader::add_overlay(
        hillshade = rayshade_3d, overlay = rayshader::generate_line_overlay(linestring_ASC_DESC,
          linewidth = 3,
          color = "red",
          extent = rst_ext,
          heightmap = elevation_aoi
        ),
        alphalayer = 0.8
      )
    } else {
      stop("The 'linestring_ASC_DESC' parameter can be either a named list ('line_ASC', 'line_DESC') or an object of 'sf' or 'sfc'!", call. = F)
    }
  }

  rayshade_3d <- tryCatch(rayshader::plot_3d(
    heightmap = elevation_aoi,
    hillshade = rayshade_3d,
    zoom = zoom,
    zscale = 10,
    # fov = 0,
    # theta = 0,
    # phi = 1,
    windowsize = windowsize,
    water = TRUE,
    waterdepth = 0,
    wateralpha = 0.5,
    watercolor = "dodgerblue",
    waterlinecolor = "white",
    waterlinealpha = 0.3,
    verbose = verbose
  ), error = function(e) e)

  if (inherits(rayshade_3d, "error")) stop("The 3-dimensional map could not be created: ", conditionMessage(rayshade_3d), call. = F)

  if (!is.null(elevation_sample_points)) {
    for (ROW in 1:nrow(elevation_sample_points)) {
      # #................................................................................. previous parameters, however 'long', 'lat' and 'altitude' by including the 'extent' works too [ see: https://github.com/tylermorganwall/rayshader/issues/30#issuecomment-640098901 ]
      # label = meshgrids_XY_LatLon(longitude = elevation_sample_points$longitude[ROW],
      #                             latitude = elevation_sample_points$latitude[ROW],
      #                             buffer_raster = rst_buf,
      #                             buffer_bbox = rst_bbx,
      #                             distance_metric = "vincenty",
      #                             digits = 8)
      # #.................................................................................

      rayshader::render_label(
        heightmap = elevation_aoi,
        long = elevation_sample_points$longitude[ROW],
        lat = elevation_sample_points$latitude[ROW],
        altitude = as.integer(elevation_sample_points$AltitudeMeters[ROW]),
        extent = raster::extent(rst_buf),
        zscale = 15,
        # ................................. previous parameters, however 'long', 'lat' and 'altitude' by including the 'extent' works too [ see: https://github.com/tylermorganwall/rayshader/issues/30#issuecomment-640098901 ]
        # x = label$coords_row$x,
        # y = label$coords_row$y,
        # z = as.integer(elevation_sample_points$AltitudeMeters[ROW]),
        # zscale = 50,
        # .................................
        text = as.character(glue::glue("Elevation: {round(elevation_sample_points$AltitudeMeters[ROW], 2)}")),
        textcolor = "darkred",
        linecolor = "darkred",
        textsize = 1.3,
        linewidth = 5
      )
      Sys.sleep(0.5)
    }
  }
}
