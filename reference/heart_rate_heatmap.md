# Heart Rate Intraday Heatmap (by extracting the 'min.', 'median' and 'max.' values of the day)

Heart Rate Intraday Heatmap (by extracting the 'min.', 'median' and
'max.' values of the day)

## Usage

``` r
heart_rate_heatmap(heart_rate_intraday_data, angle_x_axis = 0)
```

## Arguments

- heart_rate_intraday_data:

  a list object specifying the intraday heart rate data (this is one of
  the sublists returned from the 'heart_rate_time_series' function)

- angle_x_axis:

  an integer specifying the angle of the x-axis labels. The default
  values is 0 (it can take for instance values such as 45, 90 etc.)

## Value

a plot object of class ggplot2

## Examples

``` r
if (FALSE) { # \dontrun{

require(fitbitViz)

# ..................................................................
# the pre-downloaded heart rate intraday data (here the sample data
# of the package): a named list with one data.table for each date
# ..................................................................

file_heart <- system.file("tests_vignette_rds", "heart_dat.RDS", package = "fitbitViz")
heart_dat <- readRDS(file_heart)

heart_dat <- heart_rate_time_series(
  heart_rate_intraday_list = heart_dat$heart_rate_intraday,
  heart_rate = heart_dat$heart_rate,
  detail_level = "1min",
  ggplot_intraday = TRUE,
  verbose = TRUE
)

# ..........................................
# use the heart-rate-intraday data as input
# to the 'heart_rate_heatmap' function
# ..........................................

hrt_heat <- heart_rate_heatmap(
  heart_rate_intraday_data = heart_dat$heart_rate_intraday,
  angle_x_axis = 0
)
hrt_heat
} # }
```
