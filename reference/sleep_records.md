# The sleep levels of all sleep records of a pre-downloaded sleep response

The sleep levels of all sleep records of a pre-downloaded sleep response

## Usage

``` r
sleep_records(sleep_data)
```

## Arguments

- sleep_data:

  the parsed JSON response of the Fitbit 'Get Sleep Log by Date'
  endpoint, either as nested lists (for instance
  `jsonlite::fromJSON(txt, simplifyVector = FALSE)`) or with data.frames
  (`jsonlite::fromJSON(txt)`)

## Value

a list with one data.frame (columns 'dateTime', 'level' and 'seconds')
for each sleep record that includes levels, sorted by the begin of the
sleep
