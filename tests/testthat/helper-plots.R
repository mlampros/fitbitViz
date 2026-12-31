
# draws a plot to a temporary .png file: several problems of a 'ggplot2' object appear only when it is drawn (not when it is created)

draw_plot <- function(plt, width = 900, height = 600) {
  png_file <- tempfile(fileext = ".png")
  on.exit(unlink(png_file))
  grDevices::png(png_file, width = width, height = height)
  res <- tryCatch(
    {
      print(plt)
      NULL
    },
    error = function(e) conditionMessage(e),
    finally = grDevices::dev.off()
  )
  if (!is.null(res)) stop(res, call. = FALSE)
  file.size(png_file)
}

sample_file <- function(name) system.file("tests_vignette_rds", name, package = "fitbitViz")

# the same sleep response as 'jsonlite::fromJSON(txt)' returns it (data.frames instead of nested lists)

sleep_as_data_frames <- function(x) {
  recs <- x$sleep
  lev <- data.frame(row.names = seq_along(recs))
  lev$data <- lapply(recs, function(r) do.call(rbind, lapply(r$levels$data, function(z) as.data.frame(z, stringsAsFactors = FALSE))))
  sl <- data.frame(dateOfSleep = vapply(recs, function(r) r$dateOfSleep, character(1)), stringsAsFactors = FALSE)
  sl$levels <- lev
  list(sleep = sl)
}
