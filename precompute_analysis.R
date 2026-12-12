# Run the same default calculations as the dashboard after updating prices.
options(shiny.testmode = TRUE, c55.batch_precompute = TRUE)
app <- source("app.R", encoding = "UTF-8")$value
shiny::testServer(app, {
  version <- analysis_version()
  results <- list()
  if (identical(Sys.getenv("C55_PRECOMPUTE_FIGURES_ONLY"), "1")) {
    existing <- readRDS(c55_cache_path)
    stopifnot(identical(existing$version$data, version$data),
              identical(existing$version$membership, version$membership),
              identical(existing$version$model[-1L], version$model[-1L]))
    results <- existing$results
  } else {
    for (name in names(c55_batch_jobs)) {
      message("Precomputing ", name)
      job <- c55_batch_jobs[[name]]
      result <- job$run()
      if (is.null(result)) stop("No result for ", name)
      results[[analysis_key(name, job$settings())]] <- result
    }
  }
  # Pre-warm both selectors so switching periods needs no interactive fit.
  for (window in c(500L, 1500L)) {
    session$setInputs(g21_all_window = window, g10_window = window)
    for (name in c("g10_store","v5_gall")) {
      job <- c55_batch_jobs[[name]]
      stopifnot(identical(job$settings(),window))
      key <- analysis_key(name,window)
      if (is.null(results[[key]])) results[[key]] <- job$run()
      stopifnot(NROW(results[[key]]) > 0)
    }
  }
  prices <- data()
  prices <- prices[prices$symbol == "0050" & prices$date >= data_max_date - 365 &
                     prices$date <= min(RESEARCH_END_DATE, data_max_date), , drop = FALSE]
  stopifnot(nrow(prices) > 1)
  render_png <- function(chart, width, height) {
    file <- tempfile(fileext = ".png")
    on.exit(unlink(file), add = TRUE)
    grDevices::png(file, width = width * 2, height = height * 2, res = 144)
    tryCatch(print(chart(width, prices, "0050")), finally = grDevices::dev.off())
    readBin(file, "raw", n = file.info(file)$size)
  }
  charts <- list(price_plot = market_price_chart, cumulative_return_plot = market_return_chart)
  results[[analysis_key("market_figures", NULL)]] <- lapply(charts, function(chart) {
    list(mobile = render_png(chart, 390, 400), desktop = render_png(chart, 1000, 500))
  })
  tmp <- tempfile("c55_analysis_", tmpdir = "data")
  saveRDS(list(version = version, results = results), tmp)
  # The temporary file is on the same filesystem, so readers see a complete bundle.
  if (!file.rename(tmp, c55_cache_path) && !file.copy(tmp, c55_cache_path, overwrite = TRUE)) {
    unlink(tmp)
    stop("Could not publish the analysis cache")
  }
  unlink(tmp)
})
