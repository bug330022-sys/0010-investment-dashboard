# Run the same default calculations as the dashboard after updating prices.
options(shiny.testmode = TRUE, c55.batch_precompute = TRUE)
app <- source("app.R", encoding = "UTF-8")$value
shiny::testServer(app, {
  c55_run_all_count(1L)
  version <- analysis_version()
  results <- list()
  for (name in names(c55_batch_jobs)) {
    message("Precomputing ", name)
    job <- c55_batch_jobs[[name]]
    result <- job$run()
    if (is.null(result)) stop("No result for ", name)
    results[[analysis_key(name, job$settings())]] <- result
  }
  tmp <- tempfile("c55_analysis_", tmpdir = "data")
  saveRDS(list(version = version, results = results), tmp)
  # The temporary file is on the same filesystem, so readers see a complete bundle.
  if (!file.rename(tmp, c55_cache_path)) {
    unlink(tmp)
    stop("Could not publish the analysis cache")
  }
})
