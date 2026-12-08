# Cache artifacts must be present before publishing an updated dashboard.
required <- c("data/c55_analysis_precomputed.rds", "data/c55_backtest_precomputed.rds",
  "data/c55_rolling_precomputed.rds")
missing <- required[!file.exists(required)]
if (length(missing)) stop("Missing deployment files: ", paste(missing, collapse = ", "))
# Refresh the file inventory used by Posit Connect Cloud.
path <- "manifest.json"
manifest <- jsonlite::fromJSON(path, simplifyVector = FALSE)
files <- sort(unique(c(names(manifest$files),
  "c55_simulation.R", "c55_daily_snapshot.R",
  list.files("www", recursive = TRUE, full.names = TRUE),
  list.files("data", pattern = "\\.(rds|csv|json)$", full.names = TRUE))))
files <- files[file.exists(files)]
checksums <- tools::md5sum(files)
manifest$files <- setNames(lapply(unname(checksums), function(x) list(checksum = x)), files)
jsonlite::write_json(manifest, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
