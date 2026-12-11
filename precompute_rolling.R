# Evaluate a common set of entry dates offline, once per price snapshot.
app <- source("app.R", encoding = "UTF-8")$value
shiny::testServer(app, {
  prices <- as.data.frame(data())
  dates <- sort(unique(prices$date[prices$symbol == "0050" &
    is.finite(prices$adjusted) & prices$adjusted > 0]))
  starts <- which(!duplicated(paste(format(dates, "%Y"),
    (as.integer(format(dates, "%m")) - 1L) %/% 3L)))
  eligible <- which(seq_along(dates) > 1L & seq_along(dates) + 63L <= length(dates))
  if (!length(eligible)) stop("Too few trading sessions for rolling validation")
  latest_entry <- dates[max(eligible)]
  boundary <- seq(latest_entry, by = "-5 years", length.out = 2L)[2L]
  first <- max(c(min(eligible), eligible[dates[eligible] <= boundary]))
  entries <- eligible[eligible >= first]
  garch <- new.env(parent = emptyenv())
  periods <- c(21L, 42L, 63L)
  schema <- "rolling-v2-quarter-garch"
  forecasts_by_quarter <- new.env(parent = emptyenv())
  forecast_for <- function(signal) {
    # The most recent completed quarter is available before the trade opens.
    candidates <- starts[dates[starts] <= signal]
    anchor <- if (length(candidates) && tail(candidates, 1L) > 1L)
      dates[tail(candidates, 1L) - 1L] else dates[1L]
    key <- as.character(anchor)
    if (is.null(forecasts_by_quarter[[key]])) {
      forecasts_by_quarter[[key]] <- v5_garch_snapshot(prices, anchor, garch, persist = FALSE)
    }
    forecasts_by_quarter[[key]]
  }
  market <- prices[is.finite(prices$adjusted) & prices$adjusted > 0,
    c("date", "symbol", "adjusted"), drop = FALSE]
  market <- market[order(market$date, market$symbol), , drop = FALSE]
  histories <- split(market, market$symbol)
  history_dates <- lapply(histories, function(x) as.numeric(x$date))
  daily <- split(seq_len(nrow(market)), market$date)
  prefix_hash <- character(length(daily))
  previous_hash <- ""
  for (k in seq_along(daily)) {
    day <- market[daily[[k]], , drop = FALSE]
    previous_hash <- digest::digest(list(previous_hash, day$symbol, day$adjusted), algo = "xxhash64")
    prefix_hash[k] <- previous_hash
  }
  names(prefix_hash) <- names(daily)
  evaluate <- function(i) {
    signal <- dates[i - 1L]
    next_start <- starts[starts > i][1L]
    indices <- c(i + periods, next_start)
    weights <- tryCatch({
      available <- do.call(rbind, lapply(seq_along(histories), function(k) {
        last <- findInterval(as.numeric(signal), history_dates[[k]])
        first <- max(1L, last - V4_SCREEN$min_obs + 1L)
        histories[[k]][if (last > 0L) seq.int(first, last) else integer(), , drop = FALSE]
      }))
      forecasts <- forecast_for(signal)
      ranked <- v4_score_table(available, end_date = signal, garch_tbl = forecasts)
      selected <- if (is.null(ranked)) NULL else v4_pick(ranked, 10L)
      if (is.null(selected) || nrow(selected) != 10L) stop("評分資料不足以選出十檔")
      v4_weights(selected, scheme = "inv_vol", cap = .20)
    }, error = identity)
    simulate <- function(j) tryCatch(c55_simulate_pair(
      prices[prices$symbol %in% c("0050", names(weights)) &
        prices$date >= dates[i] & prices$date <= dates[j], , drop = FALSE],
      dates[i], dates[j], score_provider = function(...) weights,
      locked_signal = signal), error = identity)
    longest <- if (!inherits(weights, "error")) simulate(max(indices, na.rm = TRUE)) else weights
    do.call(rbind, lapply(seq_along(indices), function(k) {
      j <- indices[k]
      finish <- dates[j]
      result <- if (is.na(j)) "尚未到期" else if (inherits(weights, "error")) {
        conditionMessage(weights)
      } else {
        run <- if (inherits(longest, "error")) simulate(j) else longest
        if (inherits(run, "error")) conditionMessage(run) else
          run$curve[run$curve$date == finish, , drop = FALSE]
      }
      ok <- is.data.frame(result) && nrow(result) == 1L
      data.frame(進場日 = dates[i], 評分日 = signal, 比較截止日 = finish,
        期間 = c(as.character(periods), "quarter")[k], 持有交易日 = j - i,
        `0010淨報酬` = if (ok) result$cumulative_return else NA_real_,
        `0050淨報酬` = if (ok) result$benchmark_return else NA_real_,
        超額報酬 = if (ok) result$excess_return else NA_real_,
        進場名單 = if (is.numeric(weights)) paste(names(weights), collapse = "、") else "",
        狀態 = if (ok) "完成" else if (is.character(result)) result else "缺少期末估值",
        check.names = FALSE)
    }))
  }
  path <- "data/c55_rolling_precomputed.rds"
  previous <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL) else NULL
  if (!identical(previous$schema, schema)) previous <- NULL
  version <- analysis_version()
  keys <- character(length(entries))
  parts <- lapply(seq_along(entries), function(k) {
    i <- entries[k]
    next_start <- starts[starts > i][1L]
    end <- max(c(i + periods, next_start), na.rm = TRUE)
    # Historical prices and the next rebalance date can change after a data revision.
    keys[k] <<- digest::digest(list(version$model, dates[i], dates[next_start],
      prefix_hash[as.character(dates[end])]), algo = "xxhash64")
    label <- as.character(dates[i])
    old <- if (!is.null(previous)) previous$rows[previous$rows$進場日 == dates[i], , drop = FALSE]
    if (!is.null(old) && nrow(old) == length(periods) + 1L && (identical(previous$version, version) ||
        identical(unname(previous$keys[label]), keys[k]))) return(old)
    if (k == 1L || k %% 100L == 0L) message("Rolling entry ", k, "/", length(entries), ": ", label)
    evaluate(i)
  })
  rows <- do.call(rbind, parts)
  if (!any(rows$狀態 == "完成")) stop("No valid rolling observations")
  names(keys) <- as.character(dates[entries])
  tmp <- tempfile("c55_rolling_", tmpdir = "data")
  saveRDS(list(schema = schema, version = version, rows = rows, keys = keys,
               annual = c55_rolling_yearly(rows)), tmp)
  if (!file.rename(tmp, path) && !file.copy(tmp, path, overwrite = TRUE)) {
    unlink(tmp)
    stop("Could not publish rolling results")
  }
  if (file.exists(tmp)) unlink(tmp)
})
