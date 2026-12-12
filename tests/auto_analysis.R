# Run from the dashboard root after the scheduled precompute steps.
options(shiny.testmode = TRUE)
app <- source("app.R", encoding = "UTF-8")$value
shiny::testServer(app, {
  session$setInputs(g10_scheme="inv_vol", g10_cap=.20, c53_stats_quarter="all",
                    g21_all_window="1000", g10_window="1000", entry_sample="same",
                    rank_lab_metric="ic", rank_lab_mom_weight=70)
  stopifnot(identical(analysis_bundle()$version,analysis_version()),
            identical(rolling_bundle()$version,analysis_version()))
  official <- v5_bt()$quarters
  stopifnot(nrow(official)>0L,nrow(c53_stats_quarters())==nrow(official),
            !is.null(output$err_grid),!is.null(output$sweep_line),
            !is.null(output$c55_oos_table),!is.null(output$rank_lab_history_table))
  defaults <- g10_store()
  for (n in c(500L,1500L,1000L)) {
    session$setInputs(g21_all_window=as.character(n))
    expected <- precomputed()[[analysis_key("g10_store",n)]]
    stopifnot(NROW(expected)>0,identical(g10_store(),expected),
              !is.null(output$g21_all_status))
    session$setInputs(g10_window=as.character(n))
    diag <- precomputed()[[analysis_key("v5_gall",n)]]
    stopifnot(NROW(diag)>0,identical(v5_gall(),diag),identical(g10_store(),expected))
    if(n!=1000L) stopifnot(!identical(defaults,expected))
    cat("GARCH",n, nrow(expected),nrow(diag),"OK\n")
  }
  session$setInputs(g10_scheme="equal",g10_cap=.2,c53_stats_quarter="recent4")
  stopifnot(all(abs(v4_w()-.1)<1e-6),nrow(c53_stats_quarters())==4L)
  session$setInputs(g10_scheme="inv_vol",g10_cap=.12)
  stopifnot(max(v4_w())<=.120001,identical(official,v5_bt()$quarters))
  # An uncached setting must run automatically once and then be reusable.
  seen <- new.env()
  seen$n <- 0L
  probe <- cached_analysis("test_auto_miss",all_window,function(){
    seen$n <- seen$n+1L
    all_window()
  })
  stopifnot(probe()==1000L)
  session$setInputs(g21_all_window="500")
  stopifnot(probe()==500L)
  session$setInputs(g21_all_window="1000")
  stopifnot(probe()==1000L,seen$n==2L)
  cat("PASS: automatic changes and cache reuse\n")
})
