# C55 daily selection snapshot. Run only after a successful stock-data update.
c55_append_daily_snapshot <- function(data_path="data/stock_data.rds",
    snapshot_path="data/daily_selection_snapshots.csv",
    garch_cache_path="data/garch_live_cache.rds") {
  if(!file.exists(data_path)) stop("找不到最新 RDS；不寫入每日選股快照。")
  d<-readRDS(data_path)
  if(!is.data.frame(d)||!all(c("symbol","date","adjusted")%in%names(d)))
    stop("最新行情格式錯誤；不寫入每日選股快照。")
  d$symbol<-as.character(d$symbol)
  d$date<-as.Date(d$date)
  if(!inherits(d$date,"Date")||anyNA(d$date)) stop("最新行情日期無效；不寫入快照。")
  if(is.numeric(d$symbol))d$symbol<-sprintf("%04d",as.integer(d$symbol))
  d$symbol<-ifelse(nchar(d$symbol)<4,paste0(strrep("0",4-nchar(d$symbol)),d$symbol),d$symbol)
  d$adjusted<-suppressWarnings(as.numeric(d$adjusted))
  d<-d[is.finite(d$adjusted)&d$adjusted>0,,drop=FALSE]
  cutoff<-max(d$date,na.rm=TRUE)
  d<-d[d$date<=cutoff,,drop=FALSE]

  # Read only the stock-universe assignment from app.R. This keeps the update
  # job independent from starting a Shiny web server.
  suppressWarnings(Sys.setlocale("LC_CTYPE","Chinese (Traditional)_Taiwan.utf8"))
  app_expr<-parse(file="app.R",keep.source=FALSE,encoding="UTF-8")
  stock_expr<-Filter(function(e)is.call(e)&&identical(e[[1L]],as.name("<-"))&&
    identical(e[[2L]],as.name("stock_info")),as.list(app_expr))
  if(!length(stock_expr))stop("app.R 找不到 stock_info；不寫入每日快照。")
  env<-new.env(parent=globalenv())
  eval(stock_expr[[1L]],envir=env)
  source("garch_model.R",local=env)
  source("v4_score.R",local=env)
  source("v5_backtest.R",local=env)
  si<-env$stock_info
  env$get_stock_name<-function(symbol) {
    i<-match(as.character(symbol),as.character(si$symbol));out<-as.character(symbol)
    out[!is.na(i)]<-si$name[i[!is.na(i)]];out
  }
  env$get_stock_industry<-function(symbol) {
    i<-match(as.character(symbol),as.character(si$symbol));out<-rep("未分類",length(symbol))
    out[!is.na(i)]<-si$industry[i[!is.na(i)]];out
  }
  d<-d[d$symbol%in%as.character(si$symbol),,drop=FALSE]
  cache_env<-new.env(parent=emptyenv())
  gt<-env$v5_garch_snapshot(d,cutoff,cache_env,cache_path=garch_cache_path)
  scored<-env$v4_score_table(d,end_date=cutoff,garch_tbl=gt)
  if(is.null(scored)||nrow(scored)<10L)
    stop("當日通過計分的股票不足 10 檔；不寫入正常配置快照。")
  chosen<-env$v4_pick(scored,10L)
  if(nrow(chosen)<10L)stop("當日無法完成十檔配置；不寫入正常配置快照。")
  w<-env$v4_weights(chosen,scheme="inv_vol",cap=0.20)
  model<-("C55.1-MOM70-RISK30-GARCH63")
  out<-data.frame(data_date=as.character(cutoff),signal_generated_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %Z"),
    symbol=as.character(scored$symbol),name=as.character(scored$name),industry=as.character(scored$industry),
    momentum_score=as.numeric(scored$mom_score),risk_stability_score=as.numeric(scored$risk_score),
    garch_ratio=as.numeric(scored$ratio),garch_forecast_vol=as.numeric(scored$ratio),
    composite_score=as.numeric(scored$p10_smooth),rank=as.integer(scored$rank),
    selected=scored$symbol%in%chosen$symbol,
    suggested_weight=ifelse(scored$symbol%in%names(w),as.numeric(w[match(scored$symbol,names(w))]),0),
    garch_status=gt$status[match(scored$symbol,gt$symbol)],
    model_version=model,data_cutoff=as.character(cutoff),stringsAsFactors=FALSE)
  # forecast_vol is separately retained; garch_ratio remains the score input.
  out$garch_forecast_vol<-gt$forecast_vol[match(out$symbol,gt$symbol)]
  if(file.exists(snapshot_path)) {
    old<-utils::read.csv(snapshot_path,colClasses="character",stringsAsFactors=FALSE,
                          fileEncoding="UTF-8",check.names=FALSE)
    if(all(c("data_date","symbol","model_version")%in%names(old))) {
      old<-old[!(old$data_date==as.character(cutoff)&old$model_version==model&old$symbol%in%out$symbol),,drop=FALSE]
      out<-out[,names(old),drop=FALSE]
      out<-rbind(old,out)
      out<-out[!duplicated(out[c("data_date","symbol","model_version")]),,drop=FALSE]
    } else stop("既有每日快照欄位格式錯誤；不覆蓋檔案。")
  }
  dir.create(dirname(snapshot_path),recursive=TRUE,showWarnings=FALSE)
  tmp<-tempfile("c55_daily_snapshot_",tmpdir=dirname(snapshot_path),fileext=".csv")
  utils::write.csv(out,tmp,row.names=FALSE,fileEncoding="UTF-8",na="")
  if(!file.rename(tmp,snapshot_path)) {if(!file.copy(tmp,snapshot_path,overwrite=TRUE))stop("無法儲存每日快照。");unlink(tmp)}
  message("C55 每日快照已更新：",cutoff,"；候選 ",nrow(scored)," 檔，入選 ",nrow(chosen)," 檔。")
  invisible(out)
}

c55_append_daily_snapshot()
