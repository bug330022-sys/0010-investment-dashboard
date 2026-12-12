# Precompute the official quarterly history after stock-data updates. A valid
# cache lets Posit Connect serve the dashboard without refitting past quarters.
suppressWarnings(Sys.setlocale("LC_CTYPE","Chinese (Traditional)_Taiwan.utf8"))
data_path<-"data/stock_data.rds"
out_path<-"data/c55_backtest_precomputed.rds"
membership_path<-"data/0050_membership_history.csv"
if(!file.exists(data_path))stop("找不到 stock_data.rds")
app_expr<-parse(file="app.R",keep.source=FALSE,encoding="UTF-8")
stock_expr<-Filter(function(e)is.call(e)&&identical(e[[1L]],as.name("<-"))&&
  identical(e[[2L]],as.name("stock_info")),as.list(app_expr))
if(!length(stock_expr))stop("app.R 找不到 stock_info")
env<-new.env(parent=globalenv());eval(stock_expr[[1L]],env)
source("garch_model.R",local=env);source("v4_score.R",local=env)
source("v5_backtest.R",local=env)
si<-env$stock_info
env$get_stock_name<-function(symbol){i<-match(as.character(symbol),as.character(si$symbol));z<-as.character(symbol);z[!is.na(i)]<-si$name[i[!is.na(i)]];z}
env$get_stock_industry<-function(symbol){i<-match(as.character(symbol),as.character(si$symbol));z<-rep("未分類",length(symbol));z[!is.na(i)]<-si$industry[i[!is.na(i)]];z}
input_md5<-unname(tools::md5sum(data_path))
membership_md5<-if(file.exists(membership_path))unname(tools::md5sum(membership_path)) else "missing"
result<-tryCatch(env$v5_backtest_v4(readRDS(data_path),hold=63,n=10,cap=.20,
  capital=1e6,t1=TRUE,garch_cache_path="data/garch_quarter_cache.rds"),
  error=function(e) stop("C55 quarterly precompute failed: ", conditionMessage(e)))
if (is.null(result$quarters) || !nrow(result$quarters)) stop("No completed quarters to publish")
# Run the same engine with one changed scoring coefficient pair only.
prices <- readRDS(data_path)
q <- result$quarters
sweep <- do.call(rbind,lapply(seq(0,100,5),function(m) {
  message("Momentum ",m)
  env$V4_BLEND <- c(mom=m/100,risk=(100-m)/100)
  b <- if(m==70) result else env$v5_backtest_v4(prices,hold=63,n=10,cap=.2,capital=1e6,t1=TRUE,
     garch_cache_path="data/garch_quarter_cache.rds")
  stopifnot(identical(q[,1:3],b$quarters[,1:3]))
  r <- b$daily$log_return10
  with(b$stats,data.frame(動能=m,風險=100-m,年化報酬=ann,年化波動=vol,最大回撤=mdd,
     日CVaR95=-mean(r[r<=quantile(r,.05)]),Sharpe=sharpe,季勝率=win,平均換手=avg_turnover))
}))
env$V4_BLEND <- c(mom=.7,risk=.3)
stopifnot(length(unique(sweep$Sharpe))>1)
tt <- t.test(q$超額)
yr <- format(q$成交日,"%Y")
omit <- do.call(rbind,lapply(c("全期",sort(unique(yr)),"2023、2026"),function(y) {
  a <- q[!yr %in% strsplit(y,"、")[[1]],]
  data.frame(排除年度=if(y=="全期")"無" else y,季數=nrow(a),勝率=mean(a$超額>0),
    策略=prod(1+a$淨報酬)-1,基準=prod(1+a$基準0050)-1)
}))
pools <- vapply(result$official_scores,function(z)sum(z$pass & is.finite(z$p10_smooth)),numeric(1))
stopifnot(length(pools)==nrow(q),all(pools>=10))
result$evidence <- list(sweep=sweep,omit=omit,pools=pools,random=mean(10/pools[is.finite(q$命中率)]),
  paired=c(mean(q$超額),unname(tt$statistic),t.test(q$超額,alternative="greater")$p.value,
  tt$p.value,tt$conf.int),bench_sd=sd(result$daily$log_return50)*sqrt(252),
  bench_sharpe=mean(result$daily$log_return50)/sd(result$daily$log_return50)*sqrt(252))
if(!is.null(result)) {
  payload<-list(schema="C55.2",data_md5=input_md5,membership_md5=membership_md5,
    computed_at=Sys.time(),result=result)
  tmp<-tempfile("c55_backtest_",tmpdir="data",fileext=".rds")
  saveRDS(payload,tmp,compress="xz")
  if(!file.rename(tmp,out_path)){if(!file.copy(tmp,out_path,overwrite=TRUE))stop("無法寫入季度快取");unlink(tmp)}
  message("C55 季度快取完成：",nrow(result$quarters)," 季；GARCH 快取資料列 ",
    if(file.exists("data/garch_quarter_cache.rds"))nrow(readRDS("data/garch_quarter_cache.rds")) else 0L)
}
