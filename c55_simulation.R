# Personal, theoretical investment simulation. Kept separate from the official
# quarterly backtest so user-selected dates never alter published performance.
c55_simulate_pair <- function(data, requested_entry, requested_end, capital=1e6,
                              reselect_quarterly=FALSE, initial_source="recommendation", score_provider,
                              official_provider=NULL, cost=V5_COST, locked_signal=NULL) {
  d <- as.data.frame(data); d$date <- as.Date(d$date)
  d$symbol <- as.character(d$symbol)
  d <- d[!is.na(d$date) & is.finite(d$adjusted) & d$adjusted>0,,drop=FALSE]
  calendar <- sort(unique(d$date[d$symbol=="0050"]))
  entry_signal <- if (is.null(locked_signal)) {
    max(calendar[calendar < as.Date(requested_entry)], na.rm = TRUE)
  } else {
    as.Date(locked_signal)
  }
  if(!is.finite(entry_signal)) stop("進場日前沒有可用的 0050 交易日。")
  eligible <- calendar[calendar > entry_signal]
  if (!length(eligible)) stop("已鎖定配置，等待訊號日之後的首個交易日收盤資料。")
  entry <- min(eligible)
  end <- max(calendar[calendar <= as.Date(requested_end)],na.rm=TRUE)
  if(!is.finite(entry)||!is.finite(end)||end<entry) stop("模擬期間沒有足夠交易日。")
  days <- calendar[calendar>=entry & calendar<=end]
  price_at <- function(day) {
    z<-d[d$date==day,,drop=FALSE]
    v<-z$adjusted;names(v)<-z$symbol;v
  }
  pick_weights <- function(signal_date,kind) {
    if(kind=="official"&&!is.null(official_provider)) {
      w<-official_provider(signal_date)
      if(length(w)>0) return(w)
    }
    score_provider(signal_date,kind)
  }
  initial_buy <- function(w,px,budget) {
    w<-w/sum(w);symbols<-names(w)
    p<-as.numeric(px[symbols]);names(p)<-symbols
    if(any(!is.finite(p)|p<=0))stop("首次建倉缺少有效收盤價。")
    after<-budget
    for(iter in seq_len(60L)) {
      amounts<-w*after
      fees<-vapply(amounts,function(a)v5_cost_one(a,"buy",cost)["total"],numeric(1))
      next_after<-budget-sum(fees)
      if(abs(next_after-after)<1e-7){after<-next_after;break};after<-next_after
    }
    amounts<-w*after
    list(shares=amounts/p,buy=amounts,sell=numeric(),cost=budget-after)
  }
  buy_targets <- function(signal_date,kind) {
    w<-pick_weights(signal_date,kind)
    w<-w[is.finite(w)&w>0]
    if(!length(w)||sum(w)<=0) stop(paste0("",signal_date," 無可用的 0010 配置。"))
    w/sum(w)
  }
  # 0010 uses only prior-date information and is executed at the next close.
  first_w<-buy_targets(entry_signal,initial_source)
  bench_w<-c("0050"=1)
  shares<-numeric();cash<-0;bench_shares<-0;bench_cash<-0
  trades<-list();rows<-list();trade_n<-0L;cum_cost<-0
  quarter_key<-function(day)paste0(format(day,"%Y"),"Q",(as.integer(format(day,"%m"))-1L)%/%3L+1L)
  prev_q<-quarter_key(entry)
  for(i in seq_along(days)) {
    day<-days[i];px<-price_at(day)
    q<-quarter_key(day)
    rebalance_now<-i>1L&&isTRUE(reselect_quarterly)&&q!=prev_q
    execute<-i==1L||rebalance_now
    if(execute) {
      signal_date<-if(i==1L)entry_signal else days[i-1L]
      w<-if(i==1L)first_w else buy_targets(signal_date,"recommendation")
      need<-names(w)
      if(!all(need%in%names(px))||any(!is.finite(px[need])|px[need]<=0))
        stop(paste0("",day," 缺少建倉股票成交日價格。"))
      tr<-if(i==1L)initial_buy(w,px,capital) else v48_trade_at_close(shares,w,px,cost)
      shares<-tr$shares;cash<-0
      trade_n<-trade_n+1L;cum_cost<-cum_cost+tr$cost
      trades[[trade_n]]<-data.frame(日期=day,訊號日期=signal_date,標的="0010",
        買入金額=sum(tr$buy),賣出金額=sum(tr$sell),交易成本=tr$cost,
        名單=paste(names(w),collapse="、"),stringsAsFactors=FALSE)
      # The benchmark is bought on the same first execution date and then held.
      if(i==1L) {
        bt<-initial_buy(bench_w,px,capital)
        bench_shares<-unname(bt$shares["0050"]);bench_cash<-0
        trade_n<-trade_n+1L;cum_cost<-cum_cost+bt$cost
        trades[[trade_n]]<-data.frame(日期=day,訊號日期=signal_date,標的="0050基準",
          買入金額=sum(bt$buy),賣出金額=sum(bt$sell),交易成本=bt$cost,
          名單="0050",stringsAsFactors=FALSE)
      }
    }
    held<-names(shares)
    bad<-held[!held%in%names(px)|!is.finite(px[held])|px[held]<=0]
    if(length(bad)) stop(paste0("",day," 持股缺價：",paste(bad,collapse=", ")))
    nav<-sum(shares*px[held])+cash
    bpx<-unname(px["0050"])
    if(!is.finite(bpx)||bpx<=0) stop(paste0("",day," 缺少 0050 基準價格。"))
    bnav<-bench_shares*bpx+bench_cash
    weights<-if(nav>0) shares*px[held]/nav else numeric()
    rows[[i]]<-data.frame(date=day,portfolio_nav=nav,benchmark_nav=bnav,
      cash=cash,holdings=paste(names(weights),collapse="、"),
      weights=paste(sprintf("%s=%.4f",names(weights),weights),collapse=";"),
      transaction_cost=cum_cost,stringsAsFactors=FALSE)
    prev_q<-q
  }
  curve<-do.call(rbind,rows)
  curve$cumulative_return<-curve$portfolio_nav/as.numeric(capital)-1
  curve$benchmark_return<-curve$benchmark_nav/as.numeric(capital)-1
  curve$excess_return<-curve$cumulative_return-curve$benchmark_return
  curve$drawdown<-curve$portfolio_nav/cummax(curve$portfolio_nav)-1
  list(entry_signal=entry_signal,entry_date=entry,end_date=end,curve=curve,
       trades=do.call(rbind,trades),max_drawdown=min(curve$drawdown),
       total_cost=cum_cost,capital=as.numeric(capital))
}
