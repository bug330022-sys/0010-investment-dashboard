# v40｜經典金融藍＋淺青色標題框：沿用 v38 功能分頁、台股紅漲綠跌；0050 以橘色實線呈現。
# v34｜移除隔日 T+1 預測模組、歷史訊號驗證與讀取快取。
# 保留原有 0010 選股、季度再平衡回測與 GARCH 波動研究；本版不改模型或美編。
# 0010 Investment Research v3.6：Growth 主排名＋防守資訊分離＋白話研究說明＋模型比較驗證
# Connect Cloud auto-publish test
# ============================================================
# 0010 Investment Research
# 第 1 段：資料、共用函數、UI
# ============================================================

library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)

# Fixed light chart theme.
c40_theme_minimal <- function(base_size = 12, base_family = "", ...) {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family, ...) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      legend.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      legend.key = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      plot.title = ggplot2::element_text(colour = "#244E71", face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = "#617B8E"),
      plot.caption = ggplot2::element_text(colour = "#71879A"),
      axis.title = ggplot2::element_text(colour = "#395E78"),
      axis.text = ggplot2::element_text(colour = "#4B6980"),
      panel.grid.major = ggplot2::element_line(colour = "#DCE6EE", linewidth = 0.3),
      panel.grid.minor = ggplot2::element_line(colour = "#ECF1F5", linewidth = 0.25),
      legend.text = ggplot2::element_text(colour = "#345C79"),
      legend.title = ggplot2::element_text(colour = "#395E78"),
      strip.text = ggplot2::element_text(colour = "#355B79"),
      strip.background = ggplot2::element_rect(fill = "#EAF3F9", colour = NA)
    )
}

options(scipen = 999)
source("garch_model.R", local = TRUE)
source("p10_model.R", local = TRUE)
#source("update_data.R", local = TRUE)
source("v4_score.R", local = TRUE)
source("v4_ts.R", local = TRUE)
source("v4_drawdown.R", local = TRUE)
source("v5_backtest.R", local = TRUE)
source("v5_garch_diag.R", local = TRUE)
# ============================================================
# 1. 基本設定
# ============================================================

DATA_FILE <- "data/stock_data.rds"

RESEARCH_START_DATE <- as.Date("2016-01-04")
RESEARCH_END_DATE   <- Sys.Date()

TRADING_DAYS_PER_YEAR <- 252
MAX_SELECTED_STOCKS <- 5
TRADE_UNIT <- 1

# ------------------------------------------------------------
# 全站統一時間尺度
# ------------------------------------------------------------
# 所有統計頁面共用同一套交易日定義，避免不同頁面各自使用不同期間。
ANALYSIS_WINDOWS <- c(
  `1週` = 5,
  `1個月` = 21,
  `3個月` = 63,
  `6個月` = 126,
  `1年` = 252,
  `3年` = 756
)

# 多期間報酬 / 穩定性權重。短期可以反映近期變化，
# 但不讓單一一週行情主導整體結果。
RETURN_PERIOD_WEIGHTS <- c(
  `1週` = 0.05,
  `1個月` = 0.10,
  `3個月` = 0.15,
  `6個月` = 0.20,
  `1年` = 0.25,
  `3年` = 0.25
)

# ------------------------------------------------------------
# 新版主排名：成長分數（Growth Score）
# ------------------------------------------------------------
# 目前是「研究候選設定」，不是宣稱唯一最佳權重。
# 報酬分數負責描述相對強弱；夏普分數補充風險調整後的報酬效率。
GROWTH_WEIGHTS <- c(
  ret = 0.70,
  sharpe = 0.30
)

# 舊版 Composite 保留，只作模型比較與研究歷程對照。
LEGACY_COMPOSITE_WEIGHTS <- c(
  stability = 0.40,
  ret = 0.25,
  risk = 0.20,
  sharpe = 0.15
)

# 主要風險、夏普與「目前狀態」以近 1 年為共同基礎。
SCORING_BASE_DAYS <- ANALYSIS_WINDOWS[["1年"]]

# 歷史模型驗證可用的未來觀察期間。
VALIDATION_FORWARD_WINDOWS <- c(
  `1週` = 5,
  `1個月` = 21,
  `3個月` = 63,
  `6個月` = 126,
  `1年` = 252,
  `2年` = 504,
  `3年` = 756,
  `4年` = 1008,
  `5年` = 1260
)


# ============================================================
# 2. 0050 成分股資料
# ============================================================

stock_info <- data.frame(
  
  symbol = c(
    "2330","2454","2308","2317","3711",
    "2303","2383","3037","2881","2891",
    "1303","3017","2882","2887","2345",
    "2382","2327","2360","2885","2884",
    "2059","2408","6669","2357","2883",
    "2886","3008","2890","3443","3231",
    "2301","2344","2412","3653","2880",
    "2892","3665","1216","4958","6446",
    "7769","2368","2449","2395","5880",
    "8046","2603","4904","3045","6505"
  ),
  
  name = c(
    "台積電","聯發科","台達電","鴻海","日月光投控",
    "聯電","台光電","欣興","富邦金","中信金",
    "南亞","奇鋐","國泰金","台新新光金","智邦",
    "廣達","國巨","致茂","元大金","玉山金",
    "川湖","南亞科","緯穎","華碩","凱基金",
    "兆豐金","大立光","永豐金","創意","緯創",
    "光寶科","華邦電","中華電","健策","華南金",
    "第一金","貿聯-KY","統一","臻鼎-KY","藥華藥",
    "鴻勁","金像電","京元電子","研華","合庫金",
    "南電","長榮","遠傳","台灣大","台塑化"
  ),
  
  industry = c(
    "半導體業","半導體業","電子零組件業","其他電子業","半導體業",
    "半導體業","電子零組件業","電子零組件業","金融保險","金融保險",
    "塑膠工業","電腦及週邊設備業","金融保險","金融保險","通信網路業",
    "電腦及週邊設備業","電子零組件業","其他電子業","金融保險","金融保險",
    "電子零組件業","半導體業","電腦及週邊設備業","電腦及週邊設備業","金融保險",
    "金融保險","其他電子業","金融保險","半導體業","電腦及週邊設備業",
    "電腦及週邊設備業","半導體業","通信網路業","電子零組件業","金融保險",
    "金融保險","其他電子業","食品工業","電子零組件業","生技醫療業",
    "半導體業","電子零組件業","半導體業","電腦及週邊設備業","金融保險",
    "電子零組件業","航運業","通信網路業","通信網路業","油電燃氣業"
  ),
  
  stringsAsFactors = FALSE
)

benchmark_info <- data.frame(
  symbol = "0050",
  name = "元大台灣50",
  industry = "比較基準",
  stringsAsFactors = FALSE
)
# ============================================================
# 產業分類：少於 4 檔的產業合併為「其他」
# ============================================================

industry_count <- table(
  stock_info$industry
)

major_industries <- names(
  industry_count[
    industry_count >= 4
  ]
)

industry_group <- function(x) {
  
  ifelse(
    x %in% major_industries,
    x,
    "其他"
  )
  
}

# ============================================================
# 3. 共用函數
# ============================================================

# ============================================================
# 股票名稱 / 產業 / 顯示標籤
# 支援單一股票，也支援整個向量
# ============================================================

get_stock_name_one <- function(symbol) {
  
  symbol <- as.character(symbol)
  
  if (
    length(symbol) == 0 ||
    is.na(symbol)
  ) {
    return(NA_character_)
  }
  
  if (symbol == "0050") {
    return("元大台灣50")
  }
  
  result <- stock_info$name[
    match(
      symbol,
      stock_info$symbol
    )
  ]
  
  if (
    length(result) == 0 ||
    is.na(result)
  ) {
    return(symbol)
  }
  
  result
}


get_stock_name <- function(symbol) {
  
  vapply(
    as.character(symbol),
    get_stock_name_one,
    character(1)
  )
  
}


get_stock_industry_one <- function(symbol) {
  
  symbol <- as.character(symbol)
  
  if (
    length(symbol) == 0 ||
    is.na(symbol)
  ) {
    return(NA_character_)
  }
  
  if (symbol == "0050") {
    return("比較基準")
  }
  
  result <- stock_info$industry[
    match(
      symbol,
      stock_info$symbol
    )
  ]
  
  if (
    length(result) == 0 ||
    is.na(result)
  ) {
    return("其他")
  }
  
  result
}


get_stock_industry <- function(symbol) {
  
  vapply(
    as.character(symbol),
    get_stock_industry_one,
    character(1)
  )
  
}


get_stock_label <- function(symbol) {
  
  symbol <- as.character(symbol)
  
  paste0(
    get_stock_name(symbol),
    " (",
    symbol,
    ")"
  )
  
}


convert_to_date <- function(x) {
  
  if (inherits(x, "Date")) {
    return(x)
  }
  
  if (inherits(x, "POSIXt")) {
    return(as.Date(x))
  }
  
  if (is.numeric(x)) {
    
    finite_x <- x[is.finite(x)]
    
    if (
      length(finite_x) > 0 &&
      min(finite_x) >= 10000 &&
      max(finite_x) <= 60000
    ) {
      
      return(
        as.Date(
          x,
          origin = "1899-12-30"
        )
      )
    }
  }
  
  as.Date(x)
}


safe_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}


fmt_price <- function(x) {
  ifelse(
    is.finite(x),
    sprintf("%.2f", x),
    "NA"
  )
}


fmt_num <- function(x, digits = 0) {
  
  ifelse(
    is.finite(x),
    formatC(
      x,
      format = "f",
      digits = digits,
      big.mark = ","
    ),
    "NA"
  )
}

fmt_pct <- function(
    x,
    digits = 2,
    show_sign = TRUE
) {
  
  if (show_sign) {
    
    ifelse(
      is.finite(x),
      sprintf(
        paste0("%+.", digits, "f%%"),
        x * 100
      ),
      "NA"
    )
    
  } else {
    
    ifelse(
      is.finite(x),
      sprintf(
        paste0("%.", digits, "f%%"),
        x * 100
      ),
      "NA"
    )
  }
}


annualized_return <- function(
    start_value,
    end_value,
    trading_days
) {
  
  if (
    !is.finite(start_value) ||
    !is.finite(end_value) ||
    start_value <= 0 ||
    end_value <= 0 ||
    trading_days <= 1
  ) {
    
    return(NA_real_)
  }
  
  (
    end_value / start_value
  ) ^ (
    TRADING_DAYS_PER_YEAR /
      trading_days
  ) - 1
}


drawdown_value <- function(x) {
  
  x <- as.numeric(x)
  
  high <- cummax(x)
  
  x / high - 1
}


nearest_date <- function(
    dates,
    target
) {
  
  dates <- sort(unique(as.Date(dates)))
  target <- as.Date(target)
  
  if (
    length(dates) == 0 ||
    is.na(target)
  ) {
    return(NA)
  }
  
  dates[
    which.min(
      abs(
        as.numeric(dates - target)
      )
    )
  ]
}



# ============================================================
# 3-1. 統計評分與風險共用函數（融合版新增）
# ============================================================

# 條件風險值（CVaR / Expected Shortfall）
# alpha = 0.95 代表觀察最差 5% 日對數報酬的平均值。
cvar_value <- function(x, alpha = 0.95) {
  x <- x[is.finite(x)]
  if (length(x) < 20) return(NA_real_)
  cutoff <- as.numeric(
    quantile(
      x,
      probs = 1 - alpha,
      na.rm = TRUE,
      names = FALSE,
      type = 7
    )
  )
  tail_x <- x[x <= cutoff]
  if (length(tail_x) == 0) return(NA_real_)
  mean(tail_x, na.rm = TRUE)
}

# 將橫斷面指標轉成 0–100 分。
# higher_better = TRUE：數值越大分數越高。
# higher_better = FALSE：數值越小分數越高。
cross_section_score <- function(x, higher_better = TRUE) {
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)
  n_ok <- sum(ok)
  if (n_ok == 0) return(out)
  if (n_ok == 1) {
    out[ok] <- 50
    return(out)
  }
  r <- rank(x[ok], ties.method = "average")
  s <- (r - 1) / (n_ok - 1) * 100
  if (!higher_better) s <- 100 - s
  out[ok] <- s
  out
}

# 平均輪廓係數，不額外依賴其他套件。
average_silhouette <- function(x, cluster) {
  x <- as.matrix(x)
  if (nrow(x) < 3 || length(unique(cluster)) < 2) return(NA_real_)
  d <- as.matrix(dist(x))
  s <- rep(NA_real_, nrow(x))
  groups <- sort(unique(cluster))
  for (i in seq_len(nrow(x))) {
    same <- which(cluster == cluster[i] & seq_len(nrow(x)) != i)
    a <- if (length(same) > 0) mean(d[i, same]) else 0
    other_means <- sapply(
      groups[groups != cluster[i]],
      function(g) mean(d[i, cluster == g])
    )
    b <- min(other_means)
    denom <- max(a, b)
    s[i] <- if (is.finite(denom) && denom > 0) (b - a) / denom else 0
  }
  mean(s, na.rm = TRUE)
}

# 安全格式：0–100 分
fmt_score <- function(x, digits = 1) {
  ifelse(
    is.finite(x),
    sprintf(paste0("%.", digits, "f"), x),
    "NA"
  )
}


# ============================================================
# 3-2. 技術狀態、區塊拔靴法與歷史回測共用函數（v2 新增）
# ============================================================

# RSI（14 日）簡化計算：僅作為市場狀態輔助，不作買賣建議。
rsi_value <- function(price, n = 14) {
  price <- price[is.finite(price)]
  if (length(price) < n + 1) return(NA_real_)
  d <- diff(tail(price, n + 1))
  gain <- mean(pmax(d, 0), na.rm = TRUE)
  loss <- mean(pmax(-d, 0), na.rm = TRUE)
  if (!is.finite(gain) || !is.finite(loss)) return(NA_real_)
  if (loss == 0 && gain > 0) return(100)
  if (gain == 0 && loss == 0) return(50)
  rs <- gain / loss
  100 - 100 / (1 + rs)
}

# 產生區塊拔靴法索引。區塊會保留連續數日的結構。
block_bootstrap_indices <- function(n, block_length = 10) {
  if (n <= 1) return(seq_len(n))
  block_length <- max(2, min(as.integer(block_length), n))
  starts <- seq_len(max(1, n - block_length + 1))
  idx <- integer(0)
  while (length(idx) < n) {
    s <- sample(starts, 1)
    idx <- c(idx, s:min(n, s + block_length - 1))
  }
  idx[seq_len(n)]
}

# 由「日期 × 股票」的日對數報酬矩陣計算研究分數。
# 用於區塊拔靴法與歷史模型驗證；與主排名共用相同時間定義。
score_return_matrix <- function(
    return_matrix,
    composite_weights = LEGACY_COMPOSITE_WEIGHTS
) {
  return_matrix <- as.matrix(return_matrix)
  if (nrow(return_matrix) < 63 || ncol(return_matrix) < 2) return(data.frame())
  
  symbols <- colnames(return_matrix)
  if (is.null(symbols)) symbols <- paste0("S", seq_len(ncol(return_matrix)))
  
  period_days <- ANALYSIS_WINDOWS
  period_weights <- RETURN_PERIOD_WEIGHTS
  
  # 主風險 / 夏普只取最後 1 年「共同矩陣列」，
  # 再檢查各股票在同一段日期內有多少有效觀測。
  base_rows <- lapply(seq_along(symbols), function(j) {
    
    base_row_count <- min(
      SCORING_BASE_DAYS,
      nrow(return_matrix)
    )
    
    r_window <- tail(
      return_matrix[, j],
      base_row_count
    )
    
    r <- r_window[
      is.finite(r_window)
    ]
    
    min_required <- max(
      21,
      floor(
        base_row_count * 0.75
      )
    )
    
    if (length(r) < min_required) {
      return(data.frame(
        symbol = symbols[j],
        n_obs = length(r),
        annual_return = NA_real_,
        annual_volatility = NA_real_,
        max_drawdown = NA_real_,
        cvar_95 = NA_real_,
        mean_daily_log = NA_real_,
        sharpe = NA_real_
      ))
    }
    
    wealth <- exp(cumsum(r))
    ann_vol <- sd(r, na.rm = TRUE) * sqrt(TRADING_DAYS_PER_YEAR)
    mean_daily <- mean(r, na.rm = TRUE)
    
    data.frame(
      symbol = symbols[j],
      n_obs = length(r),
      annual_return = exp(mean_daily * TRADING_DAYS_PER_YEAR) - 1,
      annual_volatility = ann_vol,
      max_drawdown = min(drawdown_value(wealth), na.rm = TRUE),
      cvar_95 = cvar_value(r, 0.95),
      mean_daily_log = mean_daily,
      sharpe = ifelse(
        is.finite(ann_vol) && ann_vol > 0,
        mean_daily * TRADING_DAYS_PER_YEAR / ann_vol,
        NA_real_
      ),
      stringsAsFactors = FALSE
    )
  })
  
  base <- bind_rows(base_rows)
  
  period_long <- bind_rows(lapply(names(period_days), function(period_name) {
    n_day <- period_days[[period_name]]
    
    rows <- lapply(seq_along(symbols), function(j) {
      
      row_count <- min(
        n_day,
        nrow(return_matrix)
      )
      
      r_window <- tail(
        return_matrix[, j],
        row_count
      )
      
      rr <- r_window[
        is.finite(r_window)
      ]
      
      min_required <- max(
        3,
        floor(
          row_count * 0.75
        )
      )
      
      if (length(rr) < min_required) {
        return(data.frame(
          symbol = symbols[j],
          period = period_name,
          period_log_return = NA_real_,
          annualized_log_mean = NA_real_,
          annualized_volatility = NA_real_
        ))
      }
      
      data.frame(
        symbol = symbols[j],
        period = period_name,
        period_log_return = sum(rr, na.rm = TRUE),
        annualized_log_mean = mean(rr, na.rm = TRUE) * TRADING_DAYS_PER_YEAR,
        # 1 週樣本太少，不強行拿來估計風險穩定性。
        annualized_volatility = ifelse(
          n_day >= 21 && length(rr) >= 15,
          sd(rr, na.rm = TRUE) * sqrt(TRADING_DAYS_PER_YEAR),
          NA_real_
        ),
        stringsAsFactors = FALSE
      )
    })
    
    bind_rows(rows)
  })) %>%
    group_by(period) %>%
    mutate(return_percentile = cross_section_score(period_log_return, TRUE)) %>%
    ungroup()
  
  stability_raw <- period_long %>%
    group_by(symbol) %>%
    summarise(
      rank_variation = ifelse(
        sum(is.finite(return_percentile)) >= 3,
        sd(return_percentile, na.rm = TRUE),
        NA_real_
      ),
      return_variation = ifelse(
        sum(is.finite(annualized_log_mean)) >= 3,
        sd(annualized_log_mean, na.rm = TRUE),
        NA_real_
      ),
      risk_variation = ifelse(
        sum(is.finite(annualized_volatility)) >= 2,
        sd(annualized_volatility, na.rm = TRUE),
        NA_real_
      ),
      valid_periods = sum(is.finite(period_log_return)),
      .groups = "drop"
    ) %>%
    mutate(
      rank_stability_score = cross_section_score(rank_variation, FALSE),
      return_stability_score = cross_section_score(return_variation, FALSE),
      risk_stability_score = cross_section_score(risk_variation, FALSE),
      stability_score =
        0.30 * rank_stability_score +
        0.40 * return_stability_score +
        0.30 * risk_stability_score
    )
  
  multi_return <- period_long %>%
    mutate(weight = period_weights[period]) %>%
    group_by(symbol) %>%
    summarise(
      multi_period_return_score = ifelse(
        sum(is.finite(return_percentile)) >= 3,
        weighted.mean(return_percentile, weight, na.rm = TRUE),
        NA_real_
      ),
      .groups = "drop"
    )
  
  momentum_6m <- period_long %>%
    filter(period == "6個月") %>%
    transmute(
      symbol,
      momentum_6m_score = return_percentile
    )
  
  base %>%
    mutate(
      annual_return_score = cross_section_score(annual_return, TRUE),
      volatility_score = cross_section_score(annual_volatility, FALSE),
      drawdown_score = cross_section_score(max_drawdown, TRUE),
      cvar_score = cross_section_score(cvar_95, TRUE),
      sharpe_score = cross_section_score(sharpe, TRUE)
    ) %>%
    left_join(stability_raw, by = "symbol") %>%
    left_join(multi_return, by = "symbol") %>%
    left_join(momentum_6m, by = "symbol") %>%
    mutate(
      return_score = 0.70 * multi_period_return_score + 0.30 * annual_return_score,
      risk_score = 0.35 * volatility_score + 0.35 * drawdown_score + 0.30 * cvar_score,
      growth_score =
        GROWTH_WEIGHTS[["ret"]] * return_score +
        GROWTH_WEIGHTS[["sharpe"]] * sharpe_score,
      composite_score =
        composite_weights[["stability"]] * stability_score +
        composite_weights[["ret"]] * return_score +
        composite_weights[["risk"]] * risk_score +
        composite_weights[["sharpe"]] * sharpe_score
    )
}


# 將指定期間內每一檔股票整理成 PCA / 分群需要的統計特徵。
# 一檔股票 = 一列；所有特徵都來自同一個選定期間。
compute_pca_features <- function(stock_data, window_days) {
  
  window_days <- as.integer(window_days)
  
  global_dates <- stock_data %>%
    filter(
      symbol %in% stock_info$symbol,
      is.finite(log_return)
    ) %>%
    pull(date) %>%
    unique() %>%
    sort()
  
  if (length(global_dates) < 20) return(data.frame())
  
  window_start_index <- max(
    1,
    length(global_dates) - window_days + 1
  )
  
  window_start <- global_dates[window_start_index]
  window_end <- tail(global_dates, 1)
  
  symbols <- intersect(
    stock_info$symbol,
    unique(stock_data$symbol)
  )
  
  base <- bind_rows(lapply(symbols, function(s) {
    
    z <- stock_data %>%
      filter(
        symbol == s,
        date >= window_start,
        date <= window_end,
        is.finite(log_return),
        is.finite(adjusted)
      ) %>%
      arrange(date)
    
    min_required <- max(
      20,
      floor(
        min(
          window_days,
          length(global_dates)
        ) * 0.80
      )
    )
    
    if (nrow(z) < min_required) {
      return(NULL)
    }
    
    r <- z$log_return
    vol <- sd(
      r,
      na.rm = TRUE
    ) *
      sqrt(
        TRADING_DAYS_PER_YEAR
      )
    
    data.frame(
      symbol = s,
      name = get_stock_name(s),
      industry = get_stock_industry(s),
      n_obs = nrow(z),
      start_date = window_start,
      end_date = window_end,
      annual_return =
        exp(
          mean(
            r,
            na.rm = TRUE
          ) *
            TRADING_DAYS_PER_YEAR
        ) - 1,
      annual_volatility = vol,
      max_drawdown =
        min(
          drawdown_value(
            z$adjusted
          ),
          na.rm = TRUE
        ),
      cvar_95 =
        cvar_value(
          r,
          0.95
        ),
      sharpe =
        ifelse(
          is.finite(vol) &&
            vol > 0,
          mean(
            r,
            na.rm = TRUE
          ) *
            TRADING_DAYS_PER_YEAR /
            vol,
          NA_real_
        ),
      stringsAsFactors = FALSE
    )
  }))
  
  if (nrow(base) < 6) return(data.frame())
  
  usable_periods <-
    ANALYSIS_WINDOWS[
      ANALYSIS_WINDOWS <= window_days
    ]
  
  period_long <- bind_rows(
    lapply(
      names(usable_periods),
      function(period_name) {
        
        n_day <-
          usable_periods[[
            period_name
          ]]
        
        sub_start_index <- max(
          1,
          length(global_dates) - n_day + 1
        )
        
        sub_start <-
          global_dates[
            sub_start_index
          ]
        
        rows <- lapply(
          base$symbol,
          function(s) {
            
            z <- stock_data %>%
              filter(
                symbol == s,
                date >= sub_start,
                date <= window_end,
                is.finite(log_return)
              ) %>%
              arrange(date)
            
            target_days <- min(
              n_day,
              length(global_dates)
            )
            
            min_required <- max(
              3,
              floor(
                target_days * 0.75
              )
            )
            
            if (
              nrow(z) <
              min_required
            ) {
              return(NULL)
            }
            
            data.frame(
              symbol = s,
              period = period_name,
              period_log_return =
                sum(
                  z$log_return,
                  na.rm = TRUE
                ),
              annualized_log_mean =
                mean(
                  z$log_return,
                  na.rm = TRUE
                ) *
                TRADING_DAYS_PER_YEAR,
              annualized_volatility =
                ifelse(
                  n_day >= 21 &&
                    nrow(z) >= 15,
                  sd(
                    z$log_return,
                    na.rm = TRUE
                  ) *
                    sqrt(
                      TRADING_DAYS_PER_YEAR
                    ),
                  NA_real_
                ),
              stringsAsFactors = FALSE
            )
          }
        )
        
        bind_rows(
          rows
        )
      }
    )
  )
  
  if (
    nrow(period_long) == 0
  ) {
    return(
      data.frame()
    )
  }
  
  period_long <-
    period_long %>%
    group_by(
      period
    ) %>%
    mutate(
      return_percentile =
        cross_section_score(
          period_log_return,
          TRUE
        )
    ) %>%
    ungroup()
  
  stability <-
    period_long %>%
    group_by(
      symbol
    ) %>%
    summarise(
      rank_variation =
        ifelse(
          sum(
            is.finite(
              return_percentile
            )
          ) >= 3,
          sd(
            return_percentile,
            na.rm = TRUE
          ),
          NA_real_
        ),
      return_variation =
        ifelse(
          sum(
            is.finite(
              annualized_log_mean
            )
          ) >= 3,
          sd(
            annualized_log_mean,
            na.rm = TRUE
          ),
          NA_real_
        ),
      risk_variation =
        ifelse(
          sum(
            is.finite(
              annualized_volatility
            )
          ) >= 2,
          sd(
            annualized_volatility,
            na.rm = TRUE
          ),
          NA_real_
        ),
      .groups = "drop"
    ) %>%
    mutate(
      rank_stability_score =
        cross_section_score(
          rank_variation,
          FALSE
        ),
      return_stability_score =
        cross_section_score(
          return_variation,
          FALSE
        ),
      risk_stability_score =
        cross_section_score(
          risk_variation,
          FALSE
        )
    )
  
  base %>%
    left_join(
      stability,
      by = "symbol"
    )
}


# 權重敏感度：模型驗證時可切換三組設定。
get_weight_preset <- function(x) {
  switch(
    as.character(x),
    "balanced" = c(stability = 0.35, ret = 0.30, risk = 0.20, sharpe = 0.15),
    "return_tilt" = c(stability = 0.30, ret = 0.35, risk = 0.20, sharpe = 0.15),
    c(stability = 0.40, ret = 0.25, risk = 0.20, sharpe = 0.15)
  )
}


# 驗證期間內的等權組合統計。
# 這裡目的不是模擬下單，而是比較高分組與低分組的後續表現。
validation_group_metrics <- function(future_data, symbols) {
  
  z <- future_data %>%
    filter(
      symbol %in% symbols,
      is.finite(log_return)
    ) %>%
    mutate(simple_return = exp(log_return) - 1) %>%
    group_by(date) %>%
    summarise(
      daily_return = mean(simple_return, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(date)
  
  if (nrow(z) < 2) {
    return(c(
      future_return = NA_real_,
      annual_volatility = NA_real_,
      max_drawdown = NA_real_,
      sharpe = NA_real_,
      n_days = nrow(z)
    ))
  }
  
  wealth <- cumprod(1 + z$daily_return)
  future_return <- tail(wealth, 1) - 1
  
  ann_vol <- if (nrow(z) >= 21) {
    sd(log1p(z$daily_return), na.rm = TRUE) * sqrt(TRADING_DAYS_PER_YEAR)
  } else {
    NA_real_
  }
  
  sharpe <- if (is.finite(ann_vol) && ann_vol > 0) {
    mean(log1p(z$daily_return), na.rm = TRUE) *
      TRADING_DAYS_PER_YEAR / ann_vol
  } else {
    NA_real_
  }
  
  c(
    future_return = future_return,
    annual_volatility = ann_vol,
    max_drawdown = min(drawdown_value(wealth), na.rm = TRUE),
    sharpe = sharpe,
    n_days = nrow(z)
  )
}


# 將長表資料轉為日期 × 股票的日對數報酬矩陣。
return_wide_matrix <- function(x, symbols = NULL) {
  if (!is.null(symbols)) x <- x %>% filter(symbol %in% symbols)
  wide <- x %>%
    filter(is.finite(log_return)) %>%
    select(date, symbol, log_return) %>%
    distinct(date, symbol, .keep_all=TRUE) %>%
    pivot_wider(names_from=symbol, values_from=log_return) %>%
    arrange(date)
  if (nrow(wide) == 0 || ncol(wide) < 3) return(NULL)
  m <- as.matrix(wide[, -1, drop=FALSE])
  storage.mode(m) <- "double"
  m
}

# 60 日滾動相關性：使用移動加總公式，避免每一天都重新呼叫 cor()。
rolling_correlation_fast <- function(x, y, window = 60) {
  x <- as.numeric(x)
  y <- as.numeric(y)
  ok <- is.finite(x) & is.finite(y)
  x[!ok] <- NA_real_
  y[!ok] <- NA_real_
  roll_sum <- function(z) as.numeric(stats::filter(z, rep(1, window), sides = 1))
  n_obs <- roll_sum(as.numeric(ok))
  x0 <- ifelse(ok, x, 0)
  y0 <- ifelse(ok, y, 0)
  sx <- roll_sum(x0)
  sy <- roll_sum(y0)
  sxx <- roll_sum(x0 * x0)
  syy <- roll_sum(y0 * y0)
  sxy <- roll_sum(x0 * y0)
  cov_num <- sxy - sx * sy / n_obs
  vx <- sxx - sx * sx / n_obs
  vy <- syy - sy * sy / n_obs
  denom <- sqrt(vx * vy)
  out <- cov_num / denom
  out[n_obs < window | !is.finite(out)] <- NA_real_
  out
}

# ============================================================
# 4. 資料整理函數
# ============================================================

prepare_stock_data <- function(raw_data) {
  
  if (!is.data.frame(raw_data)) {
    stop("stock_data.rds 不是 data.frame。")
  }
  
  required <- c(
    "date",
    "symbol"
  )
  
  missing_cols <-
    setdiff(
      required,
      names(raw_data)
    )
  
  if (length(missing_cols) > 0) {
    
    stop(
      paste0(
        "資料缺少必要欄位：",
        paste(
          missing_cols,
          collapse = ", "
        )
      )
    )
  }
  
  x <- raw_data
  
  
  # ----------------------------------------------------------
  # 日期與股票代號
  # ----------------------------------------------------------
  
  x$date <- convert_to_date(
    x$date
  )
  
  if (is.numeric(x$symbol)) {
    
    x$symbol <- sprintf(
      "%04d",
      as.integer(x$symbol)
    )
    
  } else {
    
    x$symbol <- as.character(
      x$symbol
    )
  }
  
  
  # ----------------------------------------------------------
  # 調整後價格
  # ----------------------------------------------------------
  
  if ("adjusted" %in% names(x)) {
    
    x$adjusted <- safe_numeric(
      x$adjusted
    )
    
  } else if ("price.adjusted" %in% names(x)) {
    
    x$adjusted <- safe_numeric(
      x$price.adjusted
    )
    
  } else if ("close" %in% names(x)) {
    
    x$adjusted <- safe_numeric(
      x$close
    )
    
  } else if ("price.close" %in% names(x)) {
    
    x$adjusted <- safe_numeric(
      x$price.close
    )
    
  } else {
    
    stop(
      "找不到 adjusted / price.adjusted / close / price.close。"
    )
  }
  
  
  # ----------------------------------------------------------
  # 普通收盤價
  # ----------------------------------------------------------
  
  if ("close" %in% names(x)) {
    
    x$close <- safe_numeric(
      x$close
    )
    
  } else if ("price.close" %in% names(x)) {
    
    x$close <- safe_numeric(
      x$price.close
    )
    
  } else {
    
    x$close <- x$adjusted
  }
  
  
  # ----------------------------------------------------------
  # 成交量
  # ----------------------------------------------------------
  
  if ("volume" %in% names(x)) {
    
    x$volume <- safe_numeric(
      x$volume
    )
    
  } else if ("price.volume" %in% names(x)) {
    
    x$volume <- safe_numeric(
      x$price.volume
    )
    
  } else {
    
    x$volume <- NA_real_
  }
  
  
  # ----------------------------------------------------------
  # 股票名稱與產業
  # ----------------------------------------------------------
  
  symbols <- unique(x$symbol)
  index <- match(x$symbol, symbols)
  x$name <- get_stock_name(symbols)[index]
  x$industry <- get_stock_industry(symbols)[index]

  x$industry_group <-
    ifelse(
      x$industry %in%
        major_industries,
      x$industry,
      "其他"
    )
  
  
  # ----------------------------------------------------------
  # 基本清理
  # ----------------------------------------------------------
  
  x <- x %>%
    filter(
      !is.na(date),
      !is.na(symbol)
    ) %>%
    arrange(
      symbol,
      date
    ) %>%
    distinct(
      symbol,
      date,
      .keep_all = TRUE
    ) %>%
    mutate(
      adjusted = ifelse(
        is.finite(adjusted) &
          adjusted > 0,
        adjusted,
        NA_real_
      ),
      close = ifelse(
        is.finite(close) &
          close > 0,
        close,
        NA_real_
      )
    )
  
  
  # ----------------------------------------------------------
  # 日報酬
  # ----------------------------------------------------------
  
  x <- x %>%
    group_by(symbol) %>%
    arrange(
      date,
      .by_group = TRUE
    ) %>%
    mutate(
      
      daily_return =
        adjusted /
        lag(adjusted) - 1,
      
      log_return =
        log(
          adjusted /
            lag(adjusted)
        )
      
    ) %>%
    ungroup() %>%
    arrange(
      symbol,
      date
    )
  
  
  if (!"0050" %in% x$symbol) {
    stop("資料中找不到 0050。")
  }
  
  x
}


# ============================================================
# 5. 載入初始資料
# ============================================================

if (!file.exists(DATA_FILE)) {
  
  stop(
    paste0(
      "找不到資料檔：",
      DATA_FILE,
      "\n請確認 data/stock_data.rds 存在。"
    )
  )
}

stock_snapshot <- shiny::reactiveFileReader(60000, NULL, DATA_FILE, function(path) {
  raw <- readRDS(path)
  prepared <- prepare_stock_data(raw)
  list(data = prepared, version = digest::digest(raw, algo = "xxhash64"),
    file_md5 = unname(tools::md5sum(path)))
})
initial_data <- shiny::isolate(stock_snapshot()$data)

data_min_date <- min(
  initial_data$date,
  na.rm = TRUE
)

data_max_date <- max(
  initial_data$date,
  na.rm = TRUE
)

available_symbols <- sort(
  unique(
    initial_data$symbol
  )
)

dashboard_symbols <- c(
  "0050",
  stock_info$symbol
)

dashboard_symbols <-
  dashboard_symbols[
    dashboard_symbols %in%
      available_symbols
  ]

dashboard_stock_choices <-
  setNames(
    dashboard_symbols,
    vapply(
      dashboard_symbols,
      get_stock_label,
      character(1)
    )
  )
portfolio_default_end_date <- data_max_date

portfolio_default_start_date <- max(
  data_min_date,
  data_max_date - 365
)

# ============================================================
# 共用顏色
# ============================================================

UP_COLOR <- "#C04F58"   # 台股慣例：漲紅
DOWN_COLOR <- "#278066" # 台股慣例：跌綠
NEUTRAL_COLOR <- "#7b8794"

# ============================================================
# 代表色系統
# ============================================================

# 0050 固定使用暖橘色，個股使用各自代表色；0010 組合比較固定用深藍色。
# 因此只要股票代號相同，同一檔股票在所有圖形都會維持相同顏色。

other_stock_symbols <-
  setdiff(
    dashboard_symbols,
    "0050"
  )

stock_colors <- c(
  "0050" = "#F0AC58"
)

if (
  length(other_stock_symbols) > 0
) {
  
  stock_colors[
    other_stock_symbols
  ] <-
    hcl.colors(
      length(other_stock_symbols),
      palette = "Dynamic"
    )
  
}


# ------------------------------------------------------------
# 產業分類
#
# 少於 4 檔成分股的產業全部合併為「其他」。
# ------------------------------------------------------------

stock_info$industry_group <- industry_group(
  stock_info$industry
)

available_industries <- sort(
  unique(
    stock_info$industry_group
  )
)

# ============================================================
# 產業重新分組
# 少於 4 檔的產業全部合併為「其他」
# ============================================================

industry_count <-
  table(
    stock_info$industry
  )

major_industries <-
  names(
    industry_count[
      industry_count >= 4
    ]
  )

stock_info$industry_group <-
  ifelse(
    stock_info$industry %in%
      major_industries,
    stock_info$industry,
    "其他"
  )

available_industries <-
  sort(
    unique(
      stock_info$industry_group
    )
  )


# ------------------------------------------------------------
# 產業代表色
# ------------------------------------------------------------

industry_colors <-
  setNames(
    hcl.colors(
      length(available_industries),
      palette = "Dynamic"
    ),
    available_industries
  )

if (
  "其他" %in% names(industry_colors)
) {
  
  industry_colors[
    "其他"
  ] <- "gray45"
  
}


# ============================================================
# 6. 共用產業
# ============================================================

available_industries <- sort(
  unique(
    stock_info$industry_group
  )
)

# ============================================================
# 7. UI
# ============================================================

ui <- fluidPage(
  
  lang = "zh-Hant",
  
  tags$head(
    tags$script(HTML("
      (function () {
        // Phones use the same study layout as a 980px desktop window.
        if (!window.matchMedia('(pointer: coarse)').matches ||
            Math.min(screen.width, screen.height) >= 780) return;
        function useDesktopLayout() {
          var viewport = document.querySelector('meta[name=viewport]');
          if (!viewport) return false;
          viewport.setAttribute('content', 'width=980');
          return true;
        }
        if (!useDesktopLayout()) {
          document.addEventListener('DOMContentLoaded', useDesktopLayout, { once: true });
        }
      })();
    ")),
    
    tags$style(
      
      HTML(
        
        "
        :root {
          --blue:#5b8ecb;
          --blue2:#82b5e8;
          --purple:#9a7fd1;
          --green:#65a77b;
          --amber:#dca75a;
          --red:#d95b5b;
          --ink:#334155;
          --muted:#6b7b8d;
          --bg:#f6f9fc;
          --card:#ffffff;
          --line:#e1e8f0;
        }

        body {
          background:linear-gradient(180deg,#f3f8fd 0,#f8fafc 260px,#f6f9fc 100%);
          color:var(--ink);
          font-family:-apple-system,BlinkMacSystemFont,'Segoe UI','Microsoft JhengHei',sans-serif;
        }

        .container-fluid { padding:22px 32px 42px 32px; max-width:1600px; }

        .hero {
          background:linear-gradient(120deg,#eaf4ff 0%,#e7f1fb 55%,#edf0ff 100%);
          color:#29445f;
          border:1px solid #d5e4f2;
          border-radius:20px;
          padding:26px 30px;
          margin-bottom:18px;
          box-shadow:0 8px 24px rgba(72,105,140,.10);
        }
        .dashboard-title { font-size:32px; font-weight:800; letter-spacing:.3px; margin-bottom:6px; color:#24415f; }
        .dashboard-subtitle { color:#526b82; margin-bottom:0; font-size:16px; line-height:1.7; }
        .hero-badge { display:inline-block; margin-top:12px; padding:6px 11px; border-radius:999px; background:rgba(255,255,255,.78); color:#56708a; border:1px solid #d4e2ef; font-size:13px; }

        .nav-tabs {
          margin-bottom:22px; border-bottom:0; background:white; padding:8px;
          border-radius:14px; box-shadow:0 4px 14px rgba(72,105,140,.07);
        }
        .nav-tabs > li > a { font-weight:700; color:#5d6f81; border:0!important; border-radius:10px; margin:2px; }
        .nav-tabs > li > a:hover { background:#eef6fd; color:#477cad; }
        .nav-tabs > li.active > a, .nav-tabs > li.active > a:hover, .nav-tabs > li.active > a:focus {
          background:#6f9fd0; color:white; border:0!important;
          box-shadow:0 4px 10px rgba(91,142,203,.18);
        }

        .section-box {
          background:rgba(255,255,255,.98); border:1px solid var(--line); border-radius:18px;
          padding:26px; margin-bottom:22px; box-shadow:0 6px 20px rgba(72,105,140,.06);
        }
        .section-box h2 { font-weight:800; color:#29445f; margin-top:0; }
        .section-box h3 { font-weight:750; color:#3d5e7e; margin-top:26px; }
        .page-description { color:#60758a; line-height:1.8; font-size:15px; }

        .reading-guide {
          background:linear-gradient(90deg,#f1f7fd,#f5f3fb); border-left:5px solid #7fa9d3;
          padding:15px 18px; border-radius:10px; margin:15px 0 20px; line-height:1.75;
        }
        .plot-explanation {
          background:#fafbfc; border:1px solid #e4e9ef; border-left:4px solid #a18bd0;
          border-radius:10px; padding:13px 16px; margin:10px 0 20px; line-height:1.75; color:#56697a;
        }
        .method-note {
          background:#fffaf2; border:1px solid #f1dfc4; border-left:4px solid #dca75a;
          border-radius:10px; padding:14px 16px; margin:12px 0 18px; line-height:1.75;
        }

        .info-card {
          background:#ffffff; border:1px solid #e0e8f0;
          border-radius:15px; padding:17px 18px; min-height:112px; margin-bottom:15px;
          box-shadow:0 4px 13px rgba(72,105,140,.06); transition:transform .15s ease, box-shadow .15s ease;
        }
        .info-card:hover { transform:translateY(-2px); box-shadow:0 7px 17px rgba(72,105,140,.09); }
        .info-card-title { color:#718195; font-size:13px; font-weight:700; margin-bottom:8px; }
        .info-card-value { font-size:25px; font-weight:800; color:#385775; }
        .accent-blue { border-top:4px solid #78a7d5; }
        .accent-purple { border-top:4px solid #a28bd2; }
        .accent-green { border-top:4px solid #7caf8c; }
        .accent-amber { border-top:4px solid #dfb46f; }
        .accent-red { border-top:4px solid #de7777; }

        .data-status { background:#f9fbfd; border:1px solid #e0e8f0; border-radius:12px; padding:16px; line-height:1.85; }
        .warning-note { background:#fffaf0; border-left:5px solid #dfb46f; padding:13px 16px; border-radius:8px; margin:10px 0; line-height:1.7; }
        .quick-button-row { margin:10px 0 15px; }
        .quick-button-row .btn {
          margin-right:6px; margin-bottom:6px; border-radius:9px;
          background:#ffffff; border:1px solid #cfd9e4; color:#4d6277;
          box-shadow:none;
        }
        .quick-button-row .btn:hover { background:#f2f7fb; border-color:#9eb8d0; color:#365b7d; }
        .btn-primary { border-radius:9px; background:#6f9fd0; border-color:#6f9fd0; }
        .btn-primary:hover { background:#5f8fbe; border-color:#5f8fbe; }
        .time-info {
          background:#f7fbff; border:1px solid #dbe8f3; border-left:4px solid #7fa9d3;
          border-radius:10px; padding:12px 15px; margin:12px 0 18px; color:#526b82; line-height:1.7;
        }

        table { background:white; }
        .table > thead > tr > th { background:#f0f5fa; color:#49647e; border-bottom:2px solid #d6e1eb; }
        .table-striped > tbody > tr:nth-of-type(odd) { background:#ffffff; }
        .table-hover > tbody > tr:hover { background:#f7fafc; }

        details.method-details { background:#fbfcfd; border:1px solid #e1e8f0; border-radius:12px; padding:12px 16px; margin:10px 0; }
        details.method-details summary { cursor:pointer; font-weight:750; color:#527fae; }
        .term-chip { display:inline-block; padding:5px 9px; margin:3px; background:#f0f4fb; color:#6d6298; border-radius:999px; font-size:12px; font-weight:700; }

        .dashboard-footer { text-align:center; color:#8b99a8; font-size:13px; padding-top:22px; }

        /* v8：首頁視覺微調，所有其他分頁樣式維持原樣 */
        .v8-up { color:#337B65 !important; font-weight:800; }
        .v8-down { color:#B45F65 !important; font-weight:800; }
        .v8-flat { color:#5e7185 !important; }
        .home-data-foot p { margin-bottom:5px; }
        .home-intro .home-side { min-height:385px; }
        @media (max-width:700px) { .home-intro .home-side { min-height:0; } }
        /* v7 首頁：左右對照，只影響總覽新元件 */
        .home-heading { display:flex; justify-content:space-between; align-items:flex-start; gap:16px; }
        .home-heading h2 { margin:0; font-size:clamp(32px,2.8vw,40px); line-height:1.1; letter-spacing:1px; }
        .home-date { color:#60758a; font-size:13px; white-space:nowrap; padding-top:6px; }
        .home-qualifier { background:#f6f8fa; padding:12px 15px; border-radius:9px; font-size:13px; line-height:1.7; color:#556779; margin:16px 0 8px; }
        .home-window { font-size:13px; color:#60758a; margin-bottom:14px; }
        .home-compare-grid { display:grid; grid-template-columns:minmax(0,2fr) minmax(160px,1fr) minmax(0,2fr); gap:13px; }
        .home-side { border:1px solid #dfe7ee; border-radius:13px; padding:18px 20px; min-width:0; }
        .home-side-0010 { background:#eef5fc; border-color:#d6e5f3; }
        .home-side-0050 { background:#fff5f1; border-color:#f1e0d9; }
        .home-center { background:#f8fafc; text-align:center; padding-left:11px; padding-right:11px; }
        .home-side h2 { font-size:34px; font-weight:800; text-align:center; margin:0 0 3px; }
        .home-side-subtitle { text-align:center; color:#708092; font-size:12px; min-height:21px; margin:0 0 12px; }
        .home-stat { border-top:1px solid rgba(130,148,168,.20); padding:9px 0; display:flex; justify-content:space-between; align-items:center; gap:8px; }
        .home-stat > span { font-size:13px; color:#677789; }
        .home-stat > strong { font-size:32px !important; color:#34465a; white-space:nowrap; line-height:1.25; }
        /* Shiny uiOutput() 會產生巢狀 span：顯示數字必須繼承 strong 的字級，而不是被標籤 span 的 13px 覆蓋。 */
        .home-compare-grid .home-stat > strong span { font-size:inherit !important; line-height:inherit; }
        .home-center h2 { font-size:34px; }
        .home-center .home-stat { display:block; text-align:center; }
        .home-center .home-stat > span { display:block; font-size:11px; margin-bottom:4px; }
        .home-center .home-stat > strong { font-size:26px !important; }
        /* 小螢幕才適度縮字，桌面及平板寬度不再強制蓋掉數值字體。 */
        @media(max-width:700px) { .home-stat > strong { font-size:28px !important; } .home-center .home-stat > strong { font-size:24px !important; } }
        /* v10：只影響「排名與分數／權重實驗」 */
        .rank-lab .rank-lab-ratio { font-size:28px; font-weight:800; color:#395d80; margin:3px 0 7px; }
        .rank-lab .rank-lab-hint { font-size:13px; color:#667a8e; line-height:1.7; }
        .rank-lab .rank-lab-actions .btn { margin-right:6px; margin-bottom:8px; }
        .rank-lab .rank-lab-formula { padding:12px 14px; border-radius:10px; background:#f2f6fa; margin:12px 0; }
        .rank-lab .rank-lab-section { margin-top:25px; }
        /* v12 排名第二頁：雙 Top10 長條圖＋可展開細項（只作用於此頁） */
        .rank-compare .rank-compare-lead { color:#465c72; font-size:16px; font-weight:600; line-height:1.55; margin:0 0 13px; }
        .rank-compare .rank-compare-date { margin:0 0 15px; }
        .rank-compare .rank-compare-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:16px; align-items:start; }
        .rank-compare .rank-compare-card { min-width:0; align-self:start; height:auto; border:1px solid #dce7f1; border-radius:14px; padding:17px 16px; background:#fff; display:flex; flex-direction:column; }
        .rank-compare .rank-compare-card.momentum { border-top:4px solid #5289c0; background:#f9fcff; }
        .rank-compare .rank-compare-card.risk { border-top:4px solid #d39651; background:#fffdf9; }
        .rank-compare .rank-compare-card h3 { font-size:22px; font-weight:800; color:#30495e; margin:0 0 6px; }
        .rank-compare .rank-compare-description { color:#597083; font-size:13px; margin:0 0 4px; line-height:1.5; }
        .rank-compare .rank-compare-chart { flex:0 0 auto; min-width:0; padding:4px 0 2px; }
        .rank-compare .rank-compare-chart .shiny-plot-output { max-width:100%; }
        .rank-compare .rank-compare-hint { font-size:12px; color:#71869a; margin:2px 0 15px; line-height:1.5; }
        .rank-compare details.rank-compare-expand { border:1px solid #cddce9; background:#fff; border-radius:10px; padding:0; margin-top:0; }
        .rank-compare details.rank-compare-expand > summary { cursor:pointer; list-style:none; text-align:center; padding:11px 9px; color:#3b648b; font-size:14px; font-weight:750; border-radius:10px; }
        .rank-compare details.rank-compare-expand > summary::-webkit-details-marker { display:none; }
        .rank-compare details.rank-compare-expand > summary:after { content:' ▾'; }
        .rank-compare details.rank-compare-expand[open] > summary:after { content:' ▴'; }
        .rank-compare details.rank-compare-expand[open] > summary { border-bottom:1px solid #dce7f1; border-radius:10px 10px 0 0; }
        .rank-compare .rank-compare-expanded { padding:13px 12px; min-width:0; overflow-x:auto; }
        .rank-compare .rank-compare-expanded .table { font-size:12px; }
        .rank-compare .rank-compare-expanded .table th, .rank-compare .rank-compare-expanded .table td { white-space:nowrap; }
        .rank-compare .rank-compare-weight { background:#f1f5f9; border-radius:9px; padding:11px 13px; font-size:13px; color:#465e77; margin:0 0 14px; line-height:1.7; }
        .rank-compare .rank-compare-section { font-size:14px; font-weight:800; color:#415e78; margin:9px 0 9px; }
        .rank-compare .rank-compare-flow { margin:17px 0 0; padding:16px; border:1px solid #dfebf4; border-radius:12px; background:#f9fbfd; }
        .rank-compare .rank-compare-flow h3 { font-size:16px; font-weight:800; margin:0 0 12px; }
        .rank-compare .rank-compare-steps { display:flex; gap:9px; align-items:center; }
        .rank-compare .rank-compare-step { flex:1; min-width:0; text-align:center; background:#fff; border:1px solid #e0e8f0; border-radius:9px; padding:11px 5px; }
        .rank-compare .rank-compare-step strong { display:block; color:#385a79; font-size:14px; }
        .rank-compare .rank-compare-step small { display:block; color:#738599; margin-top:4px; font-size:12px; }
        .rank-compare .rank-compare-arrow { flex:none; color:#7f97aa; font-size:20px; font-weight:700; }
        .rank-compare .rank-compare-note { color:#7a8996; font-size:12px; line-height:1.55; margin:12px 0 0; }
        @media(max-width:980px) { .rank-compare .rank-compare-grid { grid-template-columns:1fr; } }
        @media(max-width:570px) { .rank-compare .rank-compare-flow { padding:11px; } .rank-compare .rank-compare-steps { gap:4px; } .rank-compare .rank-compare-step { padding:8px 3px; } .rank-compare .rank-compare-step strong { font-size:12px; } .rank-compare .rank-compare-step small { font-size:10px; } .rank-compare .rank-compare-arrow { font-size:14px; } }
        /* v10：僅限 0010 組合呈現，所有模型計算維持現況 */
        .g10-v10-lead { color:#526b82; font-size:15px; line-height:1.6; margin:7px 0 17px; }
        .g10-v10-flow { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:10px; margin:0 0 23px; }
        .g10-v10-flow-step { background:#f6f9fc; border:1px solid #e2eaf2; border-radius:11px; padding:13px 12px; }
        .g10-v10-flow-step strong { display:block; color:#385b7c; font-size:14px; margin-bottom:5px; }
        .g10-v10-flow-step small { display:block; font-size:12px; color:#6d8193; line-height:1.45; }
        .g10-v10-title { font-size:21px; font-weight:800; color:#365471; margin:21px 0 12px; }
        .g10-v10-metrics { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:11px; margin:8px 0 17px; }
        .g10-v10-metric { border:1px solid #dce8f1; border-radius:12px; background:#f9fbfe; padding:14px 13px; min-width:0; }
        .g10-v10-metric .g10-v10-label { display:block; color:#718396; font-size:12px; font-weight:700; }
        .g10-v10-metric .shiny-text-output { display:block; color:#365c7c; font-size:25px; font-weight:800; margin-top:7px; white-space:nowrap; }
        .g10-v10-main { display:grid; grid-template-columns:minmax(0,0.92fr) minmax(0,1.28fr); gap:15px; align-items:start; }
        .g10-v10-panel { border:1px solid #e0e9f1; background:#fff; border-radius:13px; padding:15px 14px; min-width:0; }
        .g10-v10-panel h4 { color:#405f7b; font-weight:750; font-size:16px; margin:0 0 10px; }
        .g10-v10-panel .table { font-size:13px; }
        .g10-v10-panel .table th,.g10-v10-panel .table td { white-space:nowrap; }
        .g10-v10-panel .table-responsive { overflow-x:auto; }
        .g10-v10-caption { color:#798a9c; font-size:12px; line-height:1.6; margin:10px 0 14px; }
        details.g10-v10-expand { border:1px solid #dee8f1; border-radius:11px; background:#fcfdff; margin:12px 0; overflow:hidden; }
        details.g10-v10-expand > summary { cursor:pointer; color:#446d95; font-weight:750; font-size:14px; padding:13px 16px; }
        details.g10-v10-expand[open] > summary { border-bottom:1px solid #e3eaf1; }
        .g10-v10-expand-body { padding:13px 16px 17px; overflow-x:auto; }
        .g10-v10-note { background:#f5f8fb; border-left:4px solid #88accd; padding:12px 15px; color:#61778b; font-size:13px; line-height:1.65; border-radius:8px; margin:14px 0; }
        .g10-v10-subtle { color:#72849a; font-size:13px; line-height:1.6; }
        @media(max-width:1160px) { .g10-v10-main { grid-template-columns:1fr; } }
        @media(max-width:750px) { .g10-v10-flow { grid-template-columns:1fr; } .g10-v10-metrics { grid-template-columns:repeat(2,minmax(0,1fr)); } .g10-v10-metric .shiny-text-output { font-size:21px; } }
        /* v11：0010 本期持股配置直接顯示於第一屏，長條由實際持股權重產生 */
        .g10-v11-head { margin:4px 0 13px; }
        .g10-v11-head h3 { color:#31516d; font-size:25px; font-weight:800; margin:0 0 7px; }
        .g10-v11-head p { color:#677b8d; font-size:14px; margin:0; line-height:1.5; }
        .g10-v11-layout { display:grid; grid-template-columns:minmax(0,1.05fr) minmax(0,1.25fr); gap:14px; align-items:start; margin:12px 0 9px; }
        .g10-v11-pane { border:1px solid #dbe7f0; border-radius:14px; padding:16px; background:#fff; min-width:0; }
        .g10-v11-pane h4 { margin:0 0 13px; color:#35536e; font-size:17px; font-weight:800; }
        .g10-v11-row { display:grid; grid-template-columns:minmax(118px,1.2fr) minmax(60px,2fr) 55px; align-items:center; gap:8px; margin:9px 0; min-height:24px; }
        .g10-v11-name { color:#365773; font-size:12px; line-height:1.35; overflow-wrap:anywhere; }
        .g10-v11-track { height:15px; width:100%; border-radius:5px; background:#eef3f8; overflow:hidden; }
        .g10-v11-fill { height:100%; border-radius:5px; background:#4a83bb; min-width:2px; }
        .g10-v11-value { font-size:13px; font-weight:800; text-align:right; color:#315b7d; white-space:nowrap; }
        .g10-v11-pane .table { font-size:12px; margin-bottom:5px; }
        .g10-v11-pane .table td,.g10-v11-pane .table th { white-space:nowrap; }
        .g10-v11-pane .table-responsive { overflow-x:auto; }
        .g10-v11-subnote { color:#7b8c9e; font-size:12px; margin:10px 0 0; line-height:1.6; }
        .g10-v11-minor { color:#778b9d; font-size:12px; margin:9px 0 13px; }
        .g10-v11-metrics-title { color:#466480; font-size:17px; font-weight:750; margin:19px 0 10px; }
        @media(max-width:1180px) { .g10-v11-layout { grid-template-columns:1fr; } }
        @media(max-width:570px) { .g10-v11-head h3 { font-size:21px; } .g10-v11-pane { padding:12px; } .g10-v11-row { grid-template-columns:minmax(91px,1.1fr) minmax(48px,1.6fr) 47px; gap:5px; } .g10-v11-name,.g10-v11-value { font-size:11px; } }
        /* v12：0010 子頁精簡排版。柔和藍灰＋暖色點綴，不修改其他頁面 */
        .g10-v12 { --pf-ink:#344b60; --pf-muted:#697e90; --pf-line:#dce6ed; --pf-blue:#527fa8; --pf-warm:#c4a07c; color:var(--pf-ink); }
        .g10-v12 .g10-v12-banner { display:flex; gap:16px; justify-content:space-between; align-items:center; padding:19px 22px; border:1px solid #dce7ef; border-radius:15px; background:linear-gradient(110deg,#f0f6fb 0%,#f7fafd 72%,#fbf7f2 100%); margin:0 0 16px; }
        .g10-v12 .g10-v12-eyebrow { display:inline-block; font-weight:750; font-size:11px; letter-spacing:1px; color:#6f91ac; margin-bottom:6px; }
        .g10-v12 .g10-v12-banner h3 { color:#2f526e; font-weight:800; font-size:25px; margin:0 0 7px; }
        .g10-v12 .g10-v12-banner p { color:#6d8191; line-height:1.55; font-size:13px; margin:0; }
        .g10-v12 .g10-v12-amount { background:#fff; border:1px solid #d9e5ee; border-radius:12px; padding:10px 14px; min-width:225px; width:240px; flex:none; box-shadow:0 2px 8px rgba(59,87,112,.035); }
        .g10-v12 .g10-v12-amount .form-group { margin:0; }
        .g10-v12 .g10-v12-amount label { font-size:12px; color:#59758d; font-weight:750; }
        .g10-v12 .g10-v12-amount input { border-color:#bfd1e0; font-size:18px; font-weight:750; color:#315674; background:#fcfdff; height:39px; }
        .g10-v12 .g10-v12-amount small { color:#8798a7; font-size:11px; display:block; margin-top:6px; line-height:1.4; }
        .g10-v12 .g10-v12-top-grid { display:grid; grid-template-columns:minmax(0,1.25fr) minmax(0,.95fr); gap:14px; align-items:start; }
        .g10-v12 .g10-v12-card { background:#fff; border:1px solid var(--pf-line); border-radius:14px; padding:17px 18px; min-width:0; }
        .g10-v12 .g10-v12-card h4 { color:#365770; font-size:17px; font-weight:800; margin:0 0 9px; }
        .g10-v12 .g10-v12-card-sub { color:#7e90a0; font-size:12px; margin:0 0 12px; line-height:1.6; }
        .g10-v12 .g10-v12-weight-card { border-top:3px solid #85a7c4; }
        .g10-v12 .g10-v11-row { grid-template-columns:minmax(120px,1.1fr) minmax(78px,2.1fr) 58px; margin:9px 0; }
        .g10-v12 .g10-v11-track { background:#ebf1f6; }
        .g10-v12 .g10-v11-fill { background:linear-gradient(90deg,#82a8c9,#527fa8); }
        .g10-v12 .g10-v12-side { display:flex; flex-direction:column; gap:13px; min-width:0; }
        .g10-v12 .g10-v10-metrics { grid-template-columns:repeat(2,minmax(0,1fr)); margin:4px 0 0; gap:10px; }
        .g10-v12 .g10-v10-metric { background:#f6f9fc; border-color:#e3ebf1; padding:14px 12px; }
        .g10-v12 .g10-v10-metric:nth-child(3) { background:#f8f9f8; }
        .g10-v12 .g10-v10-metric:nth-child(4) { background:#fbf8f4; }
        .g10-v12 .g10-v10-metric .shiny-text-output { font-size:22px; }
        .g10-v12 .g10-v12-mini-flow { background:#f7fafc; border:1px solid #e2e9ef; padding:13px 14px; border-radius:12px; }
        .g10-v12 .g10-v12-mini-flow strong { display:block; font-size:12px; color:#54738e; margin-bottom:8px; }
        .g10-v12 .g10-v12-steps { display:flex; align-items:center; gap:7px; }
        .g10-v12 .g10-v12-steps span { border:1px solid #dee8ef; background:#fff; color:#547188; border-radius:7px; padding:7px 5px; flex:1; text-align:center; font-weight:700; font-size:12px; white-space:nowrap; }
        .g10-v12 .g10-v12-steps i { color:#8ca6b7; font-size:14px; font-style:normal; }
        .g10-v12 .g10-v12-table-card { margin-top:15px; border-top:3px solid #b2bfc9; }
        .g10-v12 .g10-v12-table-wrap { overflow-x:auto; }
        .g10-v12 .g10-v12-table-wrap .table { font-size:13px; margin:0; }
        .g10-v12 .g10-v12-table-wrap .table th,.g10-v12 .g10-v12-table-wrap .table td { white-space:nowrap; padding:9px 11px; }
        .g10-v12 .g10-v12-table-wrap .table > thead > tr > th { background:#f0f5f8; color:#48647e; border-bottom:2px solid #d5e2e9; }
        .g10-v12 .g10-v12-table-wrap .table-striped > tbody > tr:nth-of-type(odd) { background:#fbfcfd; }
        .g10-v12 .g10-v12-table-foot { font-size:12px; color:#8091a0; margin:11px 0 0; line-height:1.6; }
        .g10-v12 .g10-v12-explore-title { color:#385773; font-weight:800; font-size:19px; margin:23px 0 5px; }
        .g10-v12 .g10-v12-explore-lead { font-size:12px; color:#8393a0; margin-bottom:12px; }
        .g10-v12 details.g10-v12-expand { border:1px solid #dce5ed; border-radius:12px; background:#fff; margin:11px 0; overflow:hidden; box-shadow:0 2px 7px rgba(49,76,101,.025); }
        .g10-v12 details.g10-v12-expand > summary { display:flex; gap:13px; align-items:center; cursor:pointer; padding:15px 17px; list-style:none; background:#f8fafc; transition:background .18s ease; }
        .g10-v12 details.g10-v12-expand > summary::-webkit-details-marker { display:none; }
        .g10-v12 details.g10-v12-expand > summary:hover { background:#f0f6fa; }
        .g10-v12 details.g10-v12-expand > summary:focus-visible { outline:2px solid #8eb3cf; outline-offset:-3px; }
        .g10-v12 details.g10-v12-expand[open] > summary { background:#f2f7fa; border-bottom:1px solid #e0e9ef; }
        .g10-v12 .g10-v12-summary-icon { display:flex; align-items:center; justify-content:center; width:35px; height:35px; border-radius:10px; flex:none; background:#e6eff6; color:#48739a; font-size:17px; font-weight:700; }
        .g10-v12 .g10-v12-summary-icon.warm { background:#f4eee7; color:#a88763; }
        .g10-v12 .g10-v12-summary-copy { flex:1; min-width:0; }
        .g10-v12 .g10-v12-summary-copy strong { display:block; font-weight:800; color:#365770; font-size:14px; margin-bottom:3px; }
        .g10-v12 .g10-v12-summary-copy small { display:block; font-size:12px; line-height:1.5; font-weight:400; color:#8192a2; }
        .g10-v12 .g10-v12-chevron { color:#718ea5; font-size:20px; transform:rotate(0deg); transition:transform .18s; }
        .g10-v12 details.g10-v12-expand[open] .g10-v12-chevron { transform:rotate(180deg); }
        .g10-v12 .g10-v10-expand-body { padding:17px 19px 20px; }
        .g10-v12 .g10-v10-note { margin-top:20px; }
        @media(max-width:1080px) { .g10-v12 .g10-v12-top-grid { grid-template-columns:1fr; } }
        @media(max-width:720px) { .g10-v12 .g10-v12-banner { flex-direction:column; align-items:stretch; padding:16px; } .g10-v12 .g10-v12-amount { width:100%; min-width:0; } .g10-v12 .g10-v12-card { padding:13px; } .g10-v12 .g10-v12-summary-copy small { font-size:11px; } }
        /* v13：0010 組合資訊順序修正與更清晰的展開卡片；不影響其它頁面 */
        .g10-v13 { --pf-ink:#344b60; --pf-line:#dce6ed; }
        .g10-v13 .g10-v13-head { border-radius:14px; padding:19px 22px; margin:0 0 18px; background:linear-gradient(110deg,#edf4f9,#f8fafc 72%,#f8f6f2); border:1px solid #dbe5ed; border-left:5px solid #6d94b5; }
        .g10-v13 .g10-v13-eyebrow { display:block; font-size:11px; font-weight:800; color:#6d91ac; letter-spacing:.7px; margin:0 0 5px; }
        .g10-v13 .g10-v13-head h3 { color:#2e506d; font-size:24px; font-weight:800; margin:0 0 5px; }
        .g10-v13 .g10-v13-head p { color:#6a7e90; font-size:13px; margin:0; line-height:1.6; }
        .g10-v13 .g10-v13-block { background:#fff; border:1px solid #dce6ee; border-radius:13px; padding:17px 20px; margin:0 0 15px; min-width:0; box-shadow:0 3px 12px rgba(48,82,108,.04); }
        .g10-v13 .g10-v13-block-top { display:flex; align-items:center; gap:9px; margin:0 0 12px; }
        .g10-v13 .g10-v13-block-num { border-radius:6px; padding:5px 7px; background:#e7f0f7; color:#426c91; font-size:11px; font-weight:800; }
        .g10-v13 .g10-v13-block h4 { color:#365a78; font-size:17px; font-weight:800; margin:0; }
        .g10-v13 .g10-v13-block-sub { color:#7d90a1; font-size:12px; margin:0 0 13px; line-height:1.55; }
        .g10-v13 .g10-v10-metrics { grid-template-columns:repeat(4,minmax(0,1fr)); gap:11px; margin:0; }
        .g10-v13 .g10-v10-metric { background:#f4f8fb; border:1px solid #e1eaf1; border-radius:10px; padding:14px 15px; }
        .g10-v13 .g10-v10-metric:nth-child(2) { background:#f1f6fa; }
        .g10-v13 .g10-v10-metric:nth-child(3) { background:#f6f8f8; }
        .g10-v13 .g10-v10-metric:nth-child(4) { background:#faf7f2; }
        .g10-v13 .g10-v10-metric .shiny-text-output { font-size:25px; font-weight:800; color:#355d7f; }
        .g10-v13 .g10-v13-config { border-left:4px solid #90b3c9; background:#fafcfe; }
        .g10-v13 .g10-v13-config-grid { display:grid; grid-template-columns:minmax(175px,.85fr) minmax(195px,1fr) minmax(270px,1.25fr); gap:18px; align-items:start; }
        .g10-v13 .g10-v13-config-grid .form-group { margin-bottom:4px; }
        .g10-v13 .g10-v13-config-grid label { color:#45657f; font-size:13px; font-weight:750; }
        .g10-v13 .g10-v13-config-grid input[type=number], .g10-v13 .g10-v13-config-grid select { border-color:#b7cddb; background:#fff; color:#2e516f; font-weight:750; height:38px; }
        .g10-v13 .g10-v13-setup-foot { font-size:12px; color:#698195; border-top:1px dashed #d9e5ed; padding-top:11px; margin:10px 0 0; line-height:1.6; }
        .g10-v13 .g10-v13-table { border-top:3px solid #7da2c0; }
        .g10-v13 .g10-v13-table .g10-v12-table-wrap { overflow-x:auto; }
        .g10-v13 .g10-v13-table .table { margin:0; min-width:790px; font-size:13px; }
        .g10-v13 .g10-v13-table .table th, .g10-v13 .g10-v13-table .table td { white-space:nowrap; padding:10px 12px; vertical-align:middle; }
        .g10-v13 .g10-v13-table .table thead th { background:#edf4f8; border-bottom:2px solid #bfd0df; color:#385c79; }
        .g10-v13 .g10-v13-chart { background:#fbfcfe; }
        .g10-v13 .g10-v11-row { grid-template-columns:minmax(150px,.85fr) minmax(160px,2.5fr) 70px; margin:10px 0; }
        .g10-v13 .g10-v11-track { height:15px; }
        .g10-v13 .g10-v11-fill { background:linear-gradient(90deg,#84aac8,#567da4); }
        .g10-v13 .g10-v13-expand-heading { font-size:18px; color:#365a79; font-weight:800; margin:22px 0 5px; }
        .g10-v13 .g10-v13-expand-sub { color:#8090a0; font-size:12px; margin:0 0 13px; }
        .g10-v13 details.g10-v13-expand { margin:12px 0; border:1px solid #d5e2ed; border-left:5px solid #82a7c5; border-radius:13px; background:white; overflow:hidden; box-shadow:0 4px 12px rgba(56,86,110,.06); }
        .g10-v13 details.g10-v13-expand.warm { border-left-color:#b49b7d; }
        .g10-v13 details.g10-v13-expand > summary { display:flex; align-items:center; gap:15px; padding:17px 20px; background:#f4f8fb; list-style:none; cursor:pointer; transition:background .2s; }
        .g10-v13 details.g10-v13-expand.warm > summary { background:#faf7f3; }
        .g10-v13 details.g10-v13-expand > summary::-webkit-details-marker { display:none; }
        .g10-v13 details.g10-v13-expand > summary:hover { background:#eaf3f9; }
        .g10-v13 details.g10-v13-expand.warm > summary:hover { background:#f4ece4; }
        .g10-v13 details.g10-v13-expand > summary:focus-visible { outline:3px solid #92bad5; outline-offset:-3px; }
        .g10-v13 .g10-v13-exp-icon { display:flex; justify-content:center; align-items:center; width:43px; height:43px; flex:none; border-radius:12px; background:#dfeef7; color:#3f6f94; font-size:21px; font-weight:750; }
        .g10-v13 .g10-v13-expand.warm .g10-v13-exp-icon { background:#f1e7da; color:#9d7c5b; }
        .g10-v13 .g10-v13-exp-copy { min-width:0; flex:1; }
        .g10-v13 .g10-v13-exp-copy strong { display:block; color:#2f516e; font-size:16px; font-weight:800; margin:0 0 4px; }
        .g10-v13 .g10-v13-exp-copy small { display:block; color:#6e8294; font-size:12px; line-height:1.5; font-weight:450; }
        .g10-v13 .g10-v13-exp-action { border:1px solid #a9c6d9; background:#fff; color:#3e7195; border-radius:9px; padding:8px 10px; white-space:nowrap; font-size:12px; font-weight:750; }
        .g10-v13 .g10-v13-exp-action .when-open { display:none; }
        .g10-v13 details.g10-v13-expand[open] > summary { border-bottom:1px solid #dce7ef; }
        .g10-v13 details.g10-v13-expand[open] .g10-v13-exp-action { background:#e7f1f7; }
        .g10-v13 details.g10-v13-expand[open] .g10-v13-exp-action .when-open { display:inline; }
        .g10-v13 details.g10-v13-expand[open] .g10-v13-exp-action .when-closed { display:none; }
        .g10-v13 details.g10-v13-expand .g10-v10-expand-body { padding:18px 21px 23px; }
        @media(max-width:1000px) { .g10-v13 .g10-v13-config-grid { grid-template-columns:repeat(2,minmax(0,1fr)); } .g10-v13 .g10-v13-config-grid > div:last-child { grid-column:1 / -1; } }
        @media(max-width:740px) { .g10-v13 .g10-v13-block { padding:14px; } .g10-v13 .g10-v10-metrics { grid-template-columns:repeat(2,minmax(0,1fr)); } .g10-v13 .g10-v13-config-grid { grid-template-columns:1fr; gap:9px; } .g10-v13 .g10-v13-config-grid > div:last-child { grid-column:auto; } .g10-v13 .g10-v11-row { grid-template-columns:minmax(90px,1fr) minmax(60px,1.6fr) 54px; gap:7px; } .g10-v13 .g10-v13-exp-action { padding:7px 8px; font-size:11px; } .g10-v13 .g10-v13-exp-copy strong { font-size:14px; } }
        /* v14：持有追蹤的組合摘要與三種資金配置比較（只影響 0010 組合） */
        .g10-v13 .g10-v14-summary-grid { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:12px; margin:15px 0 18px; }
        .g10-v13 .g10-v14-summary-card { background:#f6f9fc; border:1px solid #dfe8ef; border-radius:11px; padding:14px 16px; min-width:0; }
        .g10-v13 .g10-v14-summary-card:nth-child(2) { background:#f8faf9; }
        .g10-v13 .g10-v14-summary-card:nth-child(3) { background:#faf8f5; }
        .g10-v13 .g10-v14-summary-card > span { display:block; font-size:12px; font-weight:700; color:#6a8294; margin-bottom:8px; }
        .g10-v13 .g10-v14-summary-card .shiny-html-output { font-size:23px; font-weight:800; color:#395f7c; line-height:1.3; }
        .g10-v13 .g10-v14-positive { color:#337B65 !important; }
        .g10-v13 .g10-v14-negative { color:#B45F65 !important; }
        .g10-v13 .g10-v14-title { margin:22px 0 8px; font-size:17px; font-weight:800; color:#375d7b; }
        .g10-v13 .g10-v14-explain { margin:0 0 12px; font-size:12px; color:#718496; line-height:1.6; }
        .g10-v13 .g10-v14-period { background:#f1f6fa; border:1px solid #e1e9ef; border-radius:8px; padding:10px 13px; color:#53738b; font-size:12px; line-height:1.6; }
        .g10-v13 .g10-v14-summary-card .shiny-html-output:empty { min-height:30px; }
        .g10-v13 .g10-v14-track-table .table { min-width:1100px; }
        .g10-v13 .g10-v14-track-table .table tbody tr:last-child { background:#eaf3f9 !important; color:#345a78; font-weight:800; border-top:2px solid #9fbfd5; }
        @media(max-width:760px) { .g10-v13 .g10-v14-summary-grid { grid-template-columns:1fr; } }
        /* v24：全體樣本外 MAE 誤差幅度，比單純的勝出股票數多一個直觀尺度 */
        .v15-validation .v24-error-interpretation { margin-top:5px; }
        /* v23：模型驗證圖表的簡短讀圖提示 */
        .v15-validation .v23-howto { font-size:12px; line-height:1.7; color:#566f83; background:#f7fafc; border-left:3px solid #a4bccc; border-radius:5px; padding:9px 12px; margin:7px 0 14px; }
        .v15-validation .v23-howto strong { font-weight:750; color:#42627b; }
        .v15-validation .v23-sample-note { background:#f6f8fa; border:1px solid #e2e9ef; border-radius:9px; color:#657f90; font-size:12px; padding:10px 13px; line-height:1.75; margin:10px 0 13px; }
        /* v22：全體優先的樣本外模型比較；只影響模型驗證頁 */
        .v15-validation .v22-block { border:1px solid #dbe6ee; border-radius:14px; padding:19px 20px; background:#fff; margin:13px 0 23px; }
        .v15-validation .v22-top { border-top:4px solid #7e9fb8; background:linear-gradient(120deg,#f7fafc,#fff 62%); }
        .v15-validation .v22-title { font-size:19px; font-weight:800; color:#355b76; margin:2px 0 7px; }
        .v15-validation .v22-desc { font-size:13px; color:#6a7c8e; line-height:1.7; margin:0 0 14px; }
        .v15-validation .v22-controls { display:flex; align-items:center; flex-wrap:wrap; gap:12px; margin:12px 0 16px; }
        .v15-validation .v22-controls .btn { border-radius:9px; padding:10px 17px; }
        .v15-validation .v22-note { font-size:12px; color:#72869a; line-height:1.65; }
        .v15-validation .v22-kpis { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:12px; margin:12px 0 18px; }
        .v15-validation .v22-kpi { border:1px solid #dee9f0; border-radius:11px; background:#f7fafc; padding:14px 16px; }
        .v15-validation .v22-kpi-label { font-size:12px; color:#728398; margin-bottom:8px; }
        .v15-validation .v22-kpi-num { font-size:22px; font-weight:800; color:#375f7d; line-height:1.2; }
        .v15-validation .v22-kpi-desc { font-size:11px; color:#8797a5; margin-top:6px; }
        .v15-validation .v22-all-note { background:#edf4f8; border-left:4px solid #88a9c1; border-radius:7px; padding:12px 14px; color:#42617a; font-size:13px; line-height:1.7; margin:12px 0; }
        .v15-validation .v22-table-scroll { max-width:100%; overflow-x:auto; }
        .v15-validation .v22-divider { border-top:1px solid #e3e9ee; margin:17px 0; }
        @media(max-width:850px) { .v15-validation .v22-kpis { grid-template-columns:1fr; } .v15-validation .v22-block { padding:14px; } }
        /* v15：模型驗證易讀版，樣式僅作用於 .v15-validation */
        .v15-validation .v15-lead { color:#526d84; font-size:15px; line-height:1.65; margin:7px 0 18px; }
        .v15-validation .v15-selector { border:1px solid #dfe9f2; border-radius:12px; padding:13px 16px 2px; background:#f7fafc; margin:0 0 18px; }
        .v15-validation .v15-selector label { color:#395d79; font-weight:750; }
        .v15-validation .v15-window-note { color:#698094; font-size:13px; line-height:1.6; padding:7px 0 12px; }
        .v15-validation .v15-window-note strong { display:block; color:#466884; }
        .v15-validation .v15-overview { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:15px; margin:8px 0 22px; }
        .v15-validation .v15-result-card { border:1px solid #dce7ef; border-radius:13px; padding:16px 19px; min-width:0; background:#f9fbfd; }
        .v15-validation .v15-result-primary { border-top:4px solid #7d9fbf; }
        .v15-validation .v15-result-secondary { border-top:4px solid #b8a68c; background:#fcfbf9; }
        .v15-validation .v15-result-kicker { font-size:12px; color:#6f8294; font-weight:800; margin-bottom:8px; }
        .v15-validation .v15-key-number { display:block; color:#365d7d; font-size:22px; font-weight:800; line-height:1.4; }
        .v15-validation .v15-key-copy { margin:6px 0 0; font-size:13px; color:#4d667a; line-height:1.65; }
        .v15-validation .v15-card-foot { font-size:12px; line-height:1.55; color:#8392a0; margin:9px 0 0; }
        .v15-validation .v15-evidence { border:1px solid #e0e9f0; border-radius:13px; padding:17px 19px; margin:0 0 17px; background:white; }
        .v15-validation .v15-evidence h3 { margin:1px 0 9px; font-size:19px; }
        .v15-validation .v15-plain-note { color:#71869a; font-size:13px; line-height:1.6; margin:7px 0 13px; }
        .v15-validation .v15-footnote { color:#8696a5; font-size:12px; margin:7px 0 0; line-height:1.6; }
        .v15-validation .v15-more-title { font-size:19px; margin:25px 0 8px; }
        .v15-validation details.v15-detail { border:1px solid #d9e5ed; border-radius:12px; overflow:hidden; margin:11px 0; background:white; }
        .v15-validation details.v15-detail > summary { display:flex; align-items:center; gap:14px; cursor:pointer; padding:16px 17px; list-style:none; background:#f6f9fc; }
        .v15-validation details.v15-detail > summary::-webkit-details-marker { display:none; }
        .v15-validation details.v15-detail > summary:hover { background:#edf5fa; }
        .v15-validation details.v15-detail[open] > summary { border-bottom:1px solid #dfe8ef; }
        .v15-validation .v15-detail-icon { flex:none; padding:9px 11px; font-weight:800; color:#577b9b; background:#e7eff6; border-radius:9px; font-size:13px; }
        .v15-validation .v15-detail-copy { flex:1; min-width:0; }
        .v15-validation .v15-detail-copy strong { display:block; color:#345773; font-size:15px; }
        .v15-validation .v15-detail-copy small { display:block; color:#7a8ea0; font-size:12px; line-height:1.55; margin-top:3px; }
        .v15-validation .v15-detail-action { flex:none; border:1px solid #c7d9e7; background:white; color:#557c9e; border-radius:8px; font-size:12px; padding:8px; font-weight:750; }
        .v15-validation details.v15-detail[open] .v15-detail-action { background:#e6f0f6; }
        .v15-validation details.v15-detail[open] .v15-detail-action::after { content:' ▴'; }
        .v15-validation details.v15-detail:not([open]) .v15-detail-action::after { content:' ▾'; }
        .v15-validation .v15-detail-body { padding:18px 20px 21px; }
        .v15-validation .v15-detail-body h4 { color:#3e6380; margin:10px 0 12px; }
        .v15-validation .v15-table-scroll { overflow-x:auto; }
        .v15-validation .v15-scope-note { font-size:12px; color:#6c7e8d; background:#f8fafb; border-left:4px solid #a7bdcd; border-radius:8px; padding:12px 15px; line-height:1.7; margin-top:18px; }
        @media(max-width:880px) { .v15-validation .v15-overview { grid-template-columns:1fr; } }
        @media(max-width:560px) { .v15-validation details.v15-detail > summary { gap:9px; padding:13px 11px; } .v15-validation .v15-detail-action { font-size:11px; padding:6px; } .v15-validation .v15-detail-body { padding:13px; } .v15-validation .v15-evidence { padding:13px; } }
        /* v16：單檔 GARCH 易讀版；僅作用於單檔頁 .g16-single */
        .g16-single { --g16-ink:#34556f; --g16-mute:#728698; --g16-line:#dae6ee; }
        .g16-single .g16-head { border:1px solid #dbe7ef; border-left:5px solid #7f9fbb; background:linear-gradient(100deg,#f1f7fb,#f9fbfc 72%,#fbf8f4); border-radius:13px; padding:17px 20px; margin:12px 0 16px; }
        .g16-single .g16-eyebrow { font-size:11px; color:#668ba9; font-weight:800; letter-spacing:.8px; }
        .g16-single .g16-head h3 { margin:6px 0; font-size:23px; font-weight:800; color:#315773; }
        .g16-single .g16-head p { margin:0; font-size:13px; line-height:1.6; color:#6e8192; }
        .g16-single .g16-controls { background:#fbfcfd; border:1px solid #e1eaf1; border-radius:12px; padding:14px 16px 3px; margin-bottom:15px; }
        .g16-single .g16-controls label { color:#476780; font-size:13px; font-weight:750; }
        .g16-single .g16-horizon { padding-top:4px; }
        .g16-single .g16-horizon span,.g16-single .g16-horizon strong,.g16-single .g16-horizon small { display:block; }
        .g16-single .g16-horizon span { color:#74899b; font-size:12px; }
        .g16-single .g16-horizon strong { color:#355f7c; font-size:16px; margin:4px 0; }
        .g16-single .g16-horizon small { color:#8598a6; font-size:11px; }
        .g16-single .g16-kpis { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:11px; margin-bottom:14px; }
        .g16-single .g16-kpi { background:#f5f9fc; border:1px solid #dce7f0; border-radius:12px; padding:14px; min-width:0; }
        .g16-single .g16-kpi:nth-child(2) { background:#f8fafb; }
        .g16-single .g16-kpi:nth-child(3) { background:#f8f9f7; }
        .g16-single .g16-kpi-state { background:#fbf8f4; border-color:#ebe1d5; }
        .g16-single .g16-kpi > span { display:block; color:#708698; font-size:12px; font-weight:700; }
        .g16-single .g16-kpi > strong { display:block; margin:8px 0 6px; color:#355b79; font-size:24px; line-height:1.25; font-weight:800; overflow-wrap:anywhere; }
        .g16-single .g16-kpi-state > strong { font-size:18px; }
        .g16-single .g16-kpi > strong > .shiny-text-output { font-size:inherit !important; color:inherit; font-weight:inherit; display:inline; }
        .g16-single .g16-kpi small { display:block; color:#8b9aa6; font-size:11px; line-height:1.5; }
        .g16-single .g16-insight { border:1px solid #dce8f0; border-left:4px solid #759fbf; background:#f7fafc; padding:15px 18px; border-radius:11px; margin:0 0 19px; }
        .g16-single .g16-insight-head { color:#385d7c; font-size:14px; font-weight:800; margin-bottom:5px; }
        .g16-single .g16-insight-main { color:#365e7e; font-weight:800; font-size:17px; line-height:1.5; margin:4px 0; }
        .g16-single .g16-insight-sub { color:#687e90; font-size:13px; line-height:1.65; margin:3px 0; }
        .g16-single .g16-graph-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:15px; align-items:start; }
        .g16-single .g16-graph-card { border:1px solid #dfe9f1; border-radius:12px; background:white; padding:15px 16px 8px; min-width:0; }
        .g16-single .g16-graph-tag { color:#7193ad; font-size:11px; font-weight:800; }
        .g16-single .g16-graph-card h4 { color:#385b78; font-size:17px; font-weight:800; margin:5px 0 7px; }
        .g16-single .g16-graph-card p { color:#7f91a1; font-size:12px; line-height:1.6; min-height:38px; margin:0 0 5px; }
        .g16-single .g16-graph-card .shiny-plot-output { max-width:100%; }
        /* v17：每張 GARCH 圖後面的自動讀圖提示；不修改圖表本身 */
        .g16-single .g17-reading { border:1px solid #d9e6ef; border-left:3px solid #91b0c7; border-radius:9px; background:#f5f9fc; padding:10px 12px; margin:4px 0 11px; }
        .g16-single .g17-reading.g17-history { background:#faf8f4; border-color:#e8e0d5; border-left-color:#c7ae90; }
        .g16-single .g17-reading-title { color:#365c77; font-size:12px; font-weight:800; margin:0 0 5px; }
        .g16-single .g17-reading.g17-history .g17-reading-title { color:#78664d; }
        .g16-single .g17-reading-line { color:#526f85; font-size:12px; line-height:1.6; margin:2px 0 3px; }
        .g16-single .g17-reading.g17-history .g17-reading-line { color:#706f66; }
        .g16-single .g17-reading-note { color:#8494a1; font-size:11px; line-height:1.6; margin:5px 0 0; }
        .g16-single .g16-graph-card .g17-reading p { min-height:0; margin:0 0 4px; }
        .g16-single .g16-graph-card .g17-reading .g17-reading-title { color:#365c77; font-weight:800; }
        .g16-single .g16-graph-card .g17-reading.g17-history .g17-reading-title { color:#78664d; }

        .g16-single .g16-foot { background:#fbfaf8; border-left:3px solid #c9b397; border-radius:7px; padding:11px 13px; color:#7a837f; font-size:12px; line-height:1.6; margin:12px 0 22px; }
        .g16-single .g16-more-head { color:#375a77; font-size:19px; font-weight:800; margin:18px 0 5px; }
        .g16-single .g16-more-lead { color:#7e91a0; font-size:12px; margin-bottom:12px; }
        .g16-single details.g16-details { border:1px solid #dce7ef; border-radius:12px; overflow:hidden; background:white; margin:10px 0; }
        .g16-single details.g16-details > summary { cursor:pointer; list-style:none; display:flex; gap:13px; align-items:center; background:#f5f9fc; padding:15px 17px; }
        .g16-single details.g16-details > summary::-webkit-details-marker { display:none; }
        .g16-single details.g16-details > summary:hover { background:#edf5fa; }
        .g16-single details.g16-details > summary:focus-visible { outline:2px solid #8eb2cd; outline-offset:-2px; }
        .g16-single details.g16-details[open] > summary { border-bottom:1px solid #dce7ef; }
        .g16-single .g16-details-num { background:#e4eff6; color:#4c7391; font-weight:800; font-size:13px; padding:9px 11px; border-radius:9px; }
        .g16-single .g16-details-copy { flex:1; min-width:0; }
        .g16-single .g16-details-copy strong { display:block; color:#365a76; font-size:15px; font-weight:800; }
        .g16-single .g16-details-copy small { display:block; color:#7d90a0; font-size:12px; line-height:1.5; margin-top:3px; }
        .g16-single .g16-details-action { flex:none; color:#527a9c; background:white; border:1px solid #c9dce9; border-radius:8px; padding:7px 11px; font-weight:750; font-size:12px; }
        .g16-single details.g16-details[open] .g16-details-action { background:#e8f1f7; }
        .g16-single details.g16-details[open] .g16-details-action::after { content:' ▴'; }
        .g16-single details.g16-details:not([open]) .g16-details-action::after { content:' ▾'; }
        .g16-single .g16-details-body { padding:15px 18px 20px; }
        .g16-single .g16-details-body p { color:#73879a; font-size:12px; line-height:1.65; margin-bottom:12px; }
        .g16-single .g16-table-scroll { overflow-x:auto; }
        @media(max-width:1180px) { .g16-single .g16-graph-grid { grid-template-columns:1fr; } }
        @media(max-width:900px) { .g16-single .g16-kpis { grid-template-columns:repeat(2,minmax(0,1fr)); } }
        @media(max-width:600px) { .g16-single .g16-head { padding:14px; } .g16-single .g16-head h3 { font-size:20px; } .g16-single .g16-kpi { padding:11px; } .g16-single .g16-kpi > strong { font-size:21px; } .g16-single .g16-kpi-state > strong { font-size:16px; } .g16-single details.g16-details > summary { padding:12px; gap:9px; } .g16-single .g16-details-copy strong { font-size:13px; } .g16-single .g16-details-action { padding:6px; } }
        /* v18：全體 GARCH / 季度回測易讀版。僅影響兩個既有子頁。 */
        .g18-panel { padding:10px 0 14px; }
        .g18-panel > h3 { color:#304f68; font-size:24px; font-weight:800; margin:8px 0 8px; }
        .g18-panel > h4 { color:#365c78; font-size:18px; font-weight:750; margin:22px 0 10px; }
        .g18-panel .g18-intro { color:#536e83; font-size:14px; line-height:1.7; margin:4px 0 17px; }
        .g18-panel .g18-hint { color:#77899a; font-size:12px; line-height:1.65; margin:9px 0 13px; }
        .g18-panel .g18-warning { background:#faf8f4; border-left:4px solid #c0ab8d; padding:11px 14px; border-radius:7px; color:#806f56; line-height:1.6; font-size:13px; margin:9px 0 18px; }
        .g18-panel .g18-control-row { background:#f6f9fc; border:1px solid #dce7f0; border-radius:11px; margin:14px 0 17px; padding:13px 15px 2px; max-width:420px; }
        .g18-panel .g18-control-row label { color:#3c607b; font-weight:750; }
        .g18-panel .g18-stat-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:12px; margin:17px 0 20px; }
        .g18-panel .g18-stat { min-width:0; border:1px solid #dae5ec; border-top:3px solid #94b4cc; border-radius:11px; padding:13px 14px; background:#f7fafc; }
        .g18-panel .g18-stat:nth-child(even) { background:#faf9f6; border-top-color:#baa68d; }
        .g18-panel .g18-stat-label { display:block; color:#688092; font-size:12px; margin-bottom:6px; }
        .g18-panel .g18-stat-value { display:block; color:#355b79; font-size:20px; font-weight:800; line-height:1.3; overflow-wrap:anywhere; }
        .g18-panel .g18-stat-sub { display:block; color:#8494a0; font-size:11px; line-height:1.5; margin-top:4px; }
        .g18-panel .g18-placeholder { border:1px dashed #cbdbe6; background:#f8fbfd; padding:20px; border-radius:10px; text-align:center; color:#72889a; font-size:13px; }
        .g18-panel .g18-table-wrap { overflow-x:auto; width:100%; margin:8px 0 17px; }
        .g18-panel .g18-table-wrap table { width:100%; }
        .g18-panel details.g18-detail { border:1px solid #dbe7ee; border-radius:12px; margin:20px 0; background:white; overflow:hidden; }
        .g18-panel details.g18-detail > summary { display:flex; align-items:center; gap:13px; list-style:none; cursor:pointer; padding:15px 16px; background:#f3f8fb; }
        .g18-panel details.g18-detail > summary::-webkit-details-marker { display:none; }
        .g18-panel details.g18-detail > summary:hover { background:#eaf2f8; }
        .g18-panel details.g18-detail[open] > summary { border-bottom:1px solid #deebf1; }
        .g18-panel .g18-detail-icon { background:#e4eff6; border-radius:8px; color:#557a96; font-weight:800; padding:9px 11px; }
        .g18-panel .g18-detail-copy { flex:1; min-width:0; }
        .g18-panel .g18-detail-copy strong { display:block; color:#365b78; font-size:15px; }
        .g18-panel .g18-detail-copy small { display:block; color:#768b9d; line-height:1.6; font-size:12px; margin-top:3px; }
        .g18-panel .g18-detail-action { font-size:12px; color:#527a99; font-weight:750; background:white; border-radius:7px; padding:7px 9px; white-space:nowrap; }
        .g18-panel .g18-detail-content { padding:16px 18px 21px; }
        /* v20：全體 GARCH 單色排名；季度回測樣式保持 v19。 */
        .g19-all-garch .g19-all-chart { overflow-y:auto; max-height:880px; border:1px solid #e0e9f0; border-radius:10px; padding:7px 6px; background:#fff; }
        /* v21：全體 GARCH 才有的獨立選項與閱讀提示，不影響單檔或回測。 */
        .g21-all-garch .g21-setup { background:#f6f9fc; border:1px solid #dce7ef; border-radius:12px; padding:17px 17px 13px; margin:14px 0 12px; }
        .g21-all-garch .g21-run-row { display:flex; flex-wrap:wrap; align-items:flex-end; gap:14px; }
        .g21-all-garch .g21-window-control { width:350px; max-width:100%; }
        .g21-all-garch .g21-window-control .form-group { margin-bottom:9px; }
        .g21-all-garch .g21-window-control label { font-weight:750; color:#365b78; font-size:13px; }
        .g21-all-garch .g21-run-action { padding-bottom:9px; }
        .g21-all-garch .g21-setup-cards { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px; margin-top:7px; }
        .g21-all-garch .g21-setup-card { background:#fff; border:1px solid #e0e8ef; border-radius:9px; padding:10px 12px; min-width:0; }
        .g21-all-garch .g21-setup-card > span { display:block; color:#6e8293; font-size:12px; }
        .g21-all-garch .g21-setup-card > strong { display:block; color:#375b79; font-size:20px; line-height:1.4; margin:4px 0; }
        .g21-all-garch .g21-setup-card small { display:block; color:#8293a0; font-size:11px; line-height:1.55; }
        .g21-all-garch .g21-status { padding:10px 13px; border-radius:9px; font-size:12px; line-height:1.6; margin:12px 0 9px; }
        .g21-all-garch .g21-status-ready { background:#eef5f7; color:#476d7b; border:1px solid #d4e4ea; }
        .g21-all-garch .g21-status-pending { background:#faf7ef; color:#806e4a; border:1px solid #e9dec4; }
        .g21-all-garch .g21-status-empty { background:#f7f9fb; color:#748495; border:1px solid #e2e9ef; }
        .g21-all-garch .g21-reading { display:flex; gap:10px; align-items:baseline; background:#f5f9fc; border-left:3px solid #9cb9cf; padding:11px 13px; border-radius:6px; color:#536e82; font-size:13px; line-height:1.6; margin:12px 0; }
        .g21-all-garch .g21-reading strong { color:#3b617d; white-space:nowrap; }
        @media(max-width:650px) { .g21-all-garch .g21-setup-cards { grid-template-columns:1fr; } .g21-all-garch .g21-reading { display:block; } .g21-all-garch .g21-reading strong { display:block; margin-bottom:4px; } }
        .g20-all-garch .g18-stat-grid { grid-template-columns:repeat(2,minmax(0,1fr)); max-width:740px; }
        .g18-panel .g19-bt-stat-grid { grid-template-columns:repeat(5,minmax(0,1fr)); }
        .g19-all-garch .g18-stat-value { font-size:19px; }
        @media(max-width:1120px) { .g18-panel .g19-bt-stat-grid { grid-template-columns:repeat(3,minmax(0,1fr)); } }
        @media(max-width:950px) { .g18-panel .g18-stat-grid { grid-template-columns:repeat(2,minmax(0,1fr)); } }
        @media(max-width:550px) { .g18-panel .g18-stat-grid { grid-template-columns:1fr; } .g20-all-garch .g18-stat-grid { grid-template-columns:1fr; } .g18-panel .g19-bt-stat-grid { grid-template-columns:1fr; } .g18-panel .g18-stat-value { font-size:18px; } .g18-panel .g18-detail-copy small { font-size:11px; } }

        /* v25｜首頁績效保持小於 0010 / 0050 標題，避免三欄互相擠壓 */
        .home-compare-grid .home-stat > strong {font-size:25px !important; min-width:0; overflow-wrap:anywhere;}
        .home-compare-grid .home-center .home-stat > strong {font-size:20px !important;}
        .home-compare-grid .home-side h2 {font-size:34px;}
        @media(max-width:700px){.home-compare-grid .home-stat > strong{font-size:24px !important;}.home-compare-grid .home-center .home-stat > strong{font-size:19px !important;}}

        /* v26｜GARCH 第二層切換：放入獨立淺色區域，與市場分析主頁籤區隔 */
        .v26-garch-panel {background:#f8fafc;border:1px solid #dce5ec;border-radius:12px;padding:17px 18px;margin:14px 0 20px;}
        .v26-garch-intro {margin:0 0 14px;}
        .v26-garch-intro h3 {font-size:18px;color:#3c5f79;font-weight:700;margin:0 0 7px;}
        .v26-garch-intro p {font-size:12px;color:#697e8c;line-height:1.65;margin:0;}
        .v26-garch-switch > .tabbable > ul.nav-pills {display:inline-flex;flex-wrap:wrap;gap:4px;background:#eaf0f4;padding:5px;border-radius:9px;margin:0 0 18px;float:none;}
        .v26-garch-switch > .tabbable > ul.nav-pills > li {float:none;margin:0;}
        .v26-garch-switch > .tabbable > ul.nav-pills > li > a {font-size:13px;font-weight:600;letter-spacing:0;padding:8px 17px;border-radius:7px;color:#54748b;background:transparent;border:0;}
        .v26-garch-switch > .tabbable > ul.nav-pills > li.active > a,
        .v26-garch-switch > .tabbable > ul.nav-pills > li.active > a:hover {background:#547f9d;color:#fff;}
        .v26-garch-switch > .tabbable > .tab-content {clear:both;}
        @media(max-width:650px){.v26-garch-panel{padding:13px 10px;}.v26-garch-switch > .tabbable > ul.nav-pills{display:flex;}.v26-garch-switch > .tabbable > ul.nav-pills > li > a{padding:8px 10px;font-size:12px;}}
        .v25-main-lead{padding-top:19px;padding-bottom:14px;margin-bottom:13px;}
        .v25-main-lead h2{font-size:23px;margin:0 0 8px;color:#315875;}
        .v25-main-lead p{margin:0;color:#667b8d;line-height:1.75;font-size:13px;}
        .v25-main-lead .v25-method-hint{margin-top:8px;}
        .v25-method-hint{font-size:12px;color:#667f91;line-height:1.7;padding:8px 11px;background:#f5f8fb;border-left:3px solid #aac1d1;border-radius:5px;margin:10px 0;}
        .v25-valid-rank h3{font-size:18px;color:#3b6280;margin:19px 0 10px;}
        .v25-rank-grid{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:11px;margin:14px 0;}
        .v25-rank-card{padding:13px 16px;border:1px solid #dce6ed;background:#f7fafc;border-radius:10px;}
        .v25-rank-card small{display:block;color:#6b8293;font-size:12px;line-height:1.45;}
        .v25-rank-card strong{display:block;font-size:21px;color:#375c78;margin:6px 0;}
        .v25-rank-warning{font-size:12px;color:#846c56;line-height:1.7;background:#faf7f1;padding:11px 13px;border-radius:7px;margin-top:14px;}
        .v25-validate-extra{margin:18px 0 22px;}
        .v25-validate-extra > div{margin-top:12px;}
        .v25-home-expand{margin:10px 0 20px;}
        @media(max-width:750px){.v25-rank-grid{grid-template-columns:1fr;}}
         /* v38：研究功能重組。只標示驗證頁研究章節，不更動任何預測或回測計算。 */
         .v38-weight-section { margin:20px 0; padding:17px 20px; background:#fbfcfe; border:1px solid #dee6ed; border-radius:13px; }
         .v38-weight-section > h3 { margin-top:2px; font-size:20px; }
         .v38-weight-section > .rank-lab { background:transparent; padding:0; margin:0; box-shadow:none; border:0; }
         .v25-validate-extra > h3 { margin:9px 0 13px; font-size:20px; }
        .home-small-note { color:#7b8794; font-size:12px; margin:13px 0 0; }
        .home-legacy { margin-top:4px; }
        @media(max-width:900px) { .home-compare-grid { grid-template-columns:1fr; } .home-center { order:3; } .home-heading { flex-wrap:wrap; } .home-date { white-space:normal; } }

        /* =======================================================
           v35 VISUAL ONLY | E editorial + F bento + G quant tables
           Mist blue-gray / muted green-red / consistent typography
           ======================================================= */
        :root {
          --blue:#3E5870; --blue2:#7894AB; --purple:#8E92AC;
          --green:#337B65; --red:#B45F65; --amber:#A88A63;
          --ink:#253746; --muted:#6B7C8C; --bg:#F7F9FB;
          --card:#FFFFFF; --line:#D8E0E7;
          --g35-up-bg:#EAF4EE; --g35-down-bg:#F9EEEE;
          --g35-shadow:0 3px 14px rgba(32,52,69,.045);
        }
        body {
          background:#F7F9FB;
          color:var(--ink); line-height:1.62;
          font-family:-apple-system,BlinkMacSystemFont,'Segoe UI','Microsoft JhengHei','Noto Sans TC',sans-serif;
          font-variant-numeric:tabular-nums;
        }
        .container-fluid {max-width:1500px;padding:23px 30px 48px;}
        .hero {
          background:linear-gradient(112deg,#F0F4F7 0%,#F6F8FA 68%,#FFFFFF 100%);
          color:var(--ink); border:1px solid #D8E2E9;
          border-left:5px solid #3E5870; border-radius:14px;
          padding:25px 29px; margin-bottom:16px; box-shadow:none;
        }
        .dashboard-title {font-size:30px;font-weight:760;letter-spacing:-.45px;color:#253746;}
        .dashboard-subtitle {font-size:14px;line-height:1.8;color:#637789;max-width:960px;}
        .hero-badge {font-size:12px;font-weight:600;background:#FFFFFF;border:1px solid #DCE4EB;color:#6B7C8C;}
        .nav-tabs {background:#FFFFFF;border:1px solid #E1E7EC;box-shadow:none;padding:5px;border-radius:11px;margin-bottom:18px;}
        .nav-tabs > li > a {color:#617587;font-weight:650;padding:11px 17px;border-radius:8px;transition:background .15s ease;}
        .nav-tabs > li > a:hover {background:#F0F4F7;color:#3E5870;}
        .nav-tabs > li.active > a,.nav-tabs > li.active > a:hover,.nav-tabs > li.active > a:focus {
          background:#3E5870;color:#FFFFFF;box-shadow:none;border-radius:8px;
        }
        .tabbable > .nav-pills {display:flex;flex-wrap:wrap;gap:5px;margin-bottom:17px;}
        .tabbable > .nav-pills > li {float:none;margin:0;}
        .tabbable > .nav-pills > li > a {background:#EDF2F5;color:#60798B;font-weight:620;border-radius:8px;padding:9px 16px;}
        .tabbable > .nav-pills > li.active > a,.tabbable > .nav-pills > li.active > a:hover,.tabbable > .nav-pills > li.active > a:focus {
          background:#3E5870;color:#FFFFFF;
        }
        .section-box {background:#FFFFFF;border:1px solid var(--line);border-radius:14px;padding:23px 25px;margin-bottom:17px;box-shadow:var(--g35-shadow);}
        .section-box h2 {color:#2F4658;font-size:23px;letter-spacing:-.3px;font-weight:760;}
        .section-box h3,.section-box h4 {color:#3E5870;}
        .page-description {font-size:14px;color:#6B7C8C;line-height:1.75;}
        .v25-main-lead {background:transparent;border:none;box-shadow:none;padding:3px 2px 12px;margin-bottom:6px;}
        .v25-main-lead h2 {color:#253746;font-size:24px;}
        .v25-main-lead p {color:#6B7C8C;font-size:13px;}
        .reading-guide,.plot-explanation,.v25-method-hint {background:#F3F6F8;border-left-color:#91A9BA;color:#536D7F;}
        .method-note,.warning-note {background:#FCFAF5;border-color:#E6DCCB;border-left-color:#B7A083;color:#766950;}
        .info-card {background:#FFFFFF;border:1px solid #E1E7EC;border-radius:12px;box-shadow:none;min-height:102px;padding:15px 17px;}
        .info-card:hover {transform:none;box-shadow:0 3px 11px rgba(43,65,83,.05);}
        .info-card-title {color:#718292;font-size:12px;font-weight:650;}
        .info-card-value {color:#354E61;font-size:23px;font-weight:760;}
        .accent-blue {border-top:3px solid #6E8AA1;}
        .accent-purple {border-top:3px solid #9295A9;}
        .accent-green {border-top:3px solid #79A38D;}
        .accent-amber {border-top:3px solid #B6A180;}
        .accent-red {border-top:3px solid #C7898B;}
        .btn-primary,.btn-primary:focus {background:#3E5870;border-color:#3E5870;color:#fff;box-shadow:none;border-radius:8px;font-weight:650;}
        .btn-primary:hover,.btn-primary:active {background:#304A60;border-color:#304A60;color:#fff;}
        .quick-button-row .btn {border:1px solid #D5DFE7;background:#FFFFFF;color:#587188;border-radius:8px;}
        .quick-button-row .btn:hover {background:#EDF3F7;border-color:#9CB2C3;color:#3E5870;}
        .form-control,.selectize-input {border-color:#CCD9E2;border-radius:8px;box-shadow:none;}
        .form-control:focus,.selectize-input.focus {border-color:#7798B1;box-shadow:0 0 0 2px rgba(62,88,112,.10);}
        .table > thead > tr > th {background:#F1F5F7;color:#4D677B;border-bottom:1px solid #D8E2E9;font-weight:720;}
        .table > tbody > tr > td {border-top-color:#E7EDF1;vertical-align:middle;}
        .table-striped > tbody > tr:nth-of-type(odd) {background:#FBFCFD;}
        .table-hover > tbody > tr:hover {background:#F1F6F9;}
        .home-intro .home-side {min-height:0!important;}
        .home-compare-grid {grid-template-columns:minmax(0,1fr) minmax(160px,.66fr) minmax(0,1fr);gap:12px;}
        .home-side {background:#FFFFFF;border:1px solid #DDE6ED;border-radius:12px;padding:15px 19px;box-shadow:none;}
        .home-side-0010 {background:#F2F6F9;border-color:#D8E3EA;border-top:3px solid #3E5870;}
        .home-side-0050 {background:#F7F9FA;border-color:#E1E7EC;border-top:3px solid #91A6B5;}
        .home-center {background:#FFFFFF;border-top:3px solid #C4D1DB;}
        .home-heading h2 {color:#263D50;letter-spacing:-.5px;}
        .home-stat {border-top:1px solid #E4EBF0;padding:10px 0;}
        .home-stat > span {color:#667B8C;font-size:12px;}
        .home-compare-grid .home-stat > strong {font-size:clamp(17px,1.65vw,24px)!important;letter-spacing:-.15px;}
        .home-compare-grid .home-center .home-stat > strong {font-size:clamp(16px,1.45vw,21px)!important;}
        .home-stat > strong span {font-weight:750;}
        .home-qualifier {background:#F4F7F9;color:#627788;border-left:3px solid #9EB3C3;border-radius:7px;}
        .v8-up,.g10-v13 .g10-v14-positive {color:#337B65!important;}
        .v8-down,.g10-v13 .g10-v14-negative {color:#B45F65!important;}
        .v8-flat {color:#3D5366!important;}
        .g10-v13 .g10-v13-head,.g10-v12 .g10-v12-banner {background:linear-gradient(110deg,#EFF4F7,#FAFCFD);border-color:#DAE4EB;border-left-color:#6B889F;}
        .g10-v13 .g10-v13-block,.g10-v12 .g10-v12-card {border-color:#DCE5EC;border-radius:12px;box-shadow:none;}
        .g10-v13 .g10-v10-metric,.g10-v12 .g10-v10-metric {background:#F5F8FA!important;border-color:#E1E8ED;}
        .g10-v13 .g10-v10-metric .shiny-text-output {color:#3E5870;}
        .g10-v12 .g10-v11-fill,.g10-v13 .g10-v11-fill {background:#6587A0;}
        .g10-v13 .g10-v13-block-num,.g10-v12 .g10-v12-summary-icon {background:#E7EEF3;color:#527087;}
        .g10-v13 details.g10-v13-expand {box-shadow:none;border-color:#D9E3E9;border-left-color:#91A9BA;}
        .rank-compare .rank-compare-card {border-color:#DDE6ED;background:#FFFFFF;}
        .rank-compare .rank-compare-card.momentum {background:#F6F9FB;border-top-color:#6689A4;}
        .rank-compare .rank-compare-card.risk {background:#FBFAF7;border-top-color:#B2A087;}
        .g18-panel .g18-stat {background:#F7F9FA!important;border:1px solid #DDE6EC;border-top:3px solid #A5B6C2;border-radius:11px;}
        .g18-panel .g18-stat:nth-child(even) {background:#F7F9FA!important;border-top-color:#A5B6C2;}
        .g18-panel .g18-stat-label {color:#697F90;}
        .g18-panel .g18-stat-value {color:#354E61;}
        .g18-panel .g18-stat.g35-tone-positive {border-top-color:#70A58E;}
        .g18-panel .g18-stat.g35-tone-positive .g18-stat-value {color:#337B65;}
        .g18-panel .g18-stat.g35-tone-negative {border-top-color:#C78B8D;}
        .g18-panel .g18-stat.g35-tone-negative .g18-stat-value {color:#B45F65;}
        .g18-panel .g18-table-wrap {border:1px solid #E1E8ED;border-radius:10px;overflow-x:auto;}
        .g18-panel .g18-table-wrap table {margin:0;min-width:710px;}
        .g18-panel .g18-colored-table td,.g18-panel .g35-colored-table td {font-variant-numeric:tabular-nums;}
        .g18-panel .g35-colored-table td.g35-number {font-weight:720;white-space:nowrap;}
        .g18-panel .g35-colored-table td.g35-positive {color:#337B65;background:rgba(234,244,238,.35);}
        .g18-panel .g35-colored-table td.g35-negative {color:#B45F65;background:rgba(249,238,238,.38);}
        .g18-panel .g35-colored-table td.g35-neutral {color:#647789;}
        .g18-panel .g35-colored-table th,.g18-panel .g35-colored-table td {padding:10px 12px;white-space:nowrap;}
        .g18-panel .g35-colored-table th {font-size:12px;}
        details.method-details {border-color:#E0E7ED;background:#FAFCFD;}
        details.method-details summary {color:#496B83;}
        .dashboard-footer {color:#8292A0;}
        @media(max-width:1000px) {.container-fluid{padding:17px 17px 32px;}}
        @media(max-width:900px) {.home-compare-grid{grid-template-columns:1fr;}.home-center{order:3;}}
        /* ==============================================================
           v37 | Graphite x muted sage / neutral editorial dashboard
           Visual override only: no R calculations or UI identifiers changed.
           1 structural brand hue + neutral surfaces; data colors are semantic.
           ============================================================== */
        :root {
          --v37-ink:#293E42; --v37-main:#435F60; --v37-dark:#314B4C;
          --v37-accent:#65867D; --v37-muted:#667773;
          --v37-bg:#F5F6F4; --v37-soft:#EDF1EE;
          --v37-white:#FFFFFF; --v37-border:#DDE5E1;
          --v37-up:#357D65; --v37-down:#A9555B;
          --v37-bench:#8CA3A7;
          --blue:#435F60; --blue2:#77928A;
          --green:#357D65; --red:#A9555B;
          --ink:#293E42; --muted:#667773;
          --bg:#F5F6F4; --card:#FFFFFF; --line:#DDE5E1;
        }
        body {
          background:#F5F6F4; color:var(--v37-ink);
          -webkit-font-smoothing:antialiased;
        }
        .container-fluid {max-width:1500px;}
        /* Quiet brand header: typography instead of a heavy dark banner. */
        .hero {
          position:relative; background:#F0F3EF; color:#293E42;
          border:1px solid #D7E2DC; border-left:4px solid #54766D;
          border-radius:13px; box-shadow:none; padding:25px 29px;
          margin-bottom:17px;
        }
        .dashboard-title {
          color:#293E42; font-size:29px; line-height:1.24;
          letter-spacing:-.5px; font-weight:800; margin-bottom:8px;
        }
        .dashboard-subtitle {color:#62746F; font-size:14px; line-height:1.6; max-width:1000px;}
        .hero-badge {
          color:#48685F; background:#FFFFFF; border:1px solid #DDE6E0;
          margin-top:13px; padding:5px 10px; box-shadow:none;
        }
        .hero-badge .shiny-text-output {color:#3E6058;}
        /* A small amount of brand color marks the selected destination. */
        .nav-tabs {background:#FFFFFF; border:1px solid #DEE5E1; box-shadow:none;
                   border-radius:12px; padding:7px; margin-bottom:19px;}
        .nav-tabs > li > a {color:#58706B; font-weight:700; border-radius:8px;}
        .nav-tabs > li > a:hover {background:#EDF2EE; color:#304B48;}
        .nav-tabs > li.active > a,
        .nav-tabs > li.active > a:hover,
        .nav-tabs > li.active > a:focus {
          color:#FFFFFF; background:#435F60; box-shadow:none;
        }
        .tabbable > .nav-pills > li > a {
          background:#F0F3F1; color:#4F6963; border-radius:8px; font-weight:650;
        }
        .tabbable > .nav-pills > li.active > a,
        .tabbable > .nav-pills > li.active > a:hover,
        .tabbable > .nav-pills > li.active > a:focus {background:#55776F;color:#FFFFFF;}
        /* Article headings are marked by type scale and whitespace, not blocks. */
        .section-box {
          background:#FFFFFF; border:1px solid #DFE6E1; border-radius:13px;
          box-shadow:0 2px 9px rgba(38,61,58,.028); margin-bottom:18px;
        }
        .section-box > h2 {
          background:transparent; border:0; padding:0 0 10px;
          border-radius:0; border-bottom:1px solid #E6ECE8;
          margin:0 0 16px; color:#2D4545;
          font-size:23px; letter-spacing:-.25px; line-height:1.4;
        }
        .section-box h3 {color:#435F60; font-weight:750;}
        .section-box > h3 {border:0; border-bottom:1px solid #E9EEEA; padding-bottom:8px;}
        .section-box h4 {color:#3E5B57;}
        .page-description {color:#697A77; font-size:14px; line-height:1.65;}
        .v25-main-lead {
          background:#F0F3EF; border:1px solid #DEE7E0;
          border-left:4px solid #6C9184; border-radius:12px;
          box-shadow:none; padding:19px 22px; margin-bottom:17px;
        }
        .v25-main-lead h2 {color:#2C4745; font-size:23px; margin-bottom:7px;}
        .v25-main-lead p {color:#657873; font-size:13px;}
        .reading-guide,.plot-explanation,.v25-method-hint,.home-qualifier {
          background:#F3F6F3; color:#596F67;
          border-left:3px solid #9DB6AB; border-radius:7px;
        }
        .method-note,.warning-note {background:#F9F7F2;border-color:#E9E3D8;
                                   border-left:3px solid #B3A48D;color:#766E60;}
        /* Uniform neutral cards; no decorative purple/yellow/green card backgrounds. */
        .info-card {background:#FBFCFB;border:1px solid #DFE6E2;border-top:2px solid #8EA9A0;
                    border-left:1px solid #DFE6E2;box-shadow:none;}
        .info-card.accent-blue,.info-card.accent-purple,
        .info-card.accent-green,.info-card.accent-amber,.info-card.accent-red {
          background:#FBFCFB;border:1px solid #DFE6E2;
          border-top:2px solid #8EA9A0;
        }
        .info-card:hover {box-shadow:0 3px 10px rgba(38,61,58,.045);transform:none;}
        .info-card-title {color:#637B73; font-weight:720;}
        .info-card-value {color:#344F4D; font-weight:790;}
        .btn-primary,.btn-primary:focus {background:#435F60; border-color:#435F60; box-shadow:none;}
        .btn-primary:hover,.btn-primary:active {background:#314B4C; border-color:#314B4C;}
        .quick-button-row .btn {background:#FFFFFF;border-color:#D1DED8;color:#4D6A61;box-shadow:none;}
        .quick-button-row .btn:hover {background:#F0F4F1;border-color:#AFC8BB;color:#344F49;}
        .form-control,.selectize-input {border-color:#CBD9D1;color:#364D49;}
        .form-control:focus,.selectize-input.focus {border-color:#658B7C;box-shadow:0 0 0 2px rgba(101,139,124,.13);}
        .time-info {background:#F2F6F3;border-color:#E0E9E2;border-left:3px solid #96B3A5;color:#4D695D;}
        /* Quant tables: legible heading, nearly white rows, restrained semantic tones. */
        .table > thead > tr > th {background:#EAF0EC;color:#385950;border-bottom:1px solid #CDDCD2;font-weight:760;}
        .table-striped > tbody > tr:nth-of-type(odd) {background:#FCFDFC;}
        .table-hover > tbody > tr:hover {background:#F2F6F3;}
        /* Portfolio comparison: subtle accents but one coordinated family. */
        .home-heading {border-bottom:1px solid #E7ECE9;padding-bottom:12px;margin-bottom:13px;}
        .home-heading h2 {color:#293E42;}
        .home-window {background:#F0F4F1;border-radius:7px;padding:8px 11px;color:#56736B;}
        .home-side {background:#FFFFFF;border:1px solid #DEE6E1;box-shadow:none;}
        .home-side-0010 {background:#F3F7F4;border-top:3px solid #648D7F;border-color:#DAE6DE;}
        .home-side-0050 {background:#F9FAF9;border-top:3px solid #91A8A7;border-color:#E0E7E4;}
        .home-center {background:#FFFFFF;border-top:3px solid #C8D6CE;border-color:#E0E8E3;}
        .home-side-0010 h2,.home-side-0050 h2,.home-center h2 {
          background:transparent;color:#2D4746;padding:0;border-radius:0;
        }
        .home-side-0050 h2 {color:#617C7E;}
        .home-center h2 {color:#526D66;}
        .home-side-subtitle {color:#70817C;}
        .home-stat {border-color:#E1E9E3;}
        .home-stat > span {color:#637973;}
        .home-stat > strong {color:#304B47;}
        .home-qualifier {background:#F4F6F3;}
        /* Semantic numbers: red/green mean measured performance, not decoration. */
        .v8-up,.g10-v13 .g10-v14-positive {color:#357D65!important;}
        .v8-down,.g10-v13 .g10-v14-negative {color:#A9555B!important;}
        .v8-flat {color:#60746D!important;}
        .g10-v13 .g10-v13-head,.g10-v12 .g10-v12-banner {
          background:#F2F5F2;border:1px solid #E0E8E0;border-left:4px solid #6C9184;
          box-shadow:none;
        }
        .g10-v13 .g10-v13-head h3,.g10-v12 .g10-v12-banner h3 {color:#2C4D46;}
        .g10-v13 .g10-v13-block,.g10-v12 .g10-v12-card {border-color:#E0E7E2;box-shadow:none;}
        .g10-v13 .g10-v13-block-top {background:#F0F4F1;border-radius:8px;padding:10px 12px;margin-bottom:12px;}
        .g10-v13 .g10-v13-block h4 {color:#365650;}
        .g10-v13 .g10-v13-block-num {background:#DFEAE3;color:#4A7161;}
        .g10-v13 .g10-v10-metric,.g10-v12 .g10-v10-metric,
        .g10-v13 .g10-v10-metric:nth-child(2),.g10-v13 .g10-v10-metric:nth-child(3),
        .g10-v13 .g10-v10-metric:nth-child(4) {
          background:#FAFCFA!important;border:1px solid #E0E8E1;
          border-top:2px solid #9CB7A7;
        }
        .g10-v13 .g10-v10-metric .shiny-text-output {color:#354F49;}
        .g10-v13 .g10-v13-config {background:#FDFEFD;border-left:3px solid #A0B8A9;}
        .g10-v12 .g10-v11-fill,.g10-v13 .g10-v11-fill {background:#668D7D;}
        .g10-v13 details.g10-v13-expand {box-shadow:none;border-color:#DFE7E2;border-left:3px solid #95B0A1;}
        .g10-v13 details.g10-v13-expand > summary {background:#F3F6F3;}
        .g10-v13 details.g10-v13-expand.warm {border-left-color:#A9B8AD;}
        .g10-v13 details.g10-v13-expand.warm > summary {background:#F7F8F5;}
        .rank-compare .rank-compare-card.momentum,
        .rank-compare .rank-compare-card.risk {
          background:#FBFCFB;border:1px solid #DFE7E2;border-top:3px solid #87A89B;
        }
        .rank-compare .rank-compare-card.risk {border-top-color:#9EACA8;}
        .rank-compare .rank-compare-card h3 {color:#355C53;}
        /* Backtest: return signs stay readable; every other number stays neutral. */
        .g18-panel .g18-stat,.g18-panel .g18-stat:nth-child(even) {
          background:#FBFCFB!important;border:1px solid #DEE6E0;
          border-top:2px solid #A6BAAC;border-radius:10px;
        }
        .g18-panel .g18-stat-label {color:#637A72;font-weight:700;}
        .g18-panel .g18-stat-value {color:#344C48;font-weight:780;}
        .g18-panel .g18-stat.g35-tone-positive {background:#FBFCFB!important;border-top:2px solid #78A892;}
        .g18-panel .g18-stat.g35-tone-positive .g18-stat-value {color:#357D65;}
        .g18-panel .g18-stat.g35-tone-negative {background:#FBFCFB!important;border-top:2px solid #CC9599;}
        .g18-panel .g18-stat.g35-tone-negative .g18-stat-value {color:#A9555B;}
        .g18-panel .g18-table-wrap {border-color:#DAE5DD;box-shadow:none;}
        .g18-panel .g35-colored-table th {background:#EAF0EC;color:#35584E;border-bottom:1px solid #C8DAD0;}
        .g18-panel .g35-colored-table td.g35-positive {color:#357D65;background:#F1F8F2;}
        .g18-panel .g35-colored-table td.g35-negative {color:#A9555B;background:#FBF2F2;}
        .g18-panel .g35-colored-table td.g35-neutral {color:#586D67;background:transparent;}
        .g18-panel .g18-control-row {background:#F4F7F4;border-color:#E0E9E1;}
        .g16-single .g16-head {background:#F1F5F2;border-left-color:#91ADA1;border-color:#E0E8E0;}
        .g21-all-garch .g21-setup,.v15-validation .v22-top {background:#F5F7F4;border-color:#E0E7E2;}
        .v15-validation .v22-kpi {background:#FAFCFA;border-color:#DFE7E1;}
        .v15-validation .v15-result-primary,.v15-validation .v15-result-secondary {
          background:#FBFCFA;border-top-color:#91ACA0;
        }
        .v15-validation .v15-result-secondary {border-top-color:#B0BEB2;}
        details.method-details {border-color:#E0E7E1;background:#F8FAF8;}
        details.method-details summary {color:#42695A;}
        details.method-details[open] {background:#FFFFFF;}
        .dashboard-footer {color:#70817C;}
        /* Responsive rhythm matches existing page layout. */
        @media(max-width:900px) {.home-compare-grid {grid-template-columns:1fr;}.home-center {order:3;}}
        @media(max-width:600px) {
          .hero {padding:19px 16px;}
          .dashboard-title {font-size:24px;}
          .section-box > h2 {font-size:20px;}
          .v25-main-lead {padding:15px;}
          .g10-v13 .g10-v13-block-top {padding:9px 10px;}
        }
        @media(max-width:600px) {
          .container-fluid{padding:12px 10px 28px;}
          .hero{padding:19px 17px;border-radius:11px;}
          .dashboard-title{font-size:24px;}
          .section-box{padding:16px 14px;border-radius:11px;}
          .nav-tabs>li>a{padding:9px 11px;font-size:12px;}
          .home-compare-grid .home-stat>strong{font-size:21px!important;}
          .home-compare-grid .home-center .home-stat>strong{font-size:19px!important;}
          .g18-panel .g18-stat-grid{gap:8px;}
          .g18-panel .g18-stat{padding:12px 13px;}
        }


        /* ================================================================
           v39 | Classic financial blue: conservative real-dashboard styling.
           Semantic colors are reserved for Taiwan market returns:
           positive = muted red; negative = muted green.
           Blue/orange identify 0010/0050, regardless of the return sign.
           No changes to R calculations or the Shiny navigation structure.
           ================================================================ */
        :root {
          --blue:#365F87; --blue2:#688BA9; --purple:#7086A6;
          --ink:#283C50; --muted:#617587; --bg:#F4F7FA;
          --card:#FFFFFF; --line:#DFE7EF;
          --red:#C04F58; --green:#278066; --amber:#CF9448;
          --v39-primary:#365F87; --v39-dark:#264460;
          --v39-soft:#E6EEF5; --v39-bg:#F4F7FA;
          --v39-0010:#365F87; --v39-0050:#CF9448;
          --v39-positive:#C04F58; --v39-negative:#278066;
        }
        body {background:#F4F7FA; color:#283C50; line-height:1.6;}
        .container-fluid {max-width:1500px;padding:21px 28px 44px;}
        .hero {
          background:linear-gradient(110deg,#EAF1F7 0%,#F7F9FB 72%,#FFFFFF 100%);
          border:1px solid #D8E3ED; border-left:4px solid #365F87;
          border-radius:13px; box-shadow:none; padding:22px 26px;
        }
        .dashboard-title {font-size:29px;font-weight:780;color:#223C56;letter-spacing:-.35px;}
        .dashboard-subtitle {color:#5F758A;font-size:14px;max-width:1030px;}
        .hero-badge {background:#FFFFFF;color:#637C90;border:1px solid #D7E2EB;}
        /* Main nav is a calm white strip; only the active tab is blue. */
        .nav-tabs {background:#FFFFFF;border:1px solid #DEE7EF;box-shadow:none;border-radius:11px;padding:5px;}
        .nav-tabs>li>a {color:#567087;font-weight:690;border-radius:8px;}
        .nav-tabs>li>a:hover {background:#EFF4F8;color:#315E87;}
        .nav-tabs>li.active>a,.nav-tabs>li.active>a:hover,.nav-tabs>li.active>a:focus {
          background:#365F87;color:#FFFFFF;box-shadow:none;
        }
        .tabbable>.nav-pills>li>a {background:#EDF3F8;color:#526E86;}
        .tabbable>.nav-pills>li.active>a,.tabbable>.nav-pills>li.active>a:hover,.tabbable>.nav-pills>li.active>a:focus {
          background:#365F87;color:#FFFFFF;
        }
        .section-box {background:#FFFFFF;border:1px solid #DFE7EF;border-radius:13px;
                      box-shadow:0 2px 9px rgba(34,65,94,.04);margin-bottom:18px;}
        .section-box>h2 {font-size:22px;color:#254764;border-bottom:1px solid #E1EAF1;
                         margin:0 0 16px;padding:0 0 10px;}
        .section-box h3,.section-box>h3,.section-box h4 {color:#365F87;border-color:#E4EBF2;}
        .page-description {color:#687D8D;}
        .v25-main-lead {background:#EFF4F8;border:1px solid #DCE7F0;border-left:4px solid #6B90AD;
                        padding:18px 21px;border-radius:11px;margin-bottom:17px;}
        .v25-main-lead h2 {color:#254764;}
        .v25-main-lead p {color:#667D90;}
        .reading-guide,.plot-explanation,.v25-method-hint,.home-qualifier {
          background:#F2F6FA;color:#5B7389;border-left:3px solid #90ADC4;
        }
        .method-note,.warning-note {background:#FBF9F4;border-color:#EAE0D1;
                                    border-left:3px solid #C0A681;color:#746A58;}
        .info-card,.info-card.accent-blue,.info-card.accent-purple,
        .info-card.accent-green,.info-card.accent-amber,.info-card.accent-red {
          background:#FFFFFF;border:1px solid #DFE7EF;border-top:2px solid #86A4BC;box-shadow:none;
        }
        .info-card:hover {box-shadow:0 3px 11px rgba(34,65,94,.06);transform:none;}
        .info-card-title {color:#6E8092;}
        .info-card-value {color:#294963;}
        .btn-primary,.btn-primary:focus {background:#365F87;border-color:#365F87;color:#FFFFFF;}
        .btn-primary:hover,.btn-primary:active {background:#264460;border-color:#264460;color:#FFFFFF;}
        .quick-button-row .btn {background:#FFFFFF;border-color:#D2DEE8;color:#4B6C86;}
        .quick-button-row .btn:hover {background:#EDF4FA;border-color:#9DB6CB;color:#365F87;}
        .form-control,.selectize-input {border-color:#CBD9E6;color:#2B4356;}
        .form-control:focus,.selectize-input.focus {border-color:#6A95B6;box-shadow:0 0 0 2px rgba(54,95,135,.13);}
        .time-info {background:#EFF5FA;border-color:#DCE8F1;border-left:3px solid #8AABC4;color:#496C87;}
        .table>thead>tr>th {background:#EAF1F7;color:#315570;border-bottom:1px solid #C9D9E6;}
        .table-striped>tbody>tr:nth-of-type(odd) {background:#FCFDFE;}
        .table-hover>tbody>tr:hover {background:#F1F6FA;}
        .home-heading {border-bottom:1px solid #E4ECF2;}
        .home-heading h2 {color:#264763;}
        .home-window {background:#EFF4F8;color:#57748B;}
        .home-side {background:#FFFFFF;border:1px solid #DDE7EF;}
        .home-side-0010 {background:#F3F8FC;border-top:3px solid #365F87;border-color:#D9E6F0;}
        .home-side-0050 {background:#FFF9F2;border-top:3px solid #CF9448;border-color:#EDE1D1;}
        .home-center {background:#FFFFFF;border-top:3px solid #A6BACB;border-color:#DFE7EF;}
        .home-side-0010 h2,.home-side-0050 h2,.home-center h2 {color:#294B68;}
        .home-side-0050 h2 {color:#9D702E;}
        .home-stat {border-color:#E2E9EF;}
        .home-stat>span {color:#64788B;}
        .home-stat>strong {color:#29465E;}
        /* One consistent Taiwan stock-market convention. */
        .v8-up,.g10-v13 .g10-v14-positive {color:#C04F58!important;}
        .v8-down,.g10-v13 .g10-v14-negative {color:#278066!important;}
        .v8-flat {color:#566C7F!important;}
        .g10-v13 .g10-v13-head,.g10-v12 .g10-v12-banner {
          background:#F0F5FA;border:1px solid #DBE7F1;border-left:4px solid #7397B3;
        }
        .g10-v13 .g10-v13-head h3,.g10-v12 .g10-v12-banner h3 {color:#2A5274;}
        .g10-v13 .g10-v13-block,.g10-v12 .g10-v12-card {border-color:#DFE8F0;}
        .g10-v13 .g10-v13-block-top {background:#F1F6FA;}
        .g10-v13 .g10-v13-block h4 {color:#315A7B;}
        .g10-v13 .g10-v13-block-num {background:#E2EEF7;color:#365F87;}
        .g10-v13 .g10-v10-metric,.g10-v12 .g10-v10-metric,
        .g10-v13 .g10-v10-metric:nth-child(2),.g10-v13 .g10-v10-metric:nth-child(3),
        .g10-v13 .g10-v10-metric:nth-child(4) {
          background:#FAFCFE!important;border:1px solid #E0E8EF;border-top:2px solid #8EAFC8;
        }
        .g10-v13 .g10-v10-metric .shiny-text-output {color:#2B567A;}
        .g10-v13 .g10-v13-config {background:#FDFEFF;border-left:3px solid #98B7CE;}
        .g10-v12 .g10-v11-fill,.g10-v13 .g10-v11-fill {background:#537FA3;}
        .g10-v13 details.g10-v13-expand {border-color:#DCE6EE;border-left:3px solid #88ABC5;}
        .g10-v13 details.g10-v13-expand>summary {background:#F3F7FA;}
        .g10-v13 details.g10-v13-expand.warm {border-left-color:#B7A18D;}
        .g10-v13 details.g10-v13-expand.warm>summary {background:#FCF9F5;}
        .rank-compare .rank-compare-card.momentum {background:#F6F9FC;border:1px solid #DEE8F0;border-top:3px solid #527FA2;}
        .rank-compare .rank-compare-card.risk {background:#FCFAF7;border:1px solid #E9E2D8;border-top:3px solid #BE9B65;}
        .rank-compare .rank-compare-card h3 {color:#315A79;}
        .v38-weight-section {background:#F7FAFD;border-color:#DEE8F1;}
        /* Use red/green only on numeric result cells, never for fixed identity series. */
        .g18-panel .g18-stat,.g18-panel .g18-stat:nth-child(even) {
          background:#FFFFFF!important;border:1px solid #DEE8F0;border-top:2px solid #8BAAC3;
        }
        .g18-panel .g18-stat-label {color:#64798D;}
        .g18-panel .g18-stat-value {color:#2C4E69;}
        .g18-panel .g18-stat.g35-tone-positive {border-top-color:#C97379;}
        .g18-panel .g18-stat.g35-tone-positive .g18-stat-value {color:#C04F58;}
        .g18-panel .g18-stat.g35-tone-negative {border-top-color:#6DA994;}
        .g18-panel .g18-stat.g35-tone-negative .g18-stat-value {color:#278066;}
        .g18-panel .g18-table-wrap {border-color:#D9E5EF;}
        .g18-panel .g35-colored-table th {background:#EAF1F7;color:#335772;border-bottom:1px solid #CDDCE9;}
        .g18-panel .g35-colored-table td.g35-positive {color:#BA4852;background:#FDF3F4;}
        .g18-panel .g35-colored-table td.g35-negative {color:#25775F;background:#F1F8F4;}
        .g18-panel .g35-colored-table td.g35-neutral {color:#506677;background:transparent;}
        .g18-panel .g18-control-row {background:#F3F7FA;border-color:#DEE8F0;}
        .g16-single .g16-head {background:#F0F5F9;border-left-color:#87A8C1;border-color:#DBE7EF;}
        .g21-all-garch .g21-setup,.v15-validation .v22-top {background:#F4F8FB;border-color:#DFE9F1;}
        .v15-validation .v22-kpi {background:#F9FBFD;border-color:#E0E8EF;}
        .v15-validation .v15-result-primary {background:#F9FBFD;border-top-color:#7299B6;}
        .v15-validation .v15-result-secondary {background:#FCFBF9;border-top-color:#BDA07B;}
        .v26-garch-switch>.tabbable>ul.nav-pills {background:#E7EFF6;}
        .v26-garch-switch>.tabbable>ul.nav-pills>li>a {color:#476C88;}
        .v26-garch-switch>.tabbable>ul.nav-pills>li.active>a,
        .v26-garch-switch>.tabbable>ul.nav-pills>li.active>a:hover {background:#365F87;color:#FFFFFF;}
        details.method-details {background:#F8FAFC;border-color:#DBE6EF;}
        details.method-details summary {color:#365F87;}
        details.method-details[open] {background:#FFFFFF;}
        .dashboard-footer {color:#728495;}
        @media(max-width:650px) {
          .container-fluid{padding:12px 10px 28px;}
          .hero{padding:18px 16px;}
          .dashboard-title{font-size:24px;}
          .section-box{padding:15px 13px;}
          .home-compare-grid{grid-template-columns:1fr;}
        }


        /* ================================================================
           v40 | Classic blue + light-cyan editorial section headings.
           Influenced by user-supplied illustrated stock-market report:
           blue typography, clear label framing, turquoise underline motifs.
           Purposefully avoids heavy full-width dark panels or multi-hue cards.
           No changes to forecast, selection, or backtest calculations.
           ================================================================ */
        :root {
          --v40-blue:#35658F;
          --v40-blue-strong:#25537E;
          --v40-cyan:#C7EDF0;
          --v40-cyan-pale:#EAF7FA;
          --v40-line:#CDDFE9;
          --v40-bg:#F7FAFC;
        }
        body {background:#F7FAFC; color:#283C50;}
        .hero {
          background:linear-gradient(105deg,#FFFFFF 0%,#F3FAFD 76%,#EAF6FA 100%);
          border:1px solid #CEE1EC; border-left:5px solid #3484B6;
          border-radius:15px; padding:22px 25px;
          box-shadow:0 4px 15px rgba(35,79,115,.045);
        }
        .dashboard-title {
          display:table; max-width:100%; font-size:30px; font-weight:800;
          letter-spacing:-.35px; line-height:1.38; color:#24517E;
          padding:0 4px 2px;
          background:linear-gradient(to top,#BDECF0 0%,#BDECF0 25%,transparent 25%);
        }
        .dashboard-subtitle {color:#556D82; font-size:14px; margin-top:7px;}
        .hero-badge {background:#FFFFFF; border:1px solid #D6E7EF; color:#58738A;}
        .nav-tabs {background:#E9F2F9; border:1px solid #D6E5EF; border-radius:13px; padding:6px;}
        .nav-tabs>li>a {color:#315D85; border-radius:9px;}
        .nav-tabs>li>a:hover {background:#DDEEF7; color:#24537B;}
        .nav-tabs>li.active>a,.nav-tabs>li.active>a:hover,.nav-tabs>li.active>a:focus {
          background:linear-gradient(135deg,#3D83BD,#2D6599); color:#FFFFFF;
          box-shadow:0 2px 7px rgba(41,101,154,.16);
        }
        .section-box {
          background:#FFFFFF; border:1px solid #DDE8F0; border-radius:13px;
          box-shadow:0 3px 12px rgba(35,79,115,.035);
        }
        /* First-level page section: framed but not a heavy filled banner. */
        .section-box>h2 {
          display:block; font-size:22px; font-weight:800; color:#255985;
          padding:11px 15px; margin:0 0 17px;
          border:1px solid #CCE6ED; border-left:5px solid #3286B8;
          border-radius:8px; background:linear-gradient(100deg,#E2F5F8,#F6FBFD 72%);
        }
        /* Smaller content headings: distinguish with a gentle cyan label. */
        .section-box>h3,.g18-panel>h3,.g18-panel>h4,
        .v38-weight-section>h3,.v25-validate-extra>h3 {
          display:table; max-width:100%; font-weight:780; line-height:1.4;
          color:#2D608A; background:#E9F6F9;
          border-left:3px solid #56A9C8; border-radius:5px;
          padding:7px 12px; margin-top:20px; margin-bottom:12px;
        }
        .section-box h4 {color:#365E7C;}
        .v25-main-lead {
          border:1px solid #D5E8F0; border-left:5px solid #3E8FB9;
          background:linear-gradient(105deg,#F0F9FC,#FFFFFF);
          border-radius:11px; box-shadow:none; padding:18px 21px;
        }
        .v25-main-lead>h2 {
          display:table; background:linear-gradient(to top,#BDECF0 0%,#BDECF0 28%,transparent 28%);
          border:0; padding:0 3px 2px; margin:0 0 8px; color:#255984;
        }
        .home-heading {border-bottom:0; padding-bottom:9px;}
        .home-heading h2 {
          display:table; font-size:30px; font-weight:800; color:#245782;
          padding:0 3px 3px;
          background:linear-gradient(to top,#C7F0F2 0%,#C7F0F2 27%,transparent 27%);
        }
        .home-compare-grid {gap:12px;}
        .home-side-0010 {background:#F4F9FD; border-color:#CFE4F2; border-top:4px solid #356994;}
        .home-side-0050 {background:#FFFBF5; border-color:#F0E3CC; border-top:4px solid #D49C4F;}
        .home-center {border-color:#DAE6EE; border-top:4px solid #8DB9CF;}
        .home-side {box-shadow:0 2px 9px rgba(35,79,115,.028);}
        .info-card {border:1px solid #DEE8F0; border-top:3px solid #82B3D2;}
        .info-card-title {color:#53738D;}
        .info-card-value {color:#244F75;}
        .g10-v13 .g10-v13-head,.g10-v12 .g10-v12-banner {
          border:1px solid #CFE5EE; border-left:5px solid #3889B5;
          background:linear-gradient(105deg,#EDF8FB,#FFFFFF);
        }
        .g10-v13 .g10-v13-block-top {
          background:#E6F5F9; border-left:3px solid #459EC1;
          border-radius:6px; padding:10px 11px;
        }
        .g10-v13 .g10-v13-block-num {background:#CCEAF4;color:#285B83;}
        .g10-v13 .g10-v13-block h4 {color:#265B83;}
        .rank-compare .rank-compare-card h3 {
          display:table; max-width:100%;
          background:linear-gradient(to top,#D1F0F3 0%,#D1F0F3 25%,transparent 25%);
          color:#285A83; padding-right:6px;
        }
        .g18-panel .g18-table-wrap {border:1px solid #D4E5EE;border-radius:9px;}
        .table>thead>tr>th,.g18-panel .g35-colored-table th {
          background:#DFF0F6;color:#2B5B80;border-bottom:2px solid #BCD7E6;
        }
        .table-hover>tbody>tr:hover {background:#EFF8FB;}
        .g18-panel .g18-stat,.g18-panel .g18-stat:nth-child(even) {
          border:1px solid #D8E7EF; border-top:3px solid #84B3D0;
          background:#FFFFFF!important;
        }
        .g18-panel .g18-stat.g35-tone-positive {border-top-color:#C97379;}
        .g18-panel .g18-stat.g35-tone-negative {border-top-color:#6DA994;}
        /* Keep Taiwanese sign semantics: red positive, green negative. */
        .g18-panel .g35-colored-table td.g35-positive {color:#BC4653;background:#FDF3F4;}
        .g18-panel .g35-colored-table td.g35-negative {color:#247E65;background:#F1F8F4;}
        .v15-validation .v22-title,.g16-single .g16-head h3,
        .v26-garch-intro h3,.rank-compare .rank-compare-flow h3 {
          display:table; max-width:100%; color:#2E628B;
          background:linear-gradient(to top,#CCEDF1 0%,#CCEDF1 28%,transparent 28%);
          padding-right:4px;
        }
        details.method-details {background:#FAFDFE;border-color:#D9E8F0;}
        details.method-details summary {color:#2F6D99;}
        .btn-primary,.btn-primary:focus {background:#326E9E;border-color:#326E9E;}
        .btn-primary:hover,.btn-primary:active {background:#235780;border-color:#235780;}
        .form-control:focus,.selectize-input.focus {border-color:#60A2C5;}
        @media(max-width:700px) {
          .hero {padding:17px 15px;}
          .dashboard-title {font-size:24px;}
          .section-box>h2 {font-size:19px;padding:9px 10px;}
          .section-box>h3,.g18-panel>h3,.g18-panel>h4 {display:block;font-size:17px;}
          .home-heading h2 {font-size:26px;}
          .g10-v13 .g10-v13-block-top {padding:8px;}
        }

        "
        
      )
    ),
    tags$link(id = "c41-light-css", rel = "stylesheet", type = "text/css", href = "c41_light_theme.css", media = "all"),
    tags$script(src = "sidebar_toggle.js", defer = NA),
    # C42 final override: responsive metrics and clear action buttons in both themes.
    tags$link(rel = "stylesheet", type = "text/css", href = "c42_readability_fix.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "c43_home_layout.css"),
    # C44: home-only responsive chart frames and a clearer 0010 vs 0050 hierarchy.
    tags$link(rel = "stylesheet", type = "text/css", href = "c44_home_charts_compare.css"),
    # C45: independent visual styles, calculations are derived from v5_bt() only.
    tags$link(rel = "stylesheet", type = "text/css", href = "c45_official_history.css"),
    # C47: whole-width expanded daily graphs and quarter-based controls.
    tags$link(rel = "stylesheet", type = "text/css", href = "c47_quarter_wide_charts.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "c48_home_original.css"),
    # C49: compact run button in the hero and honest error/empty state.
    tags$link(rel = "stylesheet", type = "text/css", href = "c49_header_run_and_diagnostics.css"),
    # C51: fixed-quarter dropdowns and same-width daily plot; all prior visual themes unchanged.
    tags$link(rel = "stylesheet", type = "text/css", href = "c51_quarter_picker.css"),
    # C53: independent quarter dropdown for top comparisons; both charts start at latest quarter.
    tags$link(rel = "stylesheet", type = "text/css", href = "c53_independent_quarters.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "quarter_turnover.css"),
    # When a collapsed Shiny chart is opened, ask Shiny to recalculate its plot width.
    tags$script(HTML("(function(){ function refresh(){ window.dispatchEvent(new Event('resize')); } document.addEventListener('toggle', function(e){ if (e.target && e.target.matches('details.c44-chart-details') && e.target.open) { setTimeout(refresh,70); setTimeout(refresh,280); } }, true); if (window.jQuery) { window.jQuery(document).on('shown.bs.tab', function(){setTimeout(refresh,100);}); } })();"))
  ),
  
  
  div(
    class = "hero",
    div(class = "dashboard-title", "0010 Investment Research"),
    div(
      class = "dashboard-subtitle",
      "想看本期選股與資金配置，直接進入 0010；想確認歷史表現、選股能力與波動預測誤差，請進入模型驗證。"
    ),
    span(
      class = "hero-badge",
      "統計研究｜非投資建議｜資料更新至：",
      textOutput("header_latest_date", inline = TRUE)
    ),
    # The shared C55 action is kept in the page header for access from every tab.
    div(class = "c49-head-controls",
      div(class = "c49-run-group",
        actionButton("c55_run_all", "一鍵完成全部分析", class = "btn-primary c49-run-button"),
        uiOutput("c55_run_all_status")
      )
    )
  ),
  
  
  # ==========================================================
  # 主分頁
  # ==========================================================
  
  tabsetPanel(
    id = "main_tabs",
    type = "tabs",
tabPanel(
      "總覽",
      div(class = "section-box home-intro",
          div(class = "home-heading",
              div(h2("0010 與 0050｜績效比較"),
                  p(class = "page-description", "自訂十檔組合與元大台灣50｜績效與風險對照")),
              div(class = "home-date", "資料更新至：", textOutput("v7_home_date", inline = TRUE))),
          div(class = "c53-stats-quarter-control",
              selectInput("c53_stats_quarter", "績效比較｜選擇季度：",
                choices=c("歷史績效準備中"="waiting"), selected="waiting", width="100%")),
          div(class = "home-window", "績效統計基準期間：", textOutput("v7_home_period", inline = TRUE)),
          # C44: 0010 and 0050 are the compared subjects. VS is a small separator,
          # while the original five difference metrics remain in a secondary strip.
          div(class = "home-compare-grid c44-compare-wrap",
              div(class = "c44-compare-pair",
                  div(class = "home-side home-side-0010",
                      h2("0010"), p("自訂十檔投資組合", class = "home-side-subtitle"),
                      div(class = "home-stat", span("策略累積淨報酬"), strong(uiOutput("v7_10_ret", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("年化報酬"), strong(uiOutput("v7_10_ann", inline = TRUE))),
                      div(class = "home-stat", span("每日最大回撤"), strong(uiOutput("v7_10_mdd", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("年化波動"), strong(uiOutput("v7_10_vol", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("Sharpe 比率"), strong(uiOutput("v7_10_sharpe", inline = TRUE)))),
                  div(class = "c44-vs-marker", span("VS")),
                  div(class = "home-side home-side-0050",
                      h2("0050"), p("元大台灣50 ETF", class = "home-side-subtitle"),
                      div(class = "home-stat", span("0050 同期累積報酬"), strong(uiOutput("v7_50_ret", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("年化報酬"), strong(uiOutput("v7_50_ann", inline = TRUE))),
                      div(class = "home-stat", span("每日最大回撤"), strong(uiOutput("v7_50_mdd", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("年化波動"), strong(uiOutput("v7_50_vol", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("Sharpe 比率"), strong(uiOutput("v7_50_sharpe", inline = TRUE))))
              ),
              div(class = "c44-diff-panel",
                  div(class = "c44-diff-title", strong("比較差額"), span("0010 − 0050｜差額與比率差")),
                  div(class = "c44-diff-metrics",
                      div(class = "home-stat", span("超額報酬"), strong(uiOutput("v7_diff_ret", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("年化報酬差"), strong(uiOutput("v7_diff_ann", inline = TRUE))),
                      div(class = "home-stat", span("回撤差"), strong(uiOutput("v7_diff_mdd", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("波動差"), strong(uiOutput("v7_diff_vol", inline = TRUE))),
                      conditionalPanel("['all','recent4','recent8'].includes(input.c53_stats_quarter)", class = "home-stat", span("Sharpe 差"), strong(uiOutput("v7_diff_sharpe", inline = TRUE))))
              )
          ),
          p(class = "home-small-note", "0010 為季末評分、下一交易日換股的連續每日淨值；0050 同期比較。進行中季度為尚未結算的暫估績效，不計入正式季度勝率。報酬差以百分點（pp）表示。"),
          div(class = "home-qualifier", "歷史策略回測：含買賣手續費、稅與滑價；如未提供歷史 0050 成分名單，仍屬當前成分股池的歷史代理研究，可能有存活者偏誤。")
      ),
      # C43: two independent home columns; no more cross-row height reservations.
      div(class = "c43-home-grid",
        div(class = "c43-home-main",
      div(class = "section-box",
          h2("0010 與 0050 累積報酬走勢"),
          p(class = "page-description", "0010 與 0050 沿用相同歷史策略淨值；季度選單只切換觀看區間、不重新選股。預設顯示最新追蹤季度；『已完成』納入正式回測，『進行中』僅暫估至最新有效收盤日，不列入正式季勝率。"),
          selectInput("c51_curve_scope", "累積報酬圖｜選擇季度：",
                      choices=c("歷史績效準備中"="waiting"), selected="waiting", width="100%"),
          textOutput("v9_curve_actual_range"),
          uiOutput("c49_home_curve_view")),
      div(class = "home-daily-charts",
div(class = "section-box",
          h2("日對數報酬率｜0010 與 0050"),
          p(class = "page-description", "每日對數報酬沿用同一份連續淨值；可單獨選擇已完成季度或進行中季度。進行中僅顯示最新可得收盤資料，未計尚未發生的平倉成本；不會混入正式季度勝率。"),
          selectInput("c51_daily_quarter", "每日對數報酬圖｜選擇季度：",
                      choices=c("歷史績效準備中"="waiting"), selected="waiting", width="100%"),
          textOutput("v9_daily_actual_range"),
          fluidRow(class = "c47-daily-plot-row",
            column(6, h3("0010｜日對數報酬率"), div(class = "c44-chart-frame c47-daily-plot", plotOutput("v8_p10_daily_log", height = "360px"))),
            column(6, h3("0050｜日對數報酬率"), div(class = "c44-chart-frame c47-daily-plot", plotOutput("v8_0050_daily_log", height = "360px")))
          )))
        ),
        div(class = "c43-home-side",
      div(class = "section-box c42-market",
          h2("0050 近期市場概況"),
          div(class = "c43-market-grid",
              div(class = "info-card accent-blue",
                  div(class = "info-card-title", "均線趨勢"),
                  h3(class = "info-card-value", textOutput("market_0050_trend", inline = TRUE))),
              div(class = "info-card accent-purple",
                  div(class = "info-card-title", "14 日 RSI"),
                  h3(class = "info-card-value", textOutput("market_0050_rsi", inline = TRUE))),
              div(class = "info-card accent-amber",
                  div(class = "info-card-title", "近期波動狀態"),
                  h3(class = "info-card-value", textOutput("market_0050_vol_state", inline = TRUE))),
              div(class = "info-card",
                  div(class = "info-card-title", "0050 調整後價格"),
                  h3(class = "info-card-value", textOutput("market_0050_price", inline = TRUE))),
              div(class = "info-card",
                  div(class = "info-card-title", "0050 最新日對數報酬"),
                  h3(class = "info-card-value", uiOutput("v8_market_log_return", inline = TRUE))),
              div(class = "info-card",
                  div(class = "info-card-title", "年初至今報酬"),
                  h3(class = "info-card-value", uiOutput("v8_market_ytd", inline = TRUE))),
              div(class = "info-card",
                  div(class = "info-card-title", "50 檔漲跌家數"),
                  h3(class = "info-card-value", textOutput("market_breadth", inline = TRUE)))
          ),
          tags$details(class = "method-details", open = TRUE,
                       tags$summary("變更市場觀察日期"),
                       dateInput("market_observation_date", "市場觀察日期", value=data_max_date,
                                  min=data_min_date, max=data_max_date, format="yyyy-mm-dd", language="zh-TW", weekstart=1)),
          p(class = "time-info", textOutput("market_observation_status")),
          p(class = "home-small-note", "期間定義：均線使用最近 20／60 個有效收盤日；RSI 使用最近 14 個價格變動；波動狀態比較最近 21 日與完整 252 日報酬；年初至今使用同一截止日；漲跌家數只計觀察日有有效報酬的股票。"),
          p(class = "home-small-note", "均線、RSI、波動狀態僅供描述市場，不是買賣訊號。")
      )
        )
      ),
      div(class = "home-rank-chart",
div(class = "section-box",
          h2("近 30 個交易日成分股漲跌幅"),
          div(class = "c44-chart-frame c44-rank-frame", plotOutput("market_30d_return_ranking", height = "700px"))
      )),
      div(class = "section-box",
          h2("0010 持股與權重"),
          actionButton("home_open_portfolio", "查看今日建議與正式持倉")),
      div(class = "section-box home-data-foot",
          h3("資料資訊"),
          p("交易資料更新至：", textOutput("global_latest_date", inline=TRUE),
            "｜股票數：", textOutput("global_stock_count", inline=TRUE),
            "｜資料筆數：", textOutput("global_observation_count", inline=TRUE)),
          p(class = "home-small-note", "統計研究與歷史資料試算，非投資建議。")
      )
    ),

tabPanel("0010 組合",
      div(class="section-box v25-main-lead",
        h2("0010｜本期選股與資金配置"),
        p("只想知道目前選了哪 10 檔、怎麼配置，就看這裡。選股的歷史準確性請到『模型驗證』查看。")),
      tabsetPanel(id="v25_portfolio_tabs",type="pills",
tabPanel(
            "本期持股與配置",
            br(),
            div(class = "g10-v12 g10-v13",
              div(class = "g10-v13-head",
                span(class = "g10-v13-eyebrow", "0010 / PORTFOLIO"),
                h3("本期 0010｜持股與統計評分"),
                p("先看評分和資金配置，再往下看權重圖；進階分析可自由展開。")
              ),
              div(class = "g10-v13-block",
                div(class = "g10-v13-block-top",
                  span(class = "g10-v13-block-num", "01"),
                  h4("本期統計摘要")
                ),
                div(class = "g10-v10-metrics",
                  div(class = "g10-v10-metric",
                    span(class = "g10-v10-label", "本期入選股票"),
                    textOutput("g10_v10_count")),
                  div(class = "g10-v10-metric",
                    span(class = "g10-v10-label", "配置加權動能分"),
                    textOutput("g10_v10_mom")),
                  div(class = "g10-v10-metric",
                    span(class = "g10-v10-label", "配置加權風險分"),
                    textOutput("g10_v10_risk")),
                  div(class = "g10-v10-metric",
                    span(class = "g10-v10-label", "最大單檔權重"),
                    textOutput("g10_v10_maxw"))
                )
              ),
              div(class = "g10-v13-block g10-v13-config",
                div(class = "g10-v13-block-top",
                  span(class = "g10-v13-block-num", "02"),
                  h4("本期資金配置｜直接調整")
                ),
                div(class = "g10-v13-config-grid",
                  div(numericInput("g10_capital", "模擬投入金額（NT$）",
                    value = 1000000, min = 100000, step = 100000)),
                  div(selectInput("g10_scheme", "持股權重方式",
                    choices = c("波動度反比" = "inv_vol", "等權重" = "equal",
                                "分數加權" = "score"), selected = "inv_vol")),
                  div(sliderInput("g10_cap", "單檔權重上限",
                    min = 0.10, max = 0.30, value = 0.20, step = 0.01))
                ),
                p(class = "g10-v13-setup-foot",
                  "變更金額會更新下方模擬持股金額及成本；變更配置方式／上限會更新本期權重，不會重新計算股票評分，也不會改動歷史季度回測。")
              ),
              div(class = "g10-v13-block g10-v13-table",
                div(class = "g10-v13-block-top",
                  span(class = "g10-v13-block-num", "03"),
                  h4("本期選股結果｜完整評分")
                ),
                p(class = "g10-v13-block-sub", "依資料日期切換季初目標、季初建倉後的自然漂移實際持倉，或每日重算的最新建議；實際權重超過 20% 不會單獨觸發交易。"),
                selectInput("g10_weight_view", "權重檢視",
                  choices=c("當季季初目標權重"="quarter_target",
                    "今日實際持倉權重"="actual_holdings",
                    "今日最新建議權重"="latest_recommendation"),
                  selected="latest_recommendation",width="100%"),
                uiOutput("g10_weight_view_meta"),
                div(class = "g10-v12-table-wrap", tableOutput("g10_weights")),
                p(class = "g10-v12-table-foot",
                  "分數代表選股評價，不是預測漲幅。最新建議使用當日以前資料；正式季度績效仍只使用各季評分日凍結的持股與目標權重。")
              ),
              div(class = "g10-v13-block g10-v13-chart",
                div(class = "g10-v13-block-top",
                  span(class = "g10-v13-block-num", "04"),
                  h4("十檔持股權重｜長條圖")
                ),
                p(class = "g10-v13-block-sub", "長條越長，代表該檔股票在本期 0010 配置的資金比例越高。"),
                uiOutput("g10_v11_weight_bars")
              ),
              h4(class = "g10-v13-expand-heading", "延伸研究與操作"),
              p(class = "g10-v13-expand-sub", "以下兩張卡片可以點擊展開；預設收合，不影響上方資金配置。"),
              tags$details(class = "g10-v13-expand",
                tags$summary(
                  span(class = "g10-v13-exp-icon", "↔"),
                  span(class = "g10-v13-exp-copy",
                    strong("本季換股與交易成本"),
                    tags$small("看本次換了哪些股票、換手率、交易費用，以及下一次再平衡日期")),
                  span(class = "g10-v13-exp-action",
                    span(class = "when-closed", "展開查看 ▾"),
                    span(class = "when-open", "收合內容 ▴"))
                ),
                div(class = "g10-v10-expand-body quarter-turnover",
                  h3("正式回測｜季度換手與交易成本"),
                  p(class="g10-v10-subtle", "首次建倉獨立列示。季度目標權重單邊換手率＝0.5×Σ|新目標權重－調整前自然漂移權重|；成交金額換手率＝該日買進與賣出總額／交易前投資組合淨值。每日股價造成的權重漂移不列為交易。"),
                  uiOutput("g10_quarter_turnover_summary"),
                  div(class="g10-v12-table-wrap quarter-turnover-desktop",tableOutput("g10_quarter_turnover_table")),
                  div(class="quarter-turnover-mobile", uiOutput("g10_quarter_turnover_mobile")),
                  h3("本期換股摘要"),
                  fluidRow(class = "quarter-turnover-summary",
                    column(3, div(class = "info-card",
                      div(class = "info-card-title", "本次新納入"),
                      h3(class = "info-card-value", textOutput("g10_n_new", inline = TRUE)))),
                    column(3, div(class = "info-card",
                      div(class = "info-card-title", "續抱"),
                      h3(class = "info-card-value", textOutput("g10_n_hold", inline = TRUE)))),
                    column(3, div(class = "info-card",
                      div(class = "info-card-title", "本次剔除"),
                      h3(class = "info-card-value", textOutput("g10_n_drop", inline = TRUE)))),
                    column(3, div(class = "info-card",
                      div(class = "info-card-title", "預估換手率"),
                      h3(class = "info-card-value", textOutput("g10_turnover_est", inline = TRUE))))
                  ),
                  h3("交易成本試算"),
                  div(class = "quarter-turnover-cost", tableOutput("g10_cost")),
                  p(class = "g10-v10-subtle",
                    "手續費 0.1425%（每筆最低 20 元）、證交稅 0.3%（僅賣出）、滑價 0.1%（既有假設）。"),
                  h3("下一次再平衡"),
                  uiOutput("g10_next_date")
                )
              ),
              tags$details(class = "g10-v13-expand warm",
                tags$summary(
                  span(class = "g10-v13-exp-icon", "⌁"),
                  span(class = "g10-v13-exp-copy",
                    strong("上季持有追蹤與風險控制"),
                    tags$small("查看持股變化、報酬、波動倍數，以及停損／停利參考價")),
                  span(class = "g10-v13-exp-action",
                    span(class = "when-closed", "展開查看 ▾"),
                    span(class = "when-open", "收合內容 ▴"))
                ),
                div(class = "g10-v10-expand-body",
                  p(class = "g10-v10-subtle",
                    "「上季持有追蹤」使用最近一次已結束季度的選股名單（不一定與本期相同），從季末價格模擬持有到最新資料日；上方的配置方式與單檔上限會同步套用。"),
                  uiOutput("g10_v14_track_period"),
                  div(class = "g10-v14-summary-grid",
                    div(class = "g10-v14-summary-card",
                      span("組合累積報酬"), uiOutput("g10_v14_track_return")),
                    div(class = "g10-v14-summary-card",
                      span("模擬總損益"), uiOutput("g10_v14_track_profit")),
                    div(class = "g10-v14-summary-card",
                      span("目前模擬總市值"), uiOutput("g10_v14_track_value"))
                  ),
                  h4(class="g10-v14-title","再平衡時點比較｜上季續抱、本季正式 0010、0050"),
                  p(class="g10-v14-explain", "三組使用同一當季正式成交日、相同 NT$100 萬起始資金與相同截止日。上季續抱組依上一季持股在成交日前的自然漂移權重起算；本季 0010 採正式季初目標權重。今日最新建議只列為配置差異，不回填成過去持倉。"),
                  uiOutput("g10_rebalance_compare_meta"),
                  div(class="g10-v12-table-wrap",tableOutput("g10_rebalance_compare_table")),
                  div(class="g10-v12-table-wrap",tableOutput("g10_rebalance_weights")),
                  h4(class = "g10-v14-title", "同一批股票｜三種資金配置比較"),
                  p(class = "g10-v14-explain",
                    "固定選股名單、起始日期、投入金額與單檔上限，只比較資金分配方式。標記「目前」的是上方選用的配置。"),
                  div(class = "g10-v12-table-wrap", tableOutput("g10_v14_track_compare")),
                  h4(class = "g10-v14-title", "個股持有明細與停損／停利參考"),
                  fluidRow(
                    column(6, sliderInput("g10_k_stop", "停損倍數 k",
                      min = 1, max = 3, value = 2, step = 0.1)),
                    column(6, sliderInput("g10_k_take", "停利倍數 k",
                      min = 2, max = 5, value = 3, step = 0.1))
                  ),
                  p(class = "g10-v14-explain",
                    "起始權重會跟著上方配置設定改變；目前權重是持有期間價格變動後自然產生的比例。表格最後一列是組合合計。"),
                  div(class = "g10-v12-table-wrap g10-v14-track-table", tableOutput("g10_track")),
                  uiOutput("g10_track_note")
                )
              ),
              div(class = "g10-v10-note",
                strong("研究重點："),
                "本期評分與配置顯示如何選股；是否有效，仍需在季度回測中用歷史資料驗證。")
            )
          ),
tabPanel(
          "選股評分",
          div(
            class = "section-box rank-compare",
            h2("成分股排名與評分分析"),
            p(class = "rank-compare-lead",
              "從動能與風險兩個角度選股，再透過歷史回測檢驗排名的價值。"),
            div(class = "time-info rank-compare-date", strong("評分日："),
                textOutput("v6_rank_date", inline = TRUE),
                "｜同一評分日各自排序，分數不是預測漲幅。"),
            div(
              class = "rank-compare-grid",
              div(
                class = "rank-compare-card momentum",
                h3("動能分排名"),
                p(class = "rank-compare-description", "尋找具有報酬延續潛力的候選股"),
                div(class = "rank-compare-chart", plotOutput("rank_compare_mom_chart_v8", height = "490px")),
                p(class = "rank-compare-hint", "依動能分由高至低排列；分數越高，代表過去的相對動能越強。"),
                tags$details(
                  class = "rank-compare-expand",
                  tags$summary("查看動能評分細節與完整排名"),
                  div(class = "rank-compare-expanded",
                      div(class = "rank-compare-section", "評分組成"),
                      div(class = "rank-compare-weight",
                          "近 6 個月報酬百分位：55%", tags$br(),
                          "12−1 個月動能百分位：45%"),
                      div(class = "rank-compare-section", "完整成分股動能排名（不含產業欄）"),
                      tableOutput("rank_compare_mom_detail"))
                )
              ),
              div(
                class = "rank-compare-card risk",
                h3("風險穩定分排名"),
                p(class = "rank-compare-description", "評估股票的歷史風險是否相對可控"),
                div(class = "rank-compare-chart", plotOutput("rank_compare_risk_chart_v8", height = "490px")),
                p(class = "rank-compare-hint", "依穩定分由高至低排列；分數越高，代表綜合風險評價較有利。"),
                tags$details(
                  class = "rank-compare-expand",
                  tags$summary("查看風險評分細節與完整排名"),
                  div(class = "rank-compare-expanded",
                      div(class = "rank-compare-section", "評分組成"),
                      div(class = "rank-compare-weight",
                          "年化波動：30%｜最大回撤：25%", tags$br(),
                          "CVaR：20%｜Sharpe：15%｜GARCH：10%"),
                      div(class = "rank-compare-section", "完整成分股風險指標拆解"),
                      tableOutput("v4_risk_decomp"),
                      p(class = "rank-compare-note",
                        "GARCH 尚未估計時沿用既有的中性 50 分設定；模型及計分方法未調整。"))
                )
              )
            ),
            div(
              class = "rank-compare-flow",
              h3("這些排名會用在哪裡？"),
              div(class = "rank-compare-steps",
                  div(class = "rank-compare-step", strong("動能＋風險"), tags$small("形成選股分數")),
                  span(class = "rank-compare-arrow", "→"),
                  div(class = "rank-compare-step", strong("組成 0010"), tags$small("評分＋風險門檻")),
                  span(class = "rank-compare-arrow", "→"),
                  div(class = "rank-compare-step", strong("歷史驗證"), tags$small("檢查排名是否有用")))
            ),
            p(class = "rank-compare-note",
              "兩張榜單獨立排名，左右相同名次不一定是同一檔股票。排名是研究依據，不代表未來報酬保證。")
          )
        )
)
    ),

tabPanel("模型驗證",
      div(class="section-box v25-main-lead",
        h2("0010｜研究驗證"),
        p("季度績效、選股與權重敏感度、GARCH 波動預測及樣本外誤差集中在這裡；先看預測，再看可靠性。"),
        p(class="v25-method-hint","季度勝率、選股排名命中率、GARCH 模型領先比例是不同指標，不能視為同一種準確率。")),
      tabsetPanel(id="v25_validation_tabs",type="pills",
tabPanel(
            "季度策略回測",
            div(class = "g18-panel",
              h3("0010 季度再平衡回測"),
              p(class = "g18-intro", "每季依當時可得資料評分，於下一個可成交交易日建倉，依實際成交季度標示。可按實際持有年度查看季度結果。"),
              div(class = "g18-warning", "年度依實際成交日（持有季度）分組；評分日、成交日及出場日會另外列出。跨年持有期間歸入成交日所在年度。"),
              p(class = "g18-hint", "每個歷史評分日只使用當時以前的價格，並估計該季 GARCH 風險比後納入原有風險分；失敗或不收斂時明確採中性 50 分備援。歷史 GARCH 結果以資料窗雜湊快取。"),
              div(class = "g18-control-row",
                selectInput("g18_bt_year", "查看實際持有年度", choices = c("全部年度" = "all"),
                  selected = "all", width = "100%")
              ),
              uiOutput("g18_bt_summary"),
              p(class = "g18-hint", "累積報酬差距＝0010 扣成本累積報酬－0050 同期累積報酬，單位為「百分點」；勝率則代表贏過 0050 的季度比例，兩者可能不同方向。"),
              h4("各持有年度的 0010／0050 報酬"),
              p(class = "g18-hint", "將同一成交年度內的季度報酬複利串接；不是按 1 月 1 日至 12 月 31 日計算。"),
              plotOutput("g18_bt_year_plot", height = "330px"),
              div(class = "g18-table-wrap", uiOutput("g18_bt_year_table")),
              h4(textOutput("g18_bt_quarter_title", inline = TRUE)),
              p(class = "g18-hint", "選定年度可查看該年度所有已完成回測季度；選「全部年度」時先顯示最近八季。"),
              div(class = "g18-table-wrap", uiOutput("g18_bt_quarter_table")),
              tags$details(class = "g18-detail",
                tags$summary(
                  span(class = "g18-detail-icon", "02"),
                  span(class = "g18-detail-copy", tags$strong("完整績效、排名有效性與淨值曲線"),
                       tags$small("Spearman IC、命中率、Sharpe、最大回撤、扣成本淨值與全部交易明細")),
                  span(class = "g18-detail-action", "展開 ▾")
                ),
                div(class = "g18-detail-content",
                  p(class = "g18-hint", "以下是原本的「全回測期間」指標與淨值，不隨年份選單改變；避免把局部年度與完整期間混淆。"),
                  h4("歷史排名有效性（評分日前分組）"),
                  p(class="v25-rank-warning", "Top10 與 Bottom10 在評分日依既有合成分數事先固定，再比較其後續報酬；不以事後報酬挑選分組。歷史成分股仍可能受存活者偏誤影響。"),
                  tableOutput("v5_bt_acc"),
                  div(class = "plot-explanation", textOutput("v5_bt_result", inline = TRUE)),
                  h4("全期間績效摘要"), tableOutput("v5_bt_stats"),
                  h4("全期間淨值走勢（已扣成本）"), plotOutput("v5_bt_curve", height = "420px"),
                  h4("完整交易明細"),
                  div(class = "g18-table-wrap", tableOutput("v5_bt_log")),
                  downloadButton("v5_bt_csv", "下載完整交易明細 CSV")
                )
              )
            )
          ),
tabPanel(
  "選股與權重驗證",
  div(class="section-box v25-valid-rank",
      h2("01｜歷史選股有效性｜選出來的股票，後來真的表現比較好嗎？"),
      p(class="page-description", "比較歷史評分日選出的 0010 股票，與同一期其他可比較成分股的未來實際報酬名次。這不是拿已知漲幅回頭選股。"),
      div(class="v25-method-hint", "先在『季度策略回測』按下執行；再回到這裡選擇歷史季度。評分只使用該評分日之前的資料，報酬從下一交易日的成交價算至該季出場日。"),
      selectInput("v25_rank_quarter", "選擇要驗證的歷史評分季度", choices=c("請先執行季度策略回測"=""), width="100%"),
      uiOutput("v25_rank_status"),
      uiOutput("v25_rank_summary"),
      h3("本季入選股票｜實際報酬相對排名"),
      div(class="g18-table-wrap",tableOutput("v25_rank_selected")),
      p(class="v25-method-hint", "『實際報酬排名』是按同一持有期間的調整後價格報酬由高到低排列；不含個別股票交易成本。選股評分排名與事後實際報酬名次是不同概念。"),
      tags$details(class="method-details",
        tags$summary("查看全部可比較成分股的未來報酬排名"),
        div(class="g18-table-wrap",tableOutput("v25_rank_all")),
        downloadButton("v25_rank_csv", "下載該季完整排名 CSV")),
      p(class="v25-rank-warning", "研究限制：可比較範圍是目前 0050 成分股名單在該評分日具有效評分資料、且進出場日均有有效價格者，並非當年的歷史 0050 正式成分股名單；存在存活者偏誤。單季排名也不能直接代表長期選股能力。")
  ),
  div(class="v38-weight-section",
    h3("02｜權重設定實驗｜目前選股會如何改變？"),
    p(class="page-description", "此處僅調整研究用動能／風險比例，不會修改正式 0010 的權重或歷史回測。"),
div(
            class = "section-box rank-lab",
            h4("權重設定與當期選股名單"),
            p(class = "page-description",
              "調整研究用動能／風險權重，觀察本期入選股票的變化；下方可接著檢查不同權重設定的歷史排名有效性。不影響正式 0010。"),
            div(class = "time-info", strong("目前評分日："), textOutput("rank_lab_date", inline = TRUE),
                "｜與前兩個排名使用同一批當期分數。"),
            fluidRow(
              column(8,
                     sliderInput("rank_lab_mom_weight", "動能權重（剩餘為風險權重）",
                                 min = 0, max = 100, value = 70, step = 5, post = "%")),
              column(4,
                     p("目前比例", class = "rank-lab-hint"),
                     div(class = "rank-lab-ratio", textOutput("rank_lab_mix_text", inline = TRUE)))
            ),
            div(class = "rank-lab-actions",
                actionButton("rank_lab_all_mom", "純動能 100／0"),
                actionButton("rank_lab_all_risk", "純風險 0／100"),
                actionButton("rank_lab_half", "各半 50／50"),
                actionButton("rank_lab_default", "現行 70／30")),
            div(class = "rank-lab-formula", strong("合成評分："),
                textOutput("rank_lab_formula", inline = TRUE)),
            p(class = "rank-lab-hint",
              "沿用既有動能分、風險穩定分、風險門檻及產業上限（每產業最多 3 檔）。僅更換兩種分數的合成比例；GARCH 計分機制維持現況。"),
            h3("這組權重會選出哪些股票？", class = "rank-lab-section"),
            plotOutput("rank_lab_top10_plot", height = "390px"),
            tableOutput("rank_lab_selected_table"),
            tags$details(class = "method-details",
                         tags$summary("展開完整排名與篩選理由"),
                         tableOutput("rank_lab_full_table"))
          )
  ),
  div(class="v25-validate-extra",
    h3("03｜歷史訊號與權重敏感度（Spearman IC）"),
    div(class="section-box rank-lab",
      h3("多期選股排名有效性"),
      p(class="page-description","以歷史評分而非事後報酬定義高低分組；這是選股訊號測試，不等於含交易成本的 0010 策略回測。"),
      h3("排名的歷史有效性比較", class = "rank-lab-section"),
            p(class = "page-description",
              "動能權重每 5 個百分點一組，共 21 組。每季依當時資料評分，從下一交易日起觀察後續 63 個交易日。"),
            textOutput("rank_lab_history_status"),
            selectInput("rank_lab_metric", "比較指標",
                        c("平均 Spearman IC" = "ic", "Top 10 後續平均報酬" = "top",
                          "Top 10 − Bottom 10 報酬差" = "spread")),
            plotOutput("rank_lab_history_plot", height = "320px"),
            div(class = "table-responsive", tableOutput("rank_lab_history_table")),
            div(class = "plot-explanation",
                "這是『排名訊號』的比較：Top 10 後續報酬與 Bottom 10 後續報酬都採等權平均，未扣交易成本；不是正式 0010 組合下一交易日進場、含成本的季度策略回測。",
                tags$br(),
                "IC 為當期分數與未來 63 日報酬的 Spearman 相關；Top10 − Bottom10 依當期評分排序，不使用未來報酬挑選 Bottom10。",
                tags$br(),
                "正式季度策略每季使用評分日以前資料估計 GARCH；估計失敗才明示採中性 50 分備援。歷史樣本仍依目前 0050 成分股代理池，存在存活者偏誤。"),
      h3("04｜策略時間順序驗證（固定 70／30 與季度規則）"),
      p(class="page-description", "以 2022-01-01 作歷史分界：開發參考期只納入出場日早於分界的完整季度；後段保留測試只納入成交日不早於分界的完整季度。跨越分界的持有季單獨排除並計數。參數不依測試期績效調整。這段歷史資料已在本研究中查看，故標示為歷史保留測試，不宣稱完全獨立樣本外。"),
      p(class="page-description", "時間順序驗證由封面的一鍵分析同步執行。"),
      uiOutput("c55_oos_meta"),
      div(class="g18-table-wrap",tableOutput("c55_oos_table")),
      p(class="page-description", "未來前瞻驗證另依更新流程每日保存選股快照；歷史重算不會冒充當時實際保存的訊號。前瞻樣本需在快照產生後等待未來報酬成熟，再另行評估。"),
      uiOutput("c55_forward_snapshot_status")
    )
  )
),

tabPanel("GARCH 波動預測",
          div(class="v26-garch-panel",
            div(class="v26-garch-intro",
              h3("GARCH｜未來波動預測"),
              p("選擇單一股票查看預測走勢，或比較 0050 全體成分股的預測波動排名。")),
            div(class="v26-garch-switch",
tabsetPanel(id="v25_garch_tabs",type="pills",
tabPanel(
            "單檔預測",
            div(class = "g16-single",
              div(class = "g16-head",
                span(class = "g16-eyebrow", "GARCH(1,1) · 單檔分析"),
                h3("這檔股票，未來一季的波動可能怎麼變？"),
                p("先比較預測與歷史波動，再查看走勢；統計參數與檢定結果可於下方展開。")
              ),
              div(class = "g16-controls",
                fluidRow(
                  column(5, selectInput("g10_stock", "選擇股票",
                    choices = setNames(stock_info$symbol,
                      paste0(stock_info$name, " (", stock_info$symbol, ")")),
                    selected = "2330")),
                  column(4, selectInput("g10_window", "估計資料期間",
                    choices = c("近 2 年" = 500, "近 4 年" = 1000, "近 6 年" = 1500),
                    selected = 1000)),
                  column(3, div(class = "g16-horizon",
                    span("預測範圍"),
                    strong("未來 63 個交易日"),
                    tags$small("約一季；非價格漲跌預測")))
                )
              ),
              div(class = "g16-kpis",
                div(class = "g16-kpi",
                  span("未來一季預測年化波動"),
                  strong(textOutput("g10_kpi_fvol", inline = TRUE)),
                  tags$small("GARCH 模型預測")),
                div(class = "g16-kpi",
                  span("近一年歷史年化波動"),
                  strong(textOutput("g10_kpi_rvol", inline = TRUE)),
                  tags$small("作為比較基準")),
                div(class = "g16-kpi",
                  span("預測／歷史比值"),
                  strong(textOutput("g10_kpi_ratio", inline = TRUE)),
                  tags$small("大於 1 表示預測波動較高")),
                div(class = "g16-kpi g16-kpi-state",
                  span("波動狀態"),
                  strong(textOutput("g10_kpi_regime", inline = TRUE)),
                  tags$small("依現有 0.90／1.10 門檻判定"))
              ),
              div(class = "g16-insight",
                div(class = "g16-insight-head", "這次的預測要怎麼看？"),
                uiOutput("g16_one_summary")
              ),
              div(class = "g16-graph-grid",
                div(class = "g16-graph-card",
                  div(class = "g16-graph-tag", "01｜往後看"),
                  h4("未來 63 日波動預測"),
                  p("綠線為預測波動；紅色虛線為近一年歷史波動基準。"),
                  plotOutput("g10_fan", height = "325px"),
                  uiOutput("g17_forecast_readout")),
                div(class = "g16-graph-card",
                  div(class = "g16-graph-tag", "02｜往回看"),
                  h4("模型與歷史波動對照"),
                  p("藍線為 GARCH 配適波動，灰線為近 21 日的歷史波動估計。"),
                  plotOutput("g10_vol_path", height = "325px"),
                  uiOutput("g17_history_readout"))
              ),
              div(class = "g16-foot",
                "波動代表價格起伏程度，不等於未來漲跌方向；本頁為模型估計，不代表投資建議。"
              ),
              h4(class = "g16-more-head", "完整統計資料"),
              p(class = "g16-more-lead", "保留最大概似估計與診斷表。需要研究細節時，直接點開對應項目。"),
              tags$details(class = "g16-details",
                tags$summary(
                  span(class = "g16-details-num", "01"),
                  span(class = "g16-details-copy",
                    tags$strong("查看模型參數｜ω、α、β 與波動持續性"),
                    tags$small("最大概似估計值、標準誤、t 值與半衰期")),
                  span(class = "g16-details-action", "展開")
                ),
                div(class = "g16-details-body",
                  p("這一區說明模型如何描述波動的衝擊與延續；數值用來檢查估計結果，不是股票的預測報酬。"),
                  div(class = "g16-table-scroll", tableOutput("g10_param_table"))
                )
              ),
              tags$details(class = "g16-details",
                tags$summary(
                  span(class = "g16-details-num", "02"),
                  span(class = "g16-details-copy",
                    tags$strong("查看模型診斷｜殘差、收斂與風險值"),
                    tags$small("Ljung-Box p 值、AIC／BIC、VaR／CVaR 等完整指標")),
                  span(class = "g16-details-action", "展開")
                ),
                div(class = "g16-details-body",
                  p("Ljung-Box 用來檢查標準化殘差是否仍有自相關；p 值大於 0.05 只代表沒有足夠證據拒絕無自相關假設，並非保證模型正確。"),
                  div(class = "g16-table-scroll", tableOutput("g10_diag"))
                )
              )
            )
          ),
tabPanel(
            "全體波動排名",
            div(class = "g18-panel g19-all-garch g20-all-garch g21-all-garch",
              h3("0050 成分股｜未來一季波動預測"),
              p(class = "g18-intro", "用過去的股價資料估計 GARCH，觀察未來一季哪些成分股的價格起伏可能較大。這裡比較的是風險，不是預測股價漲跌。"),
              div(class = "g21-setup",
                div(class = "g21-run-row",
                  div(class = "g21-window-control",
                    selectInput("g21_all_window", "歷史估計期間",
                      choices = c("近 2 年（500 個交易日）" = 500,
                                  "近 4 年（1,000 個交易日）" = 1000,
                                  "近 6 年（1,500 個交易日）" = 1500),
                      selected = 1000, width = "100%")),
                  div(class = "g21-run-action",
                    span(class="g21-run-note", "全體 GARCH 估計由封面的一鍵分析執行。"))
                ),
                div(class = "g21-setup-cards",
                  div(class = "g21-setup-card",
                    span("準備使用的歷史資料"),
                    strong(textOutput("g21_window_label", inline = TRUE)),
                    tags$small("最多取所選交易日數的報酬；資料不足者使用可取得期間")),
                  div(class = "g21-setup-card",
                    span("預測未來"), strong("63 個交易日"),
                    tags$small("約一季；波動以年化 % 表示，不是預測一年"))
                )
              ),
              uiOutput("g21_all_status"),
              uiOutput("g18_g_summary"),
              h4("全體股票｜預測年化波動排名"),
              div(class = "g21-reading",
                tags$strong("這張圖怎麼看？"),
                span("長條越長，代表模型預測未來一季的價格波動可能越劇烈；不是未來報酬排名，也不代表一定下跌。")),
              uiOutput("g18_g_chart_box"),
              p(class = "g18-hint", "圖表列出全部有效預測股票；歷史波動、比值及 GARCH 模型參數保留在下方展開區。個股波動不等於 0010 整體組合波動。"),
              tags$details(class = "g18-detail",
                tags$summary(
                  span(class = "g18-detail-icon", "01"),
                  span(class = "g18-detail-copy", tags$strong("完整 GARCH 參數與個股數據"),
                       tags$small("查看所有估計結果的 ω、α、β、持續性、半衰期、預測／歷史波動與比值")),
                  span(class = "g18-detail-action", "展開 ▾")
                ),
                div(class = "g18-detail-content",
                  p(class = "g18-hint", "完整表格保留原本的參數與比值資訊；缺少足夠資料的股票可能顯示空值，這與上方圖表的有效股票數不同。"),
                  div(class = "g18-table-wrap", tableOutput("g10_all_table"))
                )
              )
            )
          ))
            )
          )
        ),
tabPanel(
      "波動預測誤差",
      div(
        class = "section-box v15-validation",
        h2("波動預測誤差｜哪種方法比較準？"),
        p(class = "v15-lead",
          "分開比較單日波動代理與 63 日平均波動預測。每一預測期內，三種模型共用訓練資料截止日、預測起點、驗證區間、實際波動代理及誤差單位。"),

        div(class = "v22-block v22-top",
          h3(class = "v22-title", "01｜全體模型比較"),
          p(class = "v22-desc",
            "比較目前 0050 成分股在樣本外期間的預測表現，觀察哪種方法在更多股票上誤差較小。"),
          div(class = "v22-controls",
            span(class="v22-note", "全體樣本外比較由封面的一鍵分析執行。"),
            span(class = "v22-note", "按下後才執行；切換單檔股票不會重跑全體。")),
          uiOutput("v22_all_status"),
          uiOutput("v22_all_kpis"),
          p(class = "v23-sample-note",
            tags$strong("N／樣本數怎麼看？ "),
            "『有效比較股票 N 檔』代表有 N 檔股票通過檢查，不是 N 個交易日。",
            "每檔至少需要 601 筆有效價格：以前 80% 報酬估計，後 20% 留作樣本外測試（切分時至少 120 個交易日）；",
            "仍需 GARCH 估計收斂，且三種方法的 RMSE、MAE、QLIKE 都有效，才算可比較。",
            "這是本程式的資料門檻，不代表統計學上有通用的『足夠樣本數』。"),
          h4("哪種方法在最多股票上預測誤差較小？"),
          plotOutput("v22_all_qlike_plot", height = "255px"),
          p(class = "v23-howto", tags$strong("這張圖怎麼看？ "),
            "每根長條代表該方法在多少檔股票的 QLIKE 最低。",
            "長條越長，表示這次測試在越多股票上領先；若有並列最低，不算進任何一種方法。"),
          h4("整體預測誤差有多大？｜平均 MAE"),
          plotOutput("v24_all_mae_plot", height = "245px"),
          p(class = "v23-howto v24-error-interpretation", tags$strong("這張圖怎麼看？ "),
            "MAE 比較模型預測的每日波動幅度，和當天實際 |日報酬| 相差多少個百分點；越低越好。",
            "例如 MAE = 0.80，代表平均相差約 0.80 個百分點，不是 80% 的錯誤率或準確率。",
            "先計算每檔股票的 MAE，再將有效股票等權平均。"),
          h4("三種方法的整體誤差摘要"),
          div(class = "v22-table-scroll", tableOutput("v22_all_summary_table")),
          p(class = "v23-howto", tags$strong("這張表怎麼看？ "),
            "MAE 是平均絕對誤差；RMSE 對較大的誤差更敏感，兩者單位都是日報酬的百分點。",
            "QLIKE 是波動預測的另一種誤差衡量，可能為負值，不能當作百分比。",
            "三項皆越低越好；平均數均以相同一批有效股票等權計算。"),
          h4("未來 63 日波動｜非重疊樣本外區塊"),
          p(class="v23-howto", "每個預測起點只使用當時以前資料；下一個 63 交易日的預測以 GARCH 多步遞迴、EWMA 條件變異數與近 21 日波動建立。驗證目標為未來 63 日報酬平方均值開根號（百分點），是實現波動代理。表中 MAE／RMSE／QLIKE 只在相同預測期、相同起點及同一檔有效股票內比較；日期範圍因個股上市日不同而異。"),
          div(class="v22-table-scroll",tableOutput("v22_all_horizon_table")),
          uiOutput("v22_all_conclusion"),
          tags$details(class = "v15-detail",
            tags$summary(
              span(class = "v15-detail-icon", "附表"),
              span(class = "v15-detail-copy",
                   tags$strong("逐檔預測誤差與領先方法"),
                   tags$small("各股 QLIKE、有效測試天數及狀態；下載 CSV 可查看逐檔 MAE、RMSE")),
              span(class = "v15-detail-action", "展開詳細資料")),
            div(class = "v15-detail-body",
              div(class = "v22-table-scroll", tableOutput("v22_all_stock_table")),
              downloadButton("v22_all_download", "下載全體比較 CSV"))
          ),
          p(class = "v15-footnote",
            "使用各檔股票自己的前 80% 歷史資料估計、後 20% 樣本外測試；資料不足、估計未收斂或指標無效者不納入平均。單日結果以 |日報酬| 為代理，63 日結果另列且不和單日誤差混比。誤差差異不代表統計顯著。")
        ),

        div(class = "v22-block",
          h3(class = "v22-title", "02｜單檔模型比較"),
          p(class = "v22-desc", "想知道為何某檔股票的表現不同？選擇股票後，查看三種方法的完整誤差與波動曲線。"),
          div(class = "v15-selector",
            fluidRow(
              column(7, selectInput("v5_g_stock", "選擇要驗證的股票：",
                                    choices = stats::setNames(stock_info$symbol,
                                      paste0(stock_info$name, " (", stock_info$symbol, ")")),
                                    selected = "2330")),
              column(5, div(class = "v15-window-note",
                            strong("測試方式"),
                            span("前 80% 估計；後 20% 比較預測")))
            )
          ),
          div(class = "v15-overview",
            div(class = "v15-result-card v15-result-primary",
                div(class = "v15-result-kicker", "樣本外預測比較"),
                uiOutput("v15_forecast_summary")),
            div(class = "v15-result-card v15-result-secondary",
                div(class = "v15-result-kicker", "GARCH 殘差診斷"),
                uiOutput("v15_diag_summary"))
          ),
          h4("單檔誤差比較"),
          tableOutput("v5_goos_tab"),
          p(class = "v23-howto", tags$strong("先看表格： "),
            "RMSE、MAE、QLIKE 都是誤差指標，數值越低越好。先用 QLIKE 看三種方法的排名，再看另外兩項是否支持相同結論。"),
          h4("單日與未來 63 日波動預測分開比較"),
          p(class="v23-howto", "單日目標是 |日報酬|；63 日目標是未來 63 筆日報酬平方均值開根號。GARCH、EWMA、21 日滾動法使用相同預測起點、資料截止日、63 日驗證區塊與百分點單位。63 日區塊不重疊；樣本數代表預測起點數。實現值是波動代理，並非可直接觀察到的條件變異數。"),
          div(class="v22-table-scroll",tableOutput("v5_goos_horizon_table")),
          h4("單檔逐日波動：實際幅度與模型預測"),
          plotOutput("v22_single_all_plot", height = "320px"),
          p(class = "v23-howto", tags$strong("這張折線圖怎麼看？ "),
            "橫軸是測試期間第幾個交易日，縱軸是百分比。『實際 |日報酬|』是當天漲跌幅的絕對值，用作波動的觀察代理；",
            "另外三條是各方法預測的每日波動幅度。波動預測不必逐日貼合尖峰；整體準確度仍應看上方誤差表。"),
          p(class = "v15-footnote",
            "此處比較的是樣本外每日波動預測，不是股價漲跌方向，也不是未來 63 日預測的直接驗證。誤差較小不代表差異達統計顯著，更不代表投資報酬較高。")
        )
      )
    ))
    ),

tabPanel("市場分析",
      div(class="section-box v25-main-lead",
        h2("市場分析與股票資訊"),
        p("查看股票價格、報酬、風險與產業比較；GARCH 波動預測及樣本外驗證統一放在「模型驗證」。")),
      tabsetPanel(id="v25_market_tabs",type="pills",
tabPanel(
      
      "股票資訊",
      
      div(
        class = "section-box",
        
        h2("股票資訊"),
        
        p(
          class = "page-description",
          "最多選擇 5 檔股票，以指定期間比較價格、累積報酬、日對數報酬與風險。"
        ),
        
        div(
          class = "reading-guide",
          strong("分析原則："),
          "研究分析使用調整後價格；日對數報酬率為 ln(Pt / Pt-1)。"
        ),
        
        selectizeInput(
          "selected_stock",
          "請選擇股票（最多 5 檔）：",
          choices = dashboard_stock_choices,
          selected = "0050",
          multiple = TRUE,
          options = list(
            maxItems = MAX_SELECTED_STOCKS,
            plugins = list("remove_button")
          )
        ),
        
        
        
        div(
          class = "quick-button-row",
          
          strong("快速期間："),
          
          actionButton(
            "period_research",
            "研究期間"
          ),
          
          actionButton(
            "period_all",
            "全部"
          ),
          
          actionButton(
            "period_1w",
            "1 週"
          ),
          
          actionButton(
            "period_1m",
            "1 個月"
          ),
          
          actionButton(
            "period_1q",
            "1 季"
          ),
          
          actionButton(
            "period_6m",
            "6 個月"
          ),
          
          actionButton(
            "period_1y",
            "1 年"
          ),
          
          actionButton(
            "period_3y",
            "3 年"
          ),
          
          actionButton(
            "period_ytd",
            "今年以來"
          )
        ),
        
        dateRangeInput(
          "date_range",
          "分析期間：",
          start = data_max_date - 365,
          end = min(
            RESEARCH_END_DATE,
            data_max_date
          ),
          min = data_min_date,
          max = data_max_date,
          format = "yyyy-mm-dd",
          separator = " 至 "
        ),
        
        textOutput(
          "analysis_period_text"
        ),
        
        hr(),
        
        h3("所選股票實際資料期間"),
        
        tableOutput(
          "selected_stock_ranges"
        ),
        
        uiOutput(
          "stock_warning"
        ),
        
        hr(),
        
        h3("調整後收盤價"),
        
        uiOutput("market_price_display"),
        
        
        uiOutput(
          "cumulative_return_display"
        ),
        
        
        
        hr(),
        
        h3("日對數報酬描述統計"),
        
        tableOutput(
          "return_summary"
        ),
        
        hr(),
        
        tags$details(class = "method-details", tags$summary("展開日報酬分布、箱型圖與逐日序列"),
h3("日對數報酬分布"),
        
        uiOutput(
          "return_distribution_ui"
        ),
        
        
        
        hr(),
        
        h3("日對數報酬箱型圖"),
        
        uiOutput(
          "return_boxplot_ui"
        ),
        
        
        hr(),
        
        h3("日對數報酬時間序列"),
        
        uiOutput(
          "log_return_series_ui"
        ),
        
        
        hr()
        ),
        hr(),
        h3("期間績效"),
        
        tableOutput(
          "period_performance"
        ),
        
        hr(),
        
        h3("價格描述統計"),
        
        tableOutput(
          "price_summary"
        ),
        
        hr(),
        
        h3("風險摘要"),
        
        tableOutput(
          "risk_summary"
        ),
        
        hr(),
        
        h3("回撤"),
        
        uiOutput(
          "drawdown_charts_ui"
        ),
        
        
        hr(),
        
        h3("報酬與風險關係"),
        
        plotOutput(
          "return_risk_chart",
          height = "550px"
        ),
        
        hr(),
        h3("與 0050 的關係"),
        div(
          class = "reading-guide",
          strong("這裡在看什麼？ "),
          "相關係數看這檔股票和 0050 是否常常一起漲跌；60 日滾動相關性則看這種關係有沒有隨時間改變；Beta 則描述股票對 0050 漲跌的敏感程度。"
        ),
        tableOutput("individual_correlation_table"),
        h4("60 日滾動相關性"),
        plotOutput("individual_rolling_correlation_chart", height = "420px"),
      )
    ),

tabPanel(
      
      "產業比較",
      
      div(
        class = "section-box",
        
        h2("產業比較"),
        
        p(
          class = "page-description",
          "產業比較中，原始產業分類若少於 4 檔成分股，統一合併為「其他」。"
        ),
        
        
        # ========================================================
        # 單一產業
        # ========================================================
        
        div(
          class = "time-info",
          strong("目前產業分析期間： "),
          textOutput("industry_period_info", inline = TRUE)
        ),
        
        h3("單一產業分析"),
        
        selectInput(
          "selected_industry",
          "請選擇產業：",
          choices = available_industries,
          selected = available_industries[1]
        ),
        
        h3("產業成分股"),
        
        tableOutput(
          "industry_stock_table"
        ),
        
        h3("產業報酬摘要"),
        
        tableOutput(
          "industry_summary"
        ),
        
        h3("產業累積報酬"),
        
        plotOutput(
          "industry_cumulative_chart",
          height = "550px"
        ),
        
        h3("產業風險與報酬"),
        
        plotOutput(
          "industry_risk_return_chart",
          height = "500px"
        ),
        
        
        hr(),
        
        # ========================================================
        # 所有產業
        # ========================================================
        
        h3("所有產業綜合比較"),
        
        h4("產業累積報酬比較"),
        
        plotOutput(
          "industry_all_cumulative_chart",
          height = "600px"
        ),
        
        h4("產業日對數報酬分布"),
        
        uiOutput(
          "industry_all_distribution_ui"
        ),
        
        h4("產業報酬與風險"),
        
        plotOutput(
          "industry_all_risk_return_chart",
          height = "550px"
        ),
        
        
      )
      
    )

      )
    ),

tabPanel("研究方法",
      div(class="section-box v25-main-lead",
        h2("研究方法與進階統計資料"),
        p("公式、樣本設定、模型檢定與研究限制都保留，但不干擾一般使用者。")),
      tabsetPanel(id="v25_research_tabs",type="pills",
        tabPanel("附錄｜逐日進場",
          div(class = "section-box",
            h2("任一交易日進場，能跑贏 0050 嗎？"),
            p("每日資料更新後預先試算。每個進場日使用前一交易日的資料評分，進場日收盤建倉，並以相同資金和日期比較 0050。兩組都扣除買入成本。"),
            p("長條圖顯示各持有期間的勝率。固定天數共用同一批進場日；下一季首日的實際持有天數各異。歷史選股使用目前成分股做代理，且相鄰樣本期間重疊。GARCH 沿用最近已完成季度的估計，其他選股分數按日更新。"),
            uiOutput("c55_roll_content"),
            h3("各進場年度的勝率"),
            p("依進場日分年，跨年出場仍歸入進場年度。全期間平均勝率為所有跑贏的進場日除以所有有效進場日。年度表使用完整預算範圍，可能包含部分年度。"),
            selectInput("c55_year_period", "持有期間",
              c("下一季首日"="quarter", "21 交易日"="21", "42 交易日"="42", "63 交易日"="63")),
            plotOutput("c55_roll_annual_plot", height="300px"),
            div(class="table-responsive", tableOutput("c55_roll_annual"))
          )
        ),
        tabPanel("結果討論｜市場情境",
          div(class="section-box",
            h2("0010 何時較容易領先或落後？"),
            p("使用正式季度回測，依 0050 同期報酬正負事後分組。領先包含少跌的情況，分組結果為歷史描述。"),
            textOutput("c55_research_span"),
            div(class="table-responsive", tableOutput("c55_market_scenarios")),
            h3("各情境超額最高與最低的季度"),
            p("個股毛貢獻以期初建倉後持股市值為基準，列影響幅度最大的三檔。整組超額使用扣成本後報酬。"),
            div(class="table-responsive", tableOutput("c55_market_cases")),
            h3("正式持有年度績效"),
            p("以正式成交年度歸組，季報酬複利串接。代表季是當年超額報酬絕對值最大的季度，個股毛貢獻只解釋該季持股損益的一部分。年度可能只涵蓋部分季度。"),
            div(class="table-responsive", tableOutput("c55_official_annual"))
          )),
tabPanel(
      "公式、資料與限制",
      div(
        class = "section-box",
        h2("研究方法、指標與資料說明"),
        tags$details(class = "method-details",
          tags$summary("12. 資料字典與口徑"),
          p("所有計算共用同一份日資料，欄位與用途如下。"),
          tags$ul(
            tags$li("symbol：股票代號（4 碼，0050 為基準）。"),
            tags$li("date：交易日，以證交所行事曆為準。"),
            tags$li("adjusted：調整後收盤價，已還原除權息與分割；所有報酬、波動、回撤皆以此計算。"),
            tags$li("open / high / low / close / volume：原始行情，僅供顯示與核對，不進入統計模型。"),
            tags$li("log_return：日對數報酬 ln(P_t / P_(t-1))，由 adjusted 計算。"),
            tags$li("資料期間 2016-01-04 起；每日由 update_data.R 增量更新，只補最近 10 個交易日。"),
            tags$li("0050 於 2025-06-18 實施 4 比 1 分割，adjusted 序列必須連續，否則會出現假暴跌。")
          ),
          p("口徑提醒：0010 與 0050 的報酬都以 adjusted 計算，等於股利自動再投資，不可再把現金股利另外加一次。0050 若模擬買賣，賣出證交稅為 0.1%（ETF），與個股 0.3% 不同。")
        ),

        tags$details(class = "method-details",
          tags$summary("13. EWMA 與 GARCH 的差別"),
          p("EWMA 是 GARCH 家族的特例：ω = 0 且 α + β = 1（IGARCH）。優點是不需估計參數、完全不使用未來資料；缺點是沒有均值回歸。"),
          p("GARCH(1,1) 允許 α + β < 1，因此預測會隨時間收斂到長期平均波動，適合前瞻預測。"),
          p("本研究的用法：歷史季度回測採 EWMA（λ = 0.94），因為不需要每季重新估計；當期最新一期採完整 GARCH(1,1) 最大概似估計。"),
          p("因此報告不可把整段歷史回測稱為「完整 GARCH 回測」。正確寫法：「歷史回測以 EWMA 估計波動；當期預測採 GARCH(1,1)」。")
        ),


        p(class="page-description", "如果看到某個名詞不知道在說什麼，可以回到這一頁。每個重要指標都會先用白話說明『它是什麼、怎麼看、要注意什麼』，需要時再看計算方式。"),
        div(class="reading-guide", strong("核心原則： "), "價格用來觀察走勢；日對數報酬率用來進行主要統計分析。網站結果為統計研究與歷史資料分析，不構成投資建議。"),
        # ======================================================
        # v4 新增：研究方法（11 個可折疊區塊）
        # ======================================================
        
        tags$details(class = "method-details",
                     tags$summary("1. 資料與樣本"),
                     p("母體：元大台灣50（0050）及其 50 檔成分股。期間：2016-01-04 起至今，每日更新。頻率：日資料。"),
                     p("報酬定義：日對數報酬 r_t = ln(P_t / P_{t-1})。價格只用來畫走勢與計算回撤，所有統計模型都建立在報酬上。"),
                     p("為何用調整後價格：還原除權息與分割，避免把配息誤判成下跌。為何用對數報酬：可加總、分布較接近常態，且與 GARCH 的標準設定一致。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("2. 分數機制：0 到 100 是什麼"),
                     p("所有分數都是同一評分日的橫斷面百分位：先對 50 檔算出原始指標，由小到大排名，再線性轉成 0 到 100（最好 100、最差 0）。方向為「越低越好」的指標（如波動度）則將分數反轉。"),
                     p("三件必須知道的事：第一，90 分不是 90% 報酬，是相對位置很前面；第二，分數不能跨時間比較，今年 90 分不等於明年 90 分；第三，有同分時採平均排名，有效樣本只有 1 檔時給 50 分。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("3. 成長／動能分"),
                     p("公式：動能分 = 0.55 x P(近 6 個月報酬) + 0.45 x P(近 12-1 個月報酬)，P 代表橫斷面百分位。"),
                     p("r_6M = P_t / P_(t-126) - 1；r_12-1M = P_(t-21) / P_(t-252) - 1，也就是近 12 個月報酬但跳過最近 1 個月。"),
                     p("為何是這兩個期間：6 個月是台灣動能文獻與 FactSet 市值動能指數的主要形成期；12-1 個月是 Jegadeesh-Titman 的標準做法，跳過最近 1 個月是為了避開短期反轉。"),
                     p("已移除的期間：1 週（噪音太大）、1 個月（與 6 個月高度重疊）、3 年（與 12 個月相關係數過高，屬冗餘資訊）。"),
                     p("正式策略以當期綜合分排名。跨期動能持續性屬另一項探索性檢驗，正式選股未採跨期平滑。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("4. 風險／穩定分"),
                     p("風險分以年化波動 30%、最大回撤 25%、CVaR 20%、Sharpe 15%、GARCH 比值 10% 加權。歷史指標取最近 252 筆有效價格（251 筆相鄰報酬）；選股的 GARCH 比值分母另取最近 252 筆報酬。兩者均以 252 個交易日年化。"),
                     p("年化波動 = sd(r) x 根號 252；最大回撤 = min(P_t / max(P_1..P_t) - 1)；CVaR 95% 為最差 5% 交易日的平均損失；Sharpe = (平均日報酬 x 252) / 年化波動，未扣無風險利率；GARCH 比值 = 未來 63 日預測波動 / 近一年實現波動。"),
                     p("為何這樣配權重：波動 30% 最直觀且穩定；回撤 25% 是一般使用者真正有感的風險；CVaR 20% 補足波動看不到的尾端風險；Sharpe 15% 避免風險分變成「專挑不會動的股票」；GARCH 10% 為前瞻資訊但配適不穩定，只給輔助權重。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("5. 0010 合成、篩選與權重"),
                     p("合成：0010 分 = 0.70 x 動能分 + 0.30 x 風險穩定分。動能給 70% 的理由是本研究單因子回測顯示動能類分數對未來報酬具正向區分能力，而風險與穩定性分數在預測報酬的目的下為負向。"),
                     p("篩選：有效價格至少 280 筆；風險穩定分至少 20 分；年化波動至多 90%、最大回撤不低於 -85%、單日 CVaR95 至多 10%；同一產業至多 3 檔。"),
                     p("權重：三種可選，預設波動度反比，w_i 正比於 1 / 波動_i，單檔上限 20%，超過部分以注水法重新分配。不使用 Markowitz 的原因是 50x50 共變異數矩陣求逆極不穩定，權重會出現負值或極端集中。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("6. 交易成本與再平衡"),
                     p("手續費 0.1425%（每筆最低 20 元，買賣各一次）、證交稅 0.3%（僅賣出）、滑價 0.1%（研究設定，買賣各一次）。"),
                     p("建倉成本 = 買進金額 x (0.1425% + 0.1%)；換股成本率 = 換手率 x (2 x 0.1425% + 2 x 0.1% + 0.3%)。"),
                     p("換手率 = 0.5 x 各檔權重變動絕對值之和，其中舊權重採用上一季持股經一季漲跌後自然漂移的權重，而非上一季的目標權重，否則會高估換手。"),
                     p("正式再平衡每季一次，依可成交日交接。63 日是部分預測與排序實驗的固定期距。首次建倉、季度再平衡及終止清倉分開解讀。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("7. 時間序列模型與檢定"),
                     p("為什麼不用 ARIMA 預測報酬（實證）：季報酬 AR(1) 在 50 檔上的平均係數為 -0.030，僅 28% 個股顯著；0050 月報酬 AR(1) 係數 0.0128、t 值 2.16，但 R 平方僅 0.00016。結論是統計顯著但沒有解釋力，因此不以時間序列模型預測報酬。"),
                     p("定態性（ADF，落後期 4）：log 價格統計量 0.678，大於 5% 臨界值 -2.86，不拒絕單根，為非定態；日對數報酬統計量 -4.55，小於 -2.86，拒絕單根，為定態。因此價格水準不可直接建模，必須用報酬。"),
                     p("模型選擇：以 ARIMA(p, 0, q)、p 與 q 為 0 到 2 網格搜尋，依 AIC 與 BIC 排序。若最佳模型與 ARIMA(0,0,0) 的差距極小，代表加入 ARMA 項沒有實質改善。"),
                     p("殘差診斷：Ljung-Box Q(10) 用來看殘差是否仍有自我相關（p 大於 0.05 代表通過）；ARCH-LM(5) 用來檢定殘差平方是否仍有自我相關（p 小於 0.05 代表存在波動叢聚，需要 GARCH）。"),
                     p("動能持續性用相鄰季度的動能排名分做迴歸。係數、樣本數和配適結果請看本頁「進階統計診斷」的動態結果。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("8. GARCH 波動模型"),
                     p("模型：r_t = epsilon_t，epsilon_t = sigma_t x z_t，z_t 為標準常態；變異數方程 sigma_t 平方 = omega + alpha x epsilon_(t-1) 平方 + beta x sigma_(t-1) 平方。"),
                     p("omega 是變異數方程截距；長期變異數為 omega / (1 - alpha - beta)。alpha 衡量最新衝擊，beta 衡量波動延續。"),
                     p("估計方法：以最大概似法估計，對數概似函數為 -0.5 乘以 (ln(2 pi) + ln(sigma_t 平方) + r_t 平方 / sigma_t 平方) 之和。以重新參數化保證 alpha + beta 小於 1 的約束成立；標準誤以數值 Hessian 取逆後，再以 delta method 轉回原始參數。"),
                     p("實證結果（示範）：0050 的 omega = 0.0711、alpha = 0.1159（t = 5.5）、beta = 0.8601（t = 34.6）、alpha + beta = 0.9759、半衰期 28.5 日；台積電 alpha = 0.0985（t = 4.3）、alpha + beta = 0.9410、半衰期 11.4 日；中華電 alpha + beta = 0.8585、半衰期 4.5 日。所有 alpha 均顯著，顯示成分股普遍存在波動叢聚。"),
                     p("診斷與限制：中華電的標準化殘差 Ljung-Box Q(10) = 28.98 大於 18.31，代表仍有殘留結構，配適不足，需考慮 GARCH-t 或加入 AR 項；部分個股 alpha + beta 接近 1（近 IGARCH），長期預測不穩定，此時只報方向不報幅度。"),
                     p("首日預測：h(T+1) = omega + alpha × 最新殘差平方 + beta × h(T)。第二日起使用 omega + (alpha + beta) × 前期預測變異數。63 日預測變異數先平均，再乘 252 開根號年化。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("9. 回撤分析"),
                     p("定義：峰值_t = max(value_1..value_t)；回撤_t = value_t / 峰值_t - 1；最大回撤 = 回撤_t 的最小值。"),
                     p("輸出項目：最大回撤、高點日、低點日、回復日、高點到低點天數、低點到回復天數、水下時間比例、最長連續水下天數。"),
                     p("為何不只看最大回撤：跌 30% 但三個月回來，與跌 20% 但兩年才回來，投資體驗完全不同，深度與時間必須一起看。"),
                     p("兩個視角：歷史回測回撤（季度再平衡淨值，已扣成本）與當期持有回撤（本期權重買進持有，自上次再平衡起算）。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("10. 模型驗證"),
                     p("設定：回看近 3 年（756 個交易日）、持有未來 6 個月（126 個交易日）、每月重新評分、起始年 2019。"),
                     p("比較模型：動能分、風險穩定分、0010、6 個月動能、舊版綜合分數。"),
                     p("核心指標：Top5 與 Bottom5 的未來報酬差（Spread）、Top5 勝率、勝過 0050 比例、Spearman 等級相關、有效回測次數。"),
                     p("判讀門檻：Spread 大於 0、勝率大於 50%、Spearman 大於 0，三者同時成立才算具有區分能力。")
        ),
        
        tags$details(class = "method-details",
                     tags$summary("11. 研究限制"),
                     p("存活者偏誤：以現行成分股回推歷史，2019 年的成分股不等於現在。"),
                     p("重疊樣本：模型驗證每月評分但看未來 6 個月，相鄰觀測重疊 5 個月，Spread 的 t 值不能直接當獨立樣本使用。"),
                     p("GARCH 參數穩定性：部分個股 alpha + beta 接近 1，長期預測不穩定；中華電等個股殘差檢定未通過。"),
                     p("交易成本估計：滑價 0.1% 為假設值，未考慮流動性衝擊與大單折價。"),
                     p("相對分數的限制：0 到 100 分是當期相對位置，不具跨期可比性。"),
                     p("權重為研究設定：70/30、30/25/20/15/10 等比例皆為本研究設定，非文獻固定標準，仍需敏感度分析。")
        ),
        
        tags$details(
          class="method-details",
          open=NA,
          tags$summary("全站時間尺度：所有頁面都用同一套定義"),
          p("1 週 = 約 5 個交易日；1 個月 = 約 21 個交易日；3 個月 = 約 63 個交易日；6 個月 = 約 126 個交易日；1 年 = 約 252 個交易日；3 年 = 約 756 個交易日。"),
          p("成長／動能排名所使用的主要風險、條件風險值（CVaR）、夏普比率與近 1 年年化報酬，以最近約 252 個交易日為共同基礎；穩定性與多期間報酬則同時比較 1 週到 3 年。"),
          p("PCA／分群會依使用者選擇的 3 個月、6 個月、1 年或 3 年重算，而且同一次分析中的所有特徵都使用相同起訖日期。"),
          p("模型驗證會把『評分時往回看多久』和『評分後往前驗證多久』分開設定，避免把未來資料混進當時的評分。")
        ),
        tags$details(class="method-details", open=NA,
                     tags$summary("日對數報酬率：是什麼、怎麼算、怎麼看？"),
                     p("定義：相鄰兩個交易日價格變化的對數形式。"),
                     p("計算：ln(今日調整後價格 / 昨日調整後價格)。"),
                     p("解讀：正值代表上漲、負值代表下跌；本研究的波動、相關性、條件風險值、主成分與拔靴法主要都從這個報酬序列出發。")
        ),
        tags$details(class="method-details",
                     tags$summary("風險指標：平常會晃多大？最慘曾跌多少？"),
                     p("年化波動度：可以把它想成『平常價格晃動有多大』。數值越高，通常代表漲跌幅度比較大。"),
                     p("最大回撤：過去曾經從一個高點一路跌到低點時，最嚴重跌了多少。例如 -30% 代表曾經從高點最多跌約 30%。"),
                     p("95% 條件風險值（CVaR, Conditional Value at Risk）：專門看最差的一小段行情。如果只挑最差約 5% 的日子，平均大概會損失多少，用來補充一般波動度看不到的極端風險。")
        ),
        tags$details(class="method-details", open=NA,
                     tags$summary("新版主排名：成長分數（Growth Score）到底在挑什麼？"),
                     p("新版主排名專注在『相對強弱』，不再把所有目的硬塞成一個總分。成長分數目前由 70% 報酬分數（Return Score）與 30% 夏普分數（Sharpe Score）組成。"),
                     p("報酬分數：比較多個時間尺度的相對報酬，再加入近 1 年年化報酬。分數高表示歷史報酬表現相對較強。"),
                     p("夏普分數：來自夏普比率（Sharpe Ratio）。白話來說，就是把『賺多少』和『為了這個報酬承擔多少波動』一起看。"),
                     p("70% / 30% 是目前研究候選設定，不是宣稱唯一最佳比例。70% 代表報酬／動能是主要訊號；30% 用來補充風險調整後的效率。模型驗證頁會讓這個設定和單獨報酬、6 個月動能、舊綜合模型一起比較。"),
                     p("動能（Momentum）：白話來說，就是觀察過去一段時間相對較強的股票，之後是否仍較容易維持相對強勢。本網站把 6 個月動能保留成一個簡單基準，拿來檢查複雜模型是否真的有增加價值。")
        ),
        tags$details(class="method-details",
                     tags$summary("風險與穩定性為什麼不直接加進主排名？"),
                     p("風險控制分數（Risk Score）主要看年化波動度、最大回撤（Maximum Drawdown）與條件風險值（CVaR, Conditional Value at Risk）。它回答的是『歷史上有多防守』，不是『未來誰一定漲最多』。"),
                     p("穩定性分數（Stability Score）看不同期間的報酬、排名與波動是否一致。它回答的是『表現是否依賴某一段行情』，也不是未來報酬保證。"),
                     p("因此新版把成長能力和防守資訊分開：主排名用 Growth；Risk 與 Stability 放在旁邊幫助判斷股票是『強勢但波動大』，還是『強勢且相對防守』。")
        ),
        h3("目前資料清單與有效期間"),
        tableOutput("stock_table"),
        h3("匯入歷史 0050 成分股資料"),
        p(class="page-description", "CSV 欄位需包含 symbol、effective_from、effective_to；日期格式 YYYY-MM-DD。只使用您提供且通過日期檢查的資料，不會自行補造歷史名單。"),
        fileInput("c55_membership_upload", "歷史成分股 CSV", accept=".csv"),
        textOutput("c55_membership_status"),
        h3("研究限制"),
        div(class="warning-note", "0050 成分股會隨時間調整；若以目前成分股回溯過去，可能產生存活者偏誤（Survivorship Bias）。此外，所有統計結果都會受到研究期間、資料品質與市場狀態影響。")
      )
    ),
        tabPanel("進階統計診斷",
          div(class="section-box v15-validation",
h3(class = "v15-more-title", "完整統計資料"),
        p(class = "v15-plain-note", "研究細節都保留，需要查看時再展開，不影響上方的快速判讀。"),

        tags$details(class = "v15-detail", 
          tags$summary(
            span(class = "v15-detail-icon", "01"),
            span(class = "v15-detail-copy",
                 tags$strong("GARCH 殘差診斷與全體收斂"),
                 tags$small("標準化殘差、平方殘差、ARCH-LM、模型參數與收斂清單")),
            span(class = "v15-detail-action", "展開詳細資料")),
          div(class = "v15-detail-body",
            h4("單檔殘差診斷"),
            p(class = "v15-plain-note", "以下結果對應上方選擇的股票；p 值大於 0.05 只代表未發現顯著殘留結構，並非保證模型正確。"),
            tableOutput("v5_gdiag_tab"),
            p(class = "v23-howto", tags$strong("殘差檢定怎麼看？ "),
              "Ljung-Box 檢查殘差自相關，ARCH-LM 檢查是否還留有波動叢聚。",
              "p 值較小（例如不大於 0.05）表示模型可能未充分捕捉資料特徵；p 值較大不能證明模型一定準。"),
            h4("全部成分股：GARCH 收斂狀況"),
            p(class = "v15-plain-note", "此項需要手動執行，完成後才顯示全體結果。"),
            fluidRow(
              column(6, span(class="v15-window-note", "全體收斂檢查由封面的一鍵分析執行。")),
              column(6, div(class = "v15-window-note", "估計視窗與「模型驗證 → GARCH 波動預測 → 單檔預測」相同"))
            ),
            tableOutput("v5_gall_summary"),
            div(class = "v15-table-scroll", tableOutput("v5_gall_tab"))
          )
        ),

        tags$details(class = "v15-detail", 
          tags$summary(
            span(class = "v15-detail-icon", "02"),
            span(class = "v15-detail-copy",
                 tags$strong("時間序列檢定與動能持續性"),
                 tags$small("ADF、ARIMA、Ljung-Box 與全體成分股動能持續性")),
            span(class = "v15-detail-action", "展開詳細資料")),
          div(class = "v15-detail-body",
            fluidRow(
              column(4, selectInput("v4ts_stock", "時間序列檢定標的：",
                                    choices = stats::setNames(stock_info$symbol,
                                      paste0(stock_info$name, " (", stock_info$symbol, ")")),
                                    selected = "2330")),
              column(4, div(class = "v15-window-note", strong("樣本："),
                            textOutput("v4ts_n", inline = TRUE))),
              column(4, span(class="v15-window-note", "動能持續性由封面的一鍵分析執行。"))
            ),
            p(class = "v15-plain-note", "時間序列檢定標的可獨立選擇，不會改動上方 GARCH 預測比較的股票。"),
            p(class = "v23-howto", tags$strong("這裡的樣本 n 是什麼？ "),
              "上方 n 是該股票可取得的有效價格交易日數；下方時間序列檢定最多採最近 1261 筆價格計算。",
              "它和前面『有效比較股票數』不同。觀察日數多不等於模型必然有效，仍要看檢定條件與殘差結果。"),
            h4("定態性與殘差檢查"),
            tableOutput("v4ts_diag"),
            h4("ARIMA 模型選擇（AIC 排序）"),
            tableOutput("v4ts_grid"),
            p(class = "v23-howto", tags$strong("這兩張表怎麼看？ "),
              "ADF 用來檢查序列是否有單根；ARIMA 表中的 AIC 越低，表示在這批候選模型中相對較合適，",
              "並非保證未來預測更準。"),
            h4("動能持續性檢驗"),
            tableOutput("v4ts_persist"),
            p(class = "v23-howto", tags$strong("動能持續性怎麼看？ "),
              "觀察過去表現能否延續到後續期間；beta 的正負代表方向，R 平方描述擬合程度。",
              "這項分析與上方的波動預測誤差比較是不同研究問題。")
          )
        ),

        div(class = "v15-scope-note",
            strong("判讀原則："),
            "預測誤差與殘差檢定回答的是不同問題。誤差較小不等於差異具有統計顯著性；檢定未發現異常也不代表預測一定準確。")
            )
          )
),
tabPanel("個人模擬投資",
  div(class="section-box v25-main-lead",
    h2("0010 個人模擬投資"),
    p("使用指定日期以前已知的選股資訊，在下一個可成交交易日以理論調整後價格建倉；此模擬獨立於正式季度回測，不會改寫策略績效。"),
    fluidRow(
      column(3,numericInput("c55_sim_capital","初始投入金額（NT$）",value=1000000,min=10000,step=10000)),
      column(3,dateInput("c55_sim_entry","希望進場日期",value=data_max_date,format="yyyy-mm-dd",language="zh-TW")),
      column(3,selectInput("c55_sim_source","進場配置",choices=c("進場前最新建議配置"="recommendation","當季正式持倉配置"="official"),selected="recommendation")),
      column(3,selectInput("c55_sim_rebalance","買入後方式",choices=c("持續持有"="hold","每季重新選股及配置"="quarterly"),selected="hold"))
    ),
    fluidRow(
      column(4,dateInput("c55_sim_end","模擬結束日期",value=data_max_date,format="yyyy-mm-dd",language="zh-TW")),
      column(4, actionButton("c55_sim_run", "執行模擬", class = "btn-primary"),
        p("更改設定後按「執行模擬」。")),
      column(4,uiOutput("c55_sim_meta"))
    ),
    h3("保存配置與追蹤"),
    fluidRow(
      column(4, downloadButton("c55_save_plan", "下載配置 CSV")),
      column(4, uiOutput("c55_plan_upload"), actionButton("c55_plan_clear", "清除配置檔")),
      column(4, downloadButton("c55_save_sim_results", "下載績效 CSV"),
        tags$details(tags$summary("怎麼保存？"),
          p("先下載配置並留存。之後上傳同一份檔案，網站會用原權重追蹤到最新收盤，再下載績效即可。")))
    ),
    uiOutput("c55_plan_status"),
    uiOutput("c55_plan_tracking"),
    h3("0010 與 0050 資產淨值"),
    tableOutput("c55_sim_summary"),
    plotOutput("c55_sim_plot", height = "320px"),
    p(class = "page-description", "使用調整後收盤價與交易成本假設。每日淨值、持倉與成本可下載 CSV。")

  )
)
    )
  ),
  
  
  div(
    class = "dashboard-footer",
    "0010 Investment Research｜統計研究用途・非投資建議"
  )
)


# ============================================================
# 第 1 段結束
# ============================================================

# ============================================================
# 第 2 段：Server
# ============================================================


# ============================================================
# A cache belongs to one data snapshot, historical universe and code revision.
c55_cache_path <- "data/c55_analysis_precomputed.rds"
c55_model_files <- c("app.R", "garch_model.R", "p10_model.R", "v4_score.R",
  "v4_ts.R", "v4_drawdown.R", "v5_backtest.R", "v5_garch_diag.R", "v5_server.R", "c55_simulation.R")
c55_model_id <- unname(tools::md5sum(c55_model_files))

# Keep one parsed data snapshot and one copy of the batch results per R worker.
stock_by_symbol <- shiny::reactive(split(stock_snapshot()$data, stock_snapshot()$data$symbol))
stock_benchmark <- shiny::reactive({
  x <- stock_by_symbol()[["0050"]]
  x[order(x$date), , drop = FALSE]
})
read_optional_rds <- function(path) {
  shiny::reactivePoll(60000, NULL,
    checkFunc = function() file.info(path)[, c("mtime", "size")],
    valueFunc = function() if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL))
}
analysis_bundle <- read_optional_rds(c55_cache_path)
quarter_bundle <- read_optional_rds("data/c55_backtest_precomputed.rds")
rolling_bundle <- read_optional_rds("data/c55_rolling_precomputed.rds")

# Frozen five-year appendix snapshot for deployments that omit the separate RDS.
# Decode lazily and share the result across visits.
rolling_deployment_snapshot <- shiny::reactive({
  encoded <- paste0(c(
      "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",
      "v/+DU97OY2c7K3//z/6SP437cze1Nf1b86amf7NrZvy3AjPmjJ0523mmebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmw",
      "ebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmw",
      "ebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmw",
      "ebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmw",
      "ebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmwebB5sHmw",
      "ebB5sHmwebB5sHmwefD/zw8mpCghJX8qy6h/6qt/qPqnNNguBbZLgu0SYNsSbBcH28XAdlGwXQRsFwbbhcB2QbBtAbYLgO38YDsf2M4LtvOA7dxgOxfYZmCb",
      "gu32YLsd2G4LttuA7dZguxXYtgfbLcG2HdhuAbabg+1mYLsp2LYF2zZguwnYbgy2G4HthmC7AdiuD7brgW1rsF0XbNcB27XBdi2wXRNs1wDb1cG2FdiuBrar",
      "gu0qYLsy2K4EtiuC7QpguzzYLge2y4LtMmDbfP7/P3f+m88/8/lnPv/+P3f+me+n5vPZfD7/7zmfO4BtBrYp2Davr83XA/P14H/v9YCBbfP5bz7/zef///+c",
      "/+bzy3x+mc+v/9edX+b7ofl8NZ+v/79zvlKwbV7/ms938/luPt/N57v5fDef7/+/f76bzz/z+Wc+//4/d/6Z76fm89l8Pv/vOZ8p2Davn83nu/l8/997vpvP",
      "b/P5bT6///ee3+bzzXy+mc+3//edb+b7p/l8Np/P/3vOZ/P/vtp8PTBfD8zXA/P5bT6/zef3//7z23y+mc838/n2/77zzXz/NJ/P5vP5f8/5zMA2Bdvm9bP5",
      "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",
      "hUG3/AdliZ3xTn4LbNXz8fV2ZWp0cqBe9mcGebty6vuw7AWrGo4icHNa+C21Tl7ebNg8PlSdV9/atPO7IumxkucuLy7iJvavLpezcYoVXdduVezo15wGnR30",
      "cPglRo9tGTt3xFQp9r685twp3Iq6P4tv5feD04MPR03NVOfrqRiXyA/qPrcppsKf7SoXXjZrm1gzRmOC25z43cmDnvxUsnqzvDZizcOItZcGq/tFeFPbp+UJ",
      "jfFnxz8d86Dir+0ZW3d4iJ0uk14WGWaggQUe1PNu5Ujjew+7lrdyJE2o5TZ3RhdLwV+yfrVvqfPtXKv9bbyt6JELTatPmcTomRaxpfeq73WhVcjxUg7q+K7T",
      "hQ0f1ee6vnKjLjUJTTg78FHB3PZida9XPtlvJD0Y3/lGlwbqcx2/bF3h65yee+P2595fOXRRjcO7vlqp59+OVZ9XmGNFo6IrfC20xI0m51pR+2fMULr8fMvB",
      "g9LV+fbMpVPeeoRG5vR9fnJIJE08MdH1wCIDHb7g3oui1oSGeUa2ST7J1HM0r++enUXPvjj5+SbLogknty5uukFdr0j55hULSBo9a0DFS288aFKPwq1zqmXT",
      "xJEP0i6/fk4j3JJ+7rJkNPaA61jb5oSeZS9LHKs4n56xsN4+PUPVW3102T0okh79k1a6gK8jTWr03rJQ5/L0zJ59U87E21A/6xvN275iNH77s9gALwM9Ndm2",
      "0tq4LCqvV6+X/Fwd9yz9zmJBFj2+8ebnP+U4FR+tM7h1NpVtevy819CNBlUuWmqc+pyPu5+861zOgcrEmc+8P0l6avvpHknz1Psvfe257W8rKgK2bfS0YlSG",
      "Jzbd8ceaylrzKw8fPJRGlSnbx262Op7+4efveg40+Uxlm6E8lSbsWJ0VkdudBg5/W3vqAEYPL9+46/tOVV9le+6AZan0aL2T7wtesaGBzYfmrbbHQI+RasXq",
      "17CkCaxjvU/qOnwsor7VQRs3uuXs5f3faqvv93DkgFXcQI8v3/6prWMkje5a07DohhU1vN0cff2wI41zU3ea86lU5hxMdspT/p9t34TLU8uV5zRmMx/ovU8d",
      "/1n6e3FqSQ+vzupjOcGB+p27eb3kFkLj3H/deLlAfX5NEl6v2xRJYxc2fhk41o0GFK2x59hkSWMfdiuere7nR482SfPyZDS6x7Xaddel0uByM4Obr1f9W15t",
      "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",
      "XnrO+c2bkgNS6a1fBfxObclLs6719DyyOJRmfvgSNazRXpoUl2iZu7AjvRm3PDju9RT6yLvnTafsKTQz1LX+5aXq9ZvIkeP8bWhmz8+5el+yoo+mjC/quXwS",
      "zbT5tcfvSDhN9g340uqQK72R9MT2w2J/+rDon+ntFo+mNx6vr1x/bw5N+Xk/dcMHD5oV0rLpt2+76cMRVnX98n6hd/5Kv/dlXWma+qySR72oIvSRQ2ZlJwsP",
      "+uhF7uM3+/Wld9J+PbfKa0MvnrEMv3I1nj6asL5S61vT6MNJO5snLhhHb238E2i54DFNGzj+/rhzHvTJ8GWDrd2608cuT7+e2/6c3k5pNC24R0OaNq7w3EC7",
      "0vTx1GVz52b+pE9uz3Bt1jQ/vXUuc+G4Cyo39Sb0CHjhTh+1XWdbqmUx+iR8+eG202/Rm31G7R3kHk4vy4s3pjp70LtWc/MmWH6i97w2JE67bKDpYe3zdD6U",
      "RZOrFzraOs9QeivMsva+UwPprf7tRlu1KE+vTLZ5dlfdFy+KP/lqtrChjwpW7b3qQX36kN0O3vTUgqa/f/WuUIlweiF2VnbgzmD60D5k1/vR7ir/7v6Vi0yh",
      "V1eXs3uR/Jwm1XWJijtvTe9d97yU7JJN7+Urv6ZN/ub00qcVuw5ctKAnfzvl+pmX09vv69dYP0N9D7xX7gLnHWny/VvHm27yoid2to4q+DKb3r7ab8ootX7J",
      "rFdkVg9/d5pcP/2HY2MvGl9z3+/054zeHmLd6PTFWvT6hOKnl/+1l575WibkVYfu9FRmnaIejuq+UX3X++XJnN7odu1+uXAPenbcwJ8fAtypsF1m+Pkolabt",
      "67p7di9/mu56pXToUKt/9p+ZGLbka6Y9vfTh01mhntPS6iy4Z72hM5V0mnu3rYQmNbnqNHRqd5rauM3N7PeVaYZ4tsS+7U+aOK796pyynCbmSXddt0adf9PU",
      "cvfxT3r9Cutw7clrmlA137Tksmo9efElqz4ok2ZU2HCsTYA/vXGqY7cq8idNyFN2zIVC8+nRT7smfI5T57fF1A8Ld2fStP034iYvdqPHP9VfXn6SJU0ud+FL",
      "+LLn6vw/MWxR53h6/a+XM66EqueYLbXyrL/YnZ4vd73lqaBseqnM/YkFW7rS1Nnxq+ruGkqPT8/3/M0TAz0/Lbjnq4H2NDmp14pxrvE05UXai54zI2kcLbTh",
      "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",
      "laUlIUYUFdpi9fkmU4bnd9GCR2U/lafCDGlZ5N/xW/AoNqWG5lK6ByDiKIGT9QDDp9hqaPaooGoynSvbO4Ko58s4EUGxLhrenM6i8suPiKBq5KI5qbYDvL0A",
      "UKy9Y1RV5RLL8DUwctO5ZpVXVFChLuq+qCZf6Ct4VM2ncxRRbk3p7R76uhNhDQzCyBKjjapyOlcyPNaPNsqXGLJJI+uUvkqgZi5auCh/14upKSvzQ4zKGTpb",
      "CdA/PRQgRhjlemNlk5lB5T5c+YCKDxxhVCXD/wePK1+SwYCjiMrlAMZTs0RfX4fzvlckRH5EBeVqtLCVbPe9myolelRIBFCJ2onEAb9nkbt/OrPHxi594qP4",
      "KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj",
      "+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/i",
      "o/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP",
      "4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP4qP4KD6Kj+Kj+Cg+io/io/goPoqP/q1HCXJ0rcAJ8pmcdibHF23s8fim9mM+e3rJ",
      "px0Wf/P0MEHT+TOKBE3j8P9FTTyjSOQkGf/NyTo5I6s4oyjkjFhxXuKFit8X/0+uouLbst8vyVLuuiSdkyqv7p+7iorv91xL5VXQb3avSNOk/ztb5K7LMy6u",
      "XXbsVVR8f+W1VFxFdiw8tqj8ZsYiO9wW9CpYK1RcEb4t9Fr+QVsEryL7/RXXkh0Ld4z+2RHJXQudF6Ez9R8bkewoVEaKiqtgvr/SItmZwgv/tHdSK3jvv/KK",
      "spb6x0eEuQrX/r75qnA7OHaGz1TyPe61eGZKzhaS/A9cRXZeVlyL9/uDscO1yw69ilxcoBbxfHP2WiqvyzNfyRX9A1eRG3+OtQhzLb6o8Y/ZovKeg7ao/P6s",
      "7+SiyT9xFR6PqLRL7vs594qyHvEPXoV3RLyRIpdx/TF1R89Ujy2YPMKMhVd95FTGPzYilVnDjQh+r2Xz6z92FV6/rLQCMzoVPpLNLNXFi22/e0ZXee+bY5XW",
      "P8veYd6d9aWgks3pM6+P/7PsHRa9mHxaGasqvrHi29nooWj/LHuH+V7OZv5r8GinnJdw23BP28PewfMpm9M8ccRry6x1t2Wctoe9Q3yPRiJvhnQVLb0GRau8",
      "hn+WvQPuqZLPRleqALJekvvGymv4Z9k7bj75uxaMr1R8ryCK3LaO0/awd9g9eSsoj11zGdmTNbd9Pm0je4fHPVqzBrobuVy/zfe0jewd0KXxen6+761U/W73",
      "6J9l7+Bx8laPge/FeaXG9/Q32P/341TDuPc32P/cPfnn7o70varZ/0fjtIPvqWr2Dr4nr4qpzBveDneFz9cwP/0N9g7TRsHZHLCim+uVf5a9w8aJqT+pFZkO",
      "XoUtK7sD/yT7b/bjJPq9HgXtUZg0F3qibo3i3vaz/xldXqnAAlZ0o9V/l/03Rt27IuD9Po/PZaOCIPJRYmc7cG5HyfcNlf2mmL297DzezkSEQJ0bs/9Rdo6q",
      "uPEmZm8vO0/281bO2W/wsAWRi9nbx67JWHryZsz+m+xqckN4Lo7ZO46dV/v8vXkZs/PMnZj9f8YO5oYAm2Thym+I2dvF3q5YtWPqhpgdYDPaR6fdnpi9g9kh",
      "fScPG2e2tbMVs7eZ/ffzfMwOYTO7U2j/+2/WrjG7Buzg3KnMxbzA12RFI2bvgLnD/W3tE2l2lasPTEauXKXeXh0bs73skP3VAXZlVqhcHduWWipm16R29XbV",
      "s9/G0Z1oNVu9jdk1GUvvKHrZldGrcu7E7L/HDuwdYDs0OX15hucpi5idl32Wh02os/t++tSSTzNdyZdMmLyxS59PlozfOHgCvm1j6dMbMu3/Ix+randFfBQf",
      "xUfxUXwUH8VH8VF8FB/FR/FRfBQfxUfxUXwUH8VH8VF8FB/FR/FRfBQfxUfxUXwUH8VH8VF8FB/FR/FRfBQfxUfxUXwUH8VH8VF8FB/FR/FRfBQfxUfxUXwU",
      "H8VH8VF8tO1Hu+6cSOz0F87Uxv/2TlQ+BrrX5szcT0vnbRw8IXdi05SBn3Z5gp7Yb+OsAZue7rCxy9SNM8bS07tvHDF686D+7i/1eHzjiK7kmdEh/ekv1eI4",
      "ntu4cPKnpXM2d5pOT8qBk/tsWtBp85ie7LnKa/u0T89PB83Mfe1n3TMbO3WvvJvEToldKy+61T2t695t3pW6j/Dxv50zCfJ/B/xe+Ys7524794G9bfN+s266",
      "FT6Coz/xG/jprk72p7VVnTelZIpLSaKWVmQxd942pZRo2WkrLXJSSkjnzqc5kU9qSVNL2zqv21buvK7g06YgpVRRVyVez51XcKDKSkrRdUnUJc09L8tcWpcU",
      "3uY4lZfd82Ja4iU5KWopWdQFjcud59JJReXFlI0fcZrqnldsVRCSFp+yLd3ieSl3XrCTtqSaSUnTkhJvC+59KbaWlkTRlKykqqfd37dSVloWZc1SRVEVUrbL",
      "SfI6bsqWbFvX7JRrH862NNNUUrCfLKhply+JSV2QTVnRTVhHde2TTKdkzbSI0XSdV1x7KrzF26YgarZoqbqdcq9H4JKCJXO2bkkqp7nXyVuWzqVETraSSTGp",
      "utejyaYq8nrS1lNpXpHo+bQg8mbaltL4gCS41yPxCs8lrZSd1s00Jyfd+9JtyRSSqpZKm2mFM93x5WxR00xOMTFgaYHaM2lyqbSlKrhORUy6nKTJJ03JTkkc",
      "pwmwk/u9tmYqSVtTLNycwPHUr1RBMRXLVNM6l+RV6iewnJ1KpfgUp2iSQK9H0lOKJOCmLc5WqJ8IkgTf0Tjy0LelydSeSV7kVYUTLU3TbPf3dSFpp2UtpaZl",
      "NcUnXfvYKfirmZY0mTd5k0tSP0/xcEBB55OiJJl0XNIax5GfpTAHFNmm4yuYpmYnrSTMnJLd60+S34OjqTbPy5hRLgeeI3CahnmBO0+7foL7TEuWmEqLisBx",
      "gmtPXDgPF7Xw9WlRlV17wjUsTed4E+4g8FKajoumpDWd51Q7DZO4dhAlkbNxLWk9ySm85vqPpMoaflmRBd0STMH1BzllK1pSBlpOa1ba5aQF05ZFPoWYwYmy",
      "6n6vpfEizJWUODHNm7obH1QeXqamksQftBTv8oUkztsiJgucXRJVOr6ihumrcIKZgpO6duAsPWUqoiYnk6aVTlIOhg/mkmSLM4mt3fvl4VaKldZTSdPmJff6",
      "edW2MU1VCfNAN6n/JM2kaJmiLWtwXklz/QRTnVdTigD/VDRPHNDltMDLkq3DpXXbpPGQt1UNxtDFZCop6+7v4+512UymkyTICWl6X5yaFE0MPCYBr0nuecRm",
      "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",
      "+vVf337+oP8A0eDMhGlEDAA="
    ), collapse = "")
  unserialize(memDecompress(jsonlite::base64_dec(encoded), type = "gzip"))
})


server <- function(input, output, session) {
  analysis_version <- shiny::reactive({
    c55_membership_epoch()
    list(data = stock_snapshot()$version,
         membership = unname(tools::md5sum("data/0050_membership_history.csv")),
         model = c55_model_id)
  })
  precomputed <- shiny::reactive({
    version <- analysis_version()
    bundle <- analysis_bundle()
    if (identical(bundle$version, version)) bundle$results else NULL
  })
  analysis_key <- function(name, settings) digest::digest(list(name, settings))
  manual_analysis <- function() isTRUE(getOption("c55.batch_precompute")) ||
    isTRUE(input$c55_run_all > 0L)
  cached_analysis <- function(name, settings, calculate, refresh = function() NULL) {
    result <- shiny::bindCache(shiny::reactive({
      key <- analysis_key(name, settings())
      entry <- precomputed()[[key]]
      if (!is.null(entry)) return(entry)
      shiny::validate(shiny::need(manual_analysis() || isTRUE(refresh() > 0L),
        "這組設定的預算結果尚未就緒。可等批次更新，或手動執行。"))
      calculate()
    }), name, settings(), analysis_version(), manual_analysis(),
      isTRUE(refresh() > 0L), cache = "app")
    shiny::bindEvent(result, {
      if (c55_run_all_count() > 0L) list(c55_run_all_count(), refresh())
    })
  }
  estimate_window <- function(value) {
    n <- suppressWarnings(as.integer(value))
    if (length(n) == 1L && n %in% c(500L, 1000L, 1500L)) n else 1000L
  }
  all_window <- function() estimate_window(input$g21_all_window)
  diag_window <- function() estimate_window(input$g10_window)
  quarter_settings <- function() list(
    cap = if (is.null(input$g10_cap) || !is.finite(input$g10_cap)) .20 else input$g10_cap,
    scheme = if (is.null(input$g10_scheme)) "inv_vol" else input$g10_scheme
  )

  # v5：季度策略回測（下一交易日進場）、GARCH 診斷、樣本外評估
  shiny::observeEvent(input$home_open_portfolio, {
    shiny::updateTabsetPanel(session, "main_tabs", selected = "0010 組合")
  })

  c55_run_all_count <- shiny::reactiveVal(0L)
  c55_run_all_status <- shiny::reactiveVal("進站直接讀取已完成的分析。更改設定後可手動更新。")
  shiny::observeEvent(input$c55_run_all, {
    c55_run_all_count(c55_run_all_count()+1L)
  },ignoreInit=TRUE)
  output$c55_run_all_status <- shiny::renderUI({
    tags$div(class="time-info",c55_run_all_status())
  })
  session$onFlushed(function() {
    if(shiny::isolate(c55_run_all_count())==0L)c55_run_all_count(1L)
  },once=TRUE)
  c55_membership_epoch <- shiny::reactiveVal(0L)
  c55_membership_status <- shiny::reactiveVal("尚未匯入歷史成分股資料；回測使用目前股票池作歷史代理。")
  source("c55_simulation.R", local = TRUE)
  source("v5_server.R", local = TRUE)

  output$c55_membership_status <- shiny::renderText(c55_membership_status())
  shiny::observeEvent(input$c55_membership_upload, {
    f <- input$c55_membership_upload$datapath
    shiny::req(length(f)==1L,file.exists(f))
    tryCatch({
      x <- utils::read.csv(f,stringsAsFactors=FALSE,colClasses="character",fileEncoding="UTF-8")
      required <- c("symbol","effective_from","effective_to")
      if(!all(required%in%names(x)))stop("CSV 必須有 symbol、effective_from、effective_to 三欄。")
      x <- x[,required,drop=FALSE]
      x$symbol <- trimws(x$symbol)
      x$symbol <- ifelse(grepl("^[0-9]{1,4}$",x$symbol),sprintf("%04d",as.integer(x$symbol)),x$symbol)
      x$effective_from <- as.Date(x$effective_from)
      x$effective_to <- as.Date(ifelse(is.na(x$effective_to)|!nzchar(x$effective_to),"9999-12-31",x$effective_to))
      if(anyNA(x$effective_from)||anyNA(x$effective_to)||any(x$effective_from>x$effective_to)||
         any(!grepl("^[0-9]{4}$",x$symbol)))stop("股票代碼或有效日期格式錯誤。")
      x<-x[order(x$symbol,x$effective_from),,drop=FALSE]
      for(sym in unique(x$symbol)) {
        z<-x[x$symbol==sym,,drop=FALSE]
        if(nrow(z)>1L&&any(z$effective_from[-1L]<=z$effective_to[-nrow(z)]))
          stop(paste0("",sym," 的有效期間重疊，請先修正 CSV。"))
      }
      dir.create("data",showWarnings=FALSE,recursive=TRUE)
      target<-"data/0050_membership_history.csv"
      tmp<-tempfile("membership_",tmpdir="data",fileext=".csv")
      utils::write.csv(x,tmp,row.names=FALSE,fileEncoding="UTF-8")
      if(!file.rename(tmp,target)){if(!file.copy(tmp,target,overwrite=TRUE))stop("無法寫入成分股檔案。");unlink(tmp)}
      c55_membership_epoch(c55_membership_epoch()+1L)
      c55_membership_status(paste0("已匯入 ",nrow(x)," 筆有效期間，涵蓋 ",length(unique(x$symbol))," 檔股票；請核實來源與生效日。"))
    },error=function(e)c55_membership_status(paste0("匯入失敗：",conditionMessage(e))))
  },ignoreInit=TRUE)

  sim_settings <- function() list(
    entry = if (is.null(input$c55_sim_entry)) data_max_date else as.Date(input$c55_sim_entry),
    end = if (is.null(input$c55_sim_end)) data_max_date else as.Date(input$c55_sim_end),
    capital = if (is.null(input$c55_sim_capital)) 1e6 else as.numeric(input$c55_sim_capital),
    source = if (is.null(input$c55_sim_source)) "recommendation" else input$c55_sim_source,
    rebalance = if (is.null(input$c55_sim_rebalance)) "hold" else input$c55_sim_rebalance
  )
  c55_simulation_default <- cached_analysis("c55_simulation", sim_settings, function() {
    settings <- sim_settings()
    dsim<-as.data.frame(data());dsim$date<-as.Date(dsim$date);dsim$symbol<-as.character(dsim$symbol)
    capital <- settings$capital
    shiny::validate(shiny::need(is.finite(capital)&&capital>0,"請輸入有效的投入金額。"))
    sim_cache<-new.env(parent=emptyenv())
    score_provider<-function(signal_date,kind="recommendation") {
      signal_date<-as.Date(signal_date)
      # Official quarterly mode rates only at the quarter-end before entry;
      # recommendation mode uses the latest information available at the signal date.
      score_date<-signal_date
      if(identical(kind,"official")) {
        cal<-sort(unique(dsim$date[dsim$symbol=="0050"]))
        qend_dates<-cal[v5_quarter_ends(cal)]
        prior_qend<-qend_dates[qend_dates<=signal_date]
        if(length(prior_qend))score_date<-max(prior_qend)
      }
      available<-dsim[dsim$date<=score_date & dsim$symbol!="0050",,drop=FALSE]
      gt<-v5_garch_snapshot(available,score_date,sim_cache,cache_path="data/garch_quarter_cache.rds")
      sc<-v4_score_table(available,end_date=score_date,garch_tbl=gt)
      picked<-if(is.null(sc))NULL else v4_pick(sc,10,max_industry=3)
      if(is.null(picked)||nrow(picked)!=10L)stop(paste0("",score_date," 依當時資料不足以選出 10 檔。"))
      v4_weights(picked,scheme="inv_vol",cap=.20)
    }
    c55_simulate_pair(dsim, settings$entry, settings$end, capital,
      reselect_quarterly = identical(settings$rebalance, "quarterly"),
      initial_source = settings$source, score_provider = score_provider)
  }, refresh = function() input$c55_sim_run)
  output$c55_save_plan <- shiny::downloadHandler(
    filename = function() paste0("0010-配置-", latest_date(), ".csv"),
    content = function(file) {
      prices <- data()
      valid <- prices$symbol == "0050" & is.finite(prices$adjusted) & prices$adjusted > 0
      signal <- max(prices$date[valid], na.rm = TRUE)
      weights <- v4_w()
      capital <- sim_settings()$capital
      shiny::req(is.finite(signal), length(weights) == 10L,
        all(is.finite(weights) & weights > 0), is.finite(capital), capital > 0)
      plan <- data.frame(version = "0010-plan-v1", signal_date = signal,
        capital = capital, symbol = names(weights), weight = unname(weights))
      utils::write.csv(plan, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  c55_plan_upload_id <- shiny::reactive(paste0("c55_load_plan_", if (is.null(input$c55_plan_clear)) 0L else input$c55_plan_clear))
  output$c55_plan_upload <- shiny::renderUI({
    fileInput(c55_plan_upload_id(), "上傳已保存的配置 CSV", accept = ".csv")
  })
  c55_saved_plan <- shiny::reactive({
    upload <- input[[c55_plan_upload_id()]]
    if (is.null(upload)) return(NULL)
    if (upload$size > 32768) stop("配置檔案超過容量上限。")
    plan <- utils::read.csv(upload$datapath, colClasses = "character",
      fileEncoding = "UTF-8")
    columns <- c("version", "signal_date", "capital", "symbol", "weight")
    if (!all(columns %in% names(plan)) || nrow(plan) != 10L ||
        !identical(unique(plan$version), "0010-plan-v1")) stop("請上傳網站下載的 0010 配置 CSV。")
    signal <- as.Date(unique(plan$signal_date), format = "%Y-%m-%d")
    capital <- suppressWarnings(as.numeric(unique(plan$capital)))
    weight <- suppressWarnings(as.numeric(plan$weight))
    if (length(signal) != 1L || is.na(signal) || signal > latest_date() ||
        length(capital) != 1L || !is.finite(capital) || capital <= 0 ||
        anyNA(plan$symbol) || anyDuplicated(plan$symbol) ||
        any(!grepl("^[0-9]{4}$", plan$symbol)) || any(plan$symbol == "0050") ||
        any(!is.finite(weight) | weight <= 0) || abs(sum(weight) - 1) > 1e-6)
      stop("配置日期、資金、代碼或權重無效。")
    list(signal = signal, capital = capital, weights = stats::setNames(weight, plan$symbol))
  })
  output$c55_plan_status <- shiny::renderUI({
    plan <- tryCatch(c55_saved_plan(), error = identity)
    if (inherits(plan, "error")) return(div(class = "warning-note", conditionMessage(plan)))
    if (is.null(plan)) return(NULL)
    div(class = "time-info", paste0("已載入 ", plan$signal, " 的配置，初始資金 NT$",
      format(plan$capital, big.mark = ","), "。使用檔案中的資金與權重持續持有。"))
  })
  output$c55_plan_tracking <- shiny::renderUI({
    plan <- tryCatch(c55_saved_plan(), error = function(e) NULL)
    if (is.null(plan)) return(NULL)
    tagList(
      checkboxInput("c55_plan_latest", "追蹤到最新收盤", value = TRUE),
      actionButton("c55_plan_update", "更新至最新收盤")
    )
  })
  shiny::observeEvent(input$c55_plan_update, {
    shiny::updateCheckboxInput(session, "c55_plan_latest", value = TRUE)
  })
  c55_simulation <- shiny::reactive({
    plan <- c55_saved_plan()
    if (is.null(plan)) return(c55_simulation_default())
    prices <- data()
    available <- prices$symbol == "0050" & is.finite(prices$adjusted) & prices$adjusted > 0
    end <- if (identical(input$c55_plan_latest, FALSE)) sim_settings()$end else
      max(prices$date[available], na.rm = TRUE)
    c55_simulate_pair(prices, plan$signal, end, plan$capital,
      score_provider = function(...) plan$weights, locked_signal = plan$signal)
  })
  output$c55_save_sim_results <- shiny::downloadHandler(
    filename = function() paste0("0010-績效-", c55_simulation()$end_date, ".csv"),
    content = function(file) {
      result <- c55_simulation()
      utils::write.csv(cbind(signal_date = result$entry_signal,
        entry_date = result$entry_date, initial_capital = result$capital,
        max_drawdown = result$max_drawdown, result$curve), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  c55_roll_bundle <- shiny::reactive({
    bundle <- rolling_bundle()
    if (!is.null(bundle) && nrow(bundle$rows) > 0 &&
        identical(bundle$version, analysis_version())) return(bundle)
    bundle <- rolling_deployment_snapshot()
    bundle$deployment_snapshot <- TRUE
    bundle
  })
  c55_rolling_yearly <- function(rows) {
    groups <- split(rows, list(format(as.Date(rows$進場日), "%Y"), rows$期間), drop=TRUE)
    do.call(rbind, lapply(groups, function(z) {
      good <- z$狀態 == "完成" & is.finite(z$超額報酬)
      x <- z[good,,drop=FALSE]
      wins <- sum(x$超額報酬 > 1e-10)
      data.frame(進場年=format(as.Date(z$進場日[1L]), "%Y"), period=z$期間[1L],
        涵蓋起日=min(z$進場日), 涵蓋迄日=max(z$進場日), 有效進場日=nrow(x),
        未完成或無效=nrow(z)-nrow(x), 領先日數=wins,
        勝率=if(nrow(x)) wins/nrow(x) else NA_real_,
        平均超額=if(nrow(x)) mean(x$超額報酬) else NA_real_,
        平均持有交易日=if(nrow(x)) mean(x$持有交易日) else NA_real_)
    }))
  }
  yearly_entry <- shiny::reactive({
    x <- c55_roll_bundle()$annual
    shiny::req(input$c55_year_period)
    shiny::validate(shiny::need(NROW(x)>0, "年度結果尚待批次預算。"))
    x[x$period==input$c55_year_period, setdiff(names(x),"period"), drop=FALSE]
  })
  yearly_entry_total <- shiny::reactive({
    x <- yearly_entry()
    n <- sum(x$有效進場日)
    valid <- x$有效進場日 > 0
    data.frame(進場年 = "全期間平均", 涵蓋起日 = min(x$涵蓋起日),
      涵蓋迄日 = max(x$涵蓋迄日), 有效進場日 = n,
      未完成或無效 = sum(x$未完成或無效), 領先日數 = sum(x$領先日數),
      勝率 = if (n > 0) sum(x$領先日數) / n else NA_real_,
      平均超額 = if (n > 0) stats::weighted.mean(x$平均超額[valid], x$有效進場日[valid]) else NA_real_,
      平均持有交易日 = if (n > 0) stats::weighted.mean(x$平均持有交易日[valid], x$有效進場日[valid]) else NA_real_)
  })
  output$c55_roll_annual_plot <- shiny::renderPlot({
    x <- yearly_entry()
    ggplot2::ggplot(x, ggplot2::aes(進場年, 勝率)) +
      ggplot2::geom_hline(data = yearly_entry_total(), ggplot2::aes(yintercept = 勝率),
                         colour = "#7D481D", linetype = "dashed", na.rm = TRUE) +
      ggplot2::labs(x = "進場年度", y = "勝率", caption = "虛線為全期間平均勝率") +
      ggplot2::geom_col(fill="#28798a", na.rm=TRUE) +
      ggplot2::scale_y_continuous(labels=scales::label_percent(), limits=c(0,1)) +
      c40_theme_minimal()
  })
  research_percent <- function(x) ifelse(is.finite(x), sprintf("%.2f%%", 100*x), "—")
  research_pp <- function(x) ifelse(is.finite(x), sprintf("%+.2f pp", 100*x), "—")
  output$c55_roll_annual <- shiny::renderTable({
    x <- rbind(yearly_entry(), yearly_entry_total())
    x$勝率 <- research_percent(x$勝率)
    x$平均超額 <- research_pp(x$平均超額)
    x
  })
  quarter_research <- shiny::reactive({
    z <- v5_bt()
    shiny::validate(shiny::need(!is.null(z$research_summary), "正式研究結果尚待批次預算。"))
    z$research_summary
  })
  output$c55_research_span <- shiny::renderText({
    z <- quarter_research()
    paste("正式持有期間", z$start, "至", z$end)
  })
  output$c55_market_scenarios <- shiny::renderTable({
    x <- quarter_research()$scenarios
    x$勝率 <- research_percent(x$勝率)
    x$平均超額 <- research_pp(x$平均超額)
    x
  })
  output$c55_market_cases <- shiny::renderTable({
    x <- quarter_research()$cases
    x[["0010 淨報酬"]] <- research_percent(x[["0010 淨報酬"]])
    x[["0050 同期報酬"]] <- research_percent(x[["0050 同期報酬"]])
    x$超額 <- research_pp(x$超額)
    x
  })
  output$c55_official_annual <- shiny::renderTable({
    x <- quarter_research()$annual
    x[["0010 淨報酬"]] <- research_percent(x[["0010 淨報酬"]])
    x[["0050 同期報酬"]] <- research_percent(x[["0050 同期報酬"]])
    x$超額 <- research_pp(x$超額)
    x
  })
  output$c55_roll_content <- shiny::renderUI({
    bundle <- c55_roll_bundle()
    dates <- range(bundle$rows$進場日)
    tagList(
      if (isTRUE(bundle$deployment_snapshot)) p(class = "time-info",
        paste0("目前顯示部署備用快照，進場日涵蓋 ", dates[1], " 至 ", dates[2], "。")),
      dateRangeInput("c55_roll_dates", "進場日期（預算涵蓋）", start = dates[1],
        end = dates[2], min = dates[1], max = dates[2], language = "zh-TW"),
      downloadButton("c55_roll_csv", "下載逐日明細 CSV"),
      plotOutput("c55_roll_plot", height = "280px"),
      tableOutput("c55_roll_summary")
    )
  })
  c55_rolling <- shiny::reactive({
    rows <- c55_roll_bundle()$rows
    dates <- input$c55_roll_dates
    if (length(dates) == 2L && all(!is.na(dates))) {
      rows <- rows[rows$進場日 >= dates[1] & rows$進場日 <= dates[2], , drop = FALSE]
    }
    rows
  })
  c55_roll_stats <- shiny::reactive({
    rows <- c55_rolling()
    periods <- c("21", "42", "63", "quarter")
    labels <- c("21 日", "42 日", "63 日", "下一季首日")
    do.call(rbind, lapply(seq_along(periods), function(i) {
      period <- rows[rows$期間 == periods[i], , drop = FALSE]
      complete <- period[period$狀態 == "完成", , drop = FALSE]
      spread <- complete$超額報酬
      n <- length(spread)
      data.frame(期間 = factor(labels[i], levels = labels), 進場日數 = nrow(period),
        完整樣本 = n, 未完成 = nrow(period) - n, 跑贏 = sum(spread > 1e-10),
        持平 = sum(abs(spread) <= 1e-10), 跑輸 = sum(spread < -1e-10),
        勝率 = if (n) mean(spread > 1e-10) else NA_real_,
        平均持有交易日 = if (n) mean(complete$持有交易日) else NA_real_,
        "0010" = if (n) mean(complete[["0010淨報酬"]]) else NA_real_,
        "0050" = if (n) mean(complete[["0050淨報酬"]]) else NA_real_,
        平均超額 = if (n) mean(spread) else NA_real_, check.names = FALSE)
    }))
  })
  output$c55_roll_summary <- shiny::renderTable({
    stats <- c55_roll_stats()
    for (name in c("勝率", "0010", "0050", "平均超額")) {
      stats[[name]] <- ifelse(is.na(stats[[name]]), "—", sprintf("%.2f%%", 100 * stats[[name]]))
    }
    stats
  }, digits = 1)
  output$c55_roll_plot <- shiny::renderPlot({
    stats <- c55_roll_stats()
    ggplot2::ggplot(stats, ggplot2::aes(期間, 100 * 勝率)) +
      ggplot2::geom_col(fill = "#28798a", width = .6, na.rm = TRUE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", 100 * 勝率)),
        vjust = -.4, na.rm = TRUE) +
      ggplot2::scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
      ggplot2::labs(x = "持有期間", y = "跑贏 0050 的進場比例（%）") + c40_theme_minimal()
  })
  output$c55_roll_csv <- shiny::downloadHandler(
    filename = function() "0010-逐日進場比較.csv",
    content = function(file) utils::write.csv(c55_rolling(), file,
      row.names = FALSE, fileEncoding = "UTF-8")
  )
  output$c55_sim_meta<-shiny::renderUI({
    if(c55_run_all_count()==0L)return(NULL)
    z<-tryCatch(c55_simulation(),error=function(e)e)
    if(inherits(z,"error"))return(shiny::div(class="warning-note",conditionMessage(z)))
    shiny::div(class="time-info",paste0("訊號截止 ",z$entry_signal,"；下一可成交日 ",z$entry_date,"；模擬至 ",z$end_date,"。調倉交易成本合計 NT$",formatC(round(z$total_cost),format="d",big.mark=","),"。"))
  })
  output$c55_sim_summary <- shiny::renderTable({
    result <- c55_simulation()
    last <- tail(result$curve, 1L)
    data.frame(
      "0010 累積報酬" = sprintf("%+.2f%%", last$cumulative_return * 100),
      "0050 累積報酬" = sprintf("%+.2f%%", last$benchmark_return * 100),
      "超額報酬" = sprintf("%+.2f 百分點", last$excess_return * 100),
      check.names = FALSE
    )
  }, striped = TRUE)
  output$c55_sim_plot<-shiny::renderPlot({
    z<-c55_simulation();shiny::req(!is.null(z));x<-z$curve
    long<-rbind(data.frame(date=x$date,value=x$portfolio_nav,label="0010"),
      data.frame(date=x$date,value=x$benchmark_nav,label="0050"))
    ggplot2::ggplot(long,ggplot2::aes(date,value,color=label))+ggplot2::geom_line(linewidth=.8)+
      ggplot2::labs(x=NULL,y="模擬資產淨值（NT$）",color=NULL)+c40_theme_minimal()
  })


  # v25：季度回測執行後，依已完成且實際回測使用的評分日期提供季別選單。
  observeEvent(v5_bt(), {
    z <- v5_bt()
    if (is.null(z) || !nrow(z$quarters)) return()
    q <- z$quarters
    q <- q[order(as.Date(q$評分日), decreasing = TRUE), , drop = FALSE]
    choices <- stats::setNames(format(as.Date(q$評分日), "%Y-%m-%d"),
      paste0(format(as.Date(q$評分日), "%Y-%m-%d"),
        " 評分｜", format(as.Date(q$成交日), "%m/%d"), "－",
        format(as.Date(q$出場日), "%Y/%m/%d")))
    shiny::updateSelectInput(session, "v25_rank_quarter", choices = choices,
      selected = unname(choices[1]))
  })

  # 不使用事後報酬選股：同 v5_backtest_v4()，先在歷史評分日執行 v4_score_table + v4_pick，
  # 再用回測所紀錄的下一交易日成交日與出場日計算全體可比較股的未來報酬名次。
  # 不改原季度回測結果（包括既有 IC、Spread），僅新增獨立相對排名報表。
  v25_rank_result <- shiny::reactive({
    z <- v5_bt()
    key <- as.character(input$v25_rank_quarter)
    shiny::req(!is.null(z), length(key)==1L, !is.na(key), nzchar(key))
    q <- z$quarters[format(as.Date(z$quarters$評分日), "%Y-%m-%d") == key,
                    , drop=FALSE]
    if (!nrow(q)) return(NULL)
    q <- q[1, , drop=FALSE]
    rated <- as.Date(q$評分日[1]); buy_date <- as.Date(q$成交日[1]); exit_date <- as.Date(q$出場日[1])
    d <- as.data.frame(data())
    d$date <- as.Date(d$date)
    d <- d[!is.na(d$date) & is.finite(d$adjusted) & d$adjusted > 0 &
             !is.na(d$symbol), , drop=FALSE]
    if (!nrow(d)) return(NULL)
    sc <- z$official_scores[[key]]
    if (is.null(sc) || nrow(sc) < 3L) return(NULL)
    held_symbols <- strsplit(q$持股代碼[1L], ",", fixed=TRUE)[[1L]]
    chosen <- sc[match(held_symbols, sc$symbol),,drop=FALSE]
    if (is.null(chosen) || !nrow(chosen)) return(NULL)

    # 同日同股票重複資料如存在，保留最後一筆；不內插缺少的進／出場價格。
    px <- d[d$date %in% c(buy_date,exit_date),c("symbol","date","adjusted"),drop=FALSE]
    px <- px[order(px$symbol,px$date),,drop=FALSE]
    px <- px[!duplicated(px[,c("symbol","date")],fromLast=TRUE),,drop=FALSE]
    b <- px[px$date==buy_date,,drop=FALSE]
    e <- px[px$date==exit_date,,drop=FALSE]
    syms <- as.character(sc$symbol)
    bp <- b$adjusted[match(syms,b$symbol)]
    ep <- e$adjusted[match(syms,e$symbol)]
    r <- ep/bp - 1
    ok <- is.finite(r) & is.finite(bp) & is.finite(ep) & bp>0 & ep>0
    if (!any(ok)) return(NULL)
    t <- sc[ok,,drop=FALSE]
    t$future_return <- as.numeric(r[ok])
    t$actual_rank <- rank(-t$future_return, ties.method="min",na.last="keep")
    t$selected <- t$symbol %in% chosen$symbol
    t <- t[order(t$actual_rank,-t$p10_smooth),,drop=FALSE]
    rownames(t) <- NULL
    selected <- t[t$selected,,drop=FALSE]
    if (!nrow(selected)) return(NULL)
    top_k <- min(10L,nrow(t))
    list(all=t, selected=selected, n=nrow(t), top_k=top_k,
      hit=sum(selected$actual_rank <= top_k),
      mean_selected=mean(selected$future_return),
      mean_universe=mean(t$future_return),
      rated=rated,buy=buy_date,exit=exit_date)
  })

  output$v25_rank_status <- shiny::renderUI({
    if (c55_run_all_count() < 1L)
      return(tags$p(class="v25-method-hint", "尚未執行季度回測。請先到『季度策略回測』按下執行，再選擇一季查看實際報酬排名。"))
    if (!shiny::isTruthy(input$v25_rank_quarter))
      return(tags$p(class="v25-method-hint", "回測完成後即可選擇歷史評分日。"))
    z <- v25_rank_result()
    if (is.null(z)) return(tags$p(class="v25-method-hint", "這一季沒有足夠的共同進出場價格可完成相對排名。"))
    tags$p(class="v25-method-hint",paste0("評分：",format(z$rated),"｜下一交易日進場：",format(z$buy),
      "｜出場：",format(z$exit),"｜同期可比較：",z$n," 檔股票（未扣交易成本）"))
  })
  output$v25_rank_summary <- shiny::renderUI({
    z <- v25_rank_result();shiny::req(!is.null(z))
    cell <- function(label,value,desc) div(class="v25-rank-card",tags$small(label),
       tags$strong(value),tags$small(desc))
    div(class="v25-rank-grid",
      cell("入選股票的未來前 10 名命中",sprintf("%d／%d 檔",z$hit,nrow(z$selected)),
           paste0("全體 ",z$n," 檔，隨機命中比例約 ",sprintf("%.1f%%",100*z$top_k/z$n))),
      cell("入選股票平均報酬",sprintf("%+.2f%%",100*z$mean_selected),
           "每檔股票算一票、取算術平均；未扣交易成本"),
      cell("比全體股票平均高／低多少",sprintf("%+.2f 個百分點",100*(z$mean_selected-z$mean_universe)),
           paste0("同期可比較的 ",z$n," 檔股票（含入選股）平均報酬 ",
                  sprintf("%+.2f%%",100*z$mean_universe)))
    )
  })
  output$v25_rank_selected <- shiny::renderTable({
    z <- v25_rank_result();shiny::req(!is.null(z))
    t <- z$selected[order(z$selected$rank),,drop=FALSE]
    data.frame(選股時評分名次 = t$rank,
      股票 = paste0(t$name,"（",t$symbol,"）"),
      選股分數 = sprintf("%.1f",t$p10_smooth),
      未來實際報酬 = sprintf("%+.2f%%",100*t$future_return),
      實際報酬排名 = paste0(t$actual_rank,"／",z$n),
      check.names=FALSE,stringsAsFactors=FALSE)
  },striped=TRUE,bordered=TRUE,hover=TRUE)
  output$v25_rank_all <- shiny::renderTable({
    z <- v25_rank_result();shiny::req(!is.null(z))
    t <- z$all
    data.frame(實際報酬名次=t$actual_rank,
      股票=paste0(t$name,"（",t$symbol,"）"),
      `0010入選`=ifelse(t$selected,"✓","—"),
      選股時分數名次=t$rank,
      分數=sprintf("%.1f",t$p10_smooth),
      未來實際報酬=sprintf("%+.2f%%",100*t$future_return),
      check.names=FALSE,stringsAsFactors=FALSE)
  },striped=TRUE,bordered=TRUE,hover=TRUE)
  output$v25_rank_csv <- shiny::downloadHandler(
    filename=function(){paste0("0010_future_return_rank_",input$v25_rank_quarter,".csv")},
    content=function(file){
      z <- v25_rank_result();shiny::req(!is.null(z))
      t <- z$all
      result <- data.frame(評分日=format(z$rated),成交日=format(z$buy),出場日=format(z$exit),
        symbol=t$symbol,name=t$name,selected=t$selected,
        score_rank=t$rank,score=t$p10_smooth,
        realized_return=t$future_return,realized_rank=t$actual_rank,
        stringsAsFactors=FALSE)
      utils::write.csv(result,file,row.names=FALSE,fileEncoding="UTF-8")
    })


  # v22：全體樣本外誤差比較。沿用 v5_garch_oos()；按鈕觸發，結果在同一工作階段快取。
  v22_all_oos <- cached_analysis("v22_all_oos", function() NULL, function() {
    d <- as.data.frame(data())
    d <- d[d$symbol %in% stock_info$symbol &
             is.finite(d$adjusted) & d$adjusted > 0 & !is.na(d$date), , drop = FALSE]
    d <- d[order(d$symbol, d$date), , drop = FALSE]
    by_stock <- split(d$adjusted, as.character(d$symbol))
    by_stock_date <- split(as.Date(d$date), as.character(d$symbol))
    syms <- unique(as.character(stock_info$symbol))
    rows <- vector("list", length(syms))
    horizon_rows <- list()
    shiny::withProgress(message = "全體 GARCH 樣本外驗證中…", value = 0, {
      for (k in seq_along(syms)) {
        symbol <- syms[k]
        shiny::setProgress(k / length(syms),
                           detail = paste0("第 ", k, " / ", length(syms), " 檔：", symbol))
        px <- by_stock[[symbol]]
        stock_dates<-if(is.null(px))NULL else as.Date(by_stock_date[[symbol]])
        obj <- if (is.null(px) || length(px) < 601L) NULL else
          tryCatch(v5_garch_oos(px,dates=stock_dates), error = function(e) NULL)
        q <- if (!is.null(obj) && !is.null(obj$table)) obj$table else NULL
        complete <- !is.null(q) && nrow(q) == 3L &&
          all(c("模型", "QLIKE", "RMSE", "MAE") %in% names(q)) &&
          all(is.finite(q$QLIKE)) && all(is.finite(q$RMSE)) &&
          all(is.finite(q$MAE)) && isTRUE(obj$fit$converged)
        if (complete) {
          if(!is.null(obj$horizon_table)&&nrow(obj$horizon_table)) {
            hh<-obj$horizon_table
            hh$股票代號<-symbol;hh$股票<-get_stock_name_one(symbol)
            horizon_rows[[length(horizon_rows)+1L]]<-hh
          }
          model_order <- c("GARCH(1,1)", "EWMA(0.94)", "21 日滾動")
          idx <- match(model_order, q$模型)
          vals <- q$QLIKE[idx]
          mae_vals <- q$MAE[idx]
          rmse_vals <- q$RMSE[idx]
          complete <- !anyNA(idx) && all(is.finite(vals)) &&
            all(is.finite(mae_vals)) && all(is.finite(rmse_vals))
        }
        if (complete) {
          best <- if (sum(abs(vals - min(vals)) < 1e-8) > 1L) "並列" else
            model_order[which.min(vals)]
          rows[[k]] <- data.frame(
            股票代號 = symbol, 股票 = get_stock_name_one(symbol),
            狀態 = "有效", 樣本外天數 = obj$n_test,
            GARCH = vals[1], EWMA = vals[2], ROLL21 = vals[3],
            GARCH_MAE = mae_vals[1], EWMA_MAE = mae_vals[2], ROLL21_MAE = mae_vals[3],
            GARCH_RMSE = rmse_vals[1], EWMA_RMSE = rmse_vals[2], ROLL21_RMSE = rmse_vals[3],
            最佳方法 = best, stringsAsFactors = FALSE
          )
        } else {
          status <- if (is.null(px) || length(px) < 601L) "資料不足" else
            if (!is.null(obj) && !is.null(obj$fit) &&
                !isTRUE(obj$fit$converged)) "估計未收斂" else "估計／指標無效"
          rows[[k]] <- data.frame(
            股票代號 = symbol, 股票 = get_stock_name_one(symbol),
            狀態 = status, 樣本外天數 = NA_integer_,
            GARCH = NA_real_, EWMA = NA_real_, ROLL21 = NA_real_,
            GARCH_MAE = NA_real_, EWMA_MAE = NA_real_, ROLL21_MAE = NA_real_,
            GARCH_RMSE = NA_real_, EWMA_RMSE = NA_real_, ROLL21_RMSE = NA_real_,
            最佳方法 = "—", stringsAsFactors = FALSE
          )
        }
      }
    })
    all_stocks <- do.call(rbind, rows)
    valid <- all_stocks[all_stocks$狀態 == "有效", , drop = FALSE]
    mods <- c("GARCH(1,1)", "EWMA(0.94)", "21 日滾動")
    keys <- c("GARCH", "EWMA", "ROLL21")
    means <- if (nrow(valid)) vapply(keys, function(z) mean(valid[[z]]), numeric(1)) else rep(NA_real_, 3)
    # 與 QLIKE 相同有效股票集合，逐檔計算後等權平均；RMSE 不宣稱為全體合併 RMSE。
    mean_mae <- if (nrow(valid)) vapply(paste0(keys, "_MAE"),
      function(z) mean(valid[[z]]), numeric(1)) else rep(NA_real_, 3)
    mean_rmse <- if (nrow(valid)) vapply(paste0(keys, "_RMSE"),
      function(z) mean(valid[[z]]), numeric(1)) else rep(NA_real_, 3)
    wins <- vapply(mods, function(z) sum(valid$最佳方法 == z), integer(1))
    avg <- data.frame(模型 = mods, 平均QLIKE = unname(means),
                      平均MAE = unname(mean_mae), 平均RMSE = unname(mean_rmse),
                      領先股票數 = unname(wins), stringsAsFactors = FALSE)
    hraw<-if(length(horizon_rows))do.call(rbind,horizon_rows) else data.frame()
    havg<-if(nrow(hraw))stats::aggregate(cbind(RMSE,MAE,QLIKE,預測起點數)~預測期+模型,
       data=hraw,FUN=mean) else data.frame()
    list(stocks = all_stocks, valid = valid, avg = avg, total = length(syms),
         horizon=hraw,horizon_avg=havg)
  })

  output$v22_all_status <- shiny::renderUI({
    z <- v22_all_oos()
    if (is.null(z)) return(tags$div(class = "v22-all-note",
      "尚未執行全體樣本外比較。點擊上方按鈕後，才會對各檔股票進行估計與測試。"))
    if (!nrow(z$valid)) return(tags$div(class = "v22-all-note",
      "本次沒有可用的完整比較結果。請檢查個股資料長度與模型收斂狀態。"))
    tags$p(class = "v22-note", paste0("本次有效比較 ", nrow(z$valid),
      " / ", z$total, " 檔；其餘 ", z$total-nrow(z$valid),
      " 檔因資料不足、估計未收斂或指標無效未列入平均。"))
  })

  output$v22_all_kpis <- shiny::renderUI({
    z <- v22_all_oos()
    if (is.null(z) || !nrow(z$valid)) return(NULL)
    n <- nrow(z$valid)
    gw <- sum(z$valid$最佳方法 == "GARCH(1,1)")
    best_mae <- z$avg[which.min(z$avg$平均MAE), , drop = FALSE]
    card <- function(label, val, desc) tags$div(class = "v22-kpi",
      tags$div(class = "v22-kpi-label", label),
      tags$div(class = "v22-kpi-num", val),
      tags$div(class = "v22-kpi-desc", desc))
    tags$div(class = "v22-kpis",
      card("有效比較股票", paste0(n, " / ", z$total, " 檔"), "逐檔 80% / 20% 樣本外測試"),
      card("GARCH 領先比例", sprintf("%.1f%%", 100*gw/n), paste0(gw, " 檔的 QLIKE 最低")),
      card("全體平均 MAE 最低", sprintf("%.3f 百分點", best_mae$平均MAE),
           paste0(best_mae$模型, "（每日幅度誤差）")))
  })

  # v23：將三個散點改為「QLIKE 最低的股票檔數」單色長條；QLIKE 原始數值仍列於下方表格。
  output$v22_all_qlike_plot <- shiny::renderPlot({
    z <- v22_all_oos()
    shiny::req(!is.null(z), nrow(z$valid) > 0L)
    t <- z$avg
    n <- nrow(z$valid)
    t <- t[order(t$領先股票數, decreasing = TRUE), , drop = FALSE]
    t$模型 <- factor(t$模型, levels = rev(as.character(t$模型)))
    t$文字位置 <- t$領先股票數 + max(0.7, n * 0.018)
    t$標籤 <- sprintf("%d 檔（%.1f%%）", t$領先股票數, 100 * t$領先股票數 / n)
    ggplot2::ggplot(t, ggplot2::aes(x = 領先股票數, y = 模型)) +
      ggplot2::geom_col(width = 0.56, fill = "#6f98b5") +
      ggplot2::geom_text(ggplot2::aes(x = 文字位置, label = 標籤),
                         hjust = 0, color = "#3f5e77", size = 4) +
      ggplot2::scale_x_continuous(
        limits = c(0, max(3, n * 1.25)),
        breaks = function(x) pretty(x, n = 5),
        expand = ggplot2::expansion(mult = c(0, 0))) +
      ggplot2::labs(x = "QLIKE 最低的股票數（檔）", y = NULL) +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                     panel.grid.minor = ggplot2::element_blank(),
                     plot.margin = ggplot2::margin(8, 12, 8, 8))
  })

  # v24：全體平均 MAE，使用與 QLIKE 完全相同的有效股票樣本。
  # 單位是百分點（r = 100 * diff(log(price))），不是錯誤率／準確率。
  output$v24_all_mae_plot <- shiny::renderPlot({
    z <- v22_all_oos()
    shiny::req(!is.null(z), nrow(z$valid) > 0L)
    t <- z$avg[order(z$avg$平均MAE, decreasing = FALSE), , drop = FALSE]
    t$模型 <- factor(t$模型, levels = rev(as.character(t$模型)))
    t$標籤 <- sprintf("%.3f 百分點", t$平均MAE)
    hi <- max(t$平均MAE)
    t$文字位置 <- t$平均MAE + max(hi * 0.025, 0.008)
    ggplot2::ggplot(t, ggplot2::aes(x = 平均MAE, y = 模型)) +
      ggplot2::geom_col(width = 0.56, fill = "#729ab5") +
      ggplot2::geom_text(ggplot2::aes(x = 文字位置, label = 標籤),
                         hjust = 0, color = "#3f5e77", size = 3.9) +
      ggplot2::scale_x_continuous(
        limits = c(0, max(0.20, hi * 1.35)),
        breaks = function(x) pretty(x, n = 5),
        expand = ggplot2::expansion(mult = c(0, 0))) +
      ggplot2::labs(x = "各股票等權平均 MAE（百分點；越低越好）", y = NULL) +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                     panel.grid.minor = ggplot2::element_blank(),
                     plot.margin = ggplot2::margin(8, 12, 8, 8))
  })

  output$v22_all_summary_table <- shiny::renderTable({
    z <- v22_all_oos()
    shiny::req(!is.null(z), nrow(z$valid) > 0L)
    t <- z$avg[order(z$avg$平均MAE), , drop = FALSE]
    data.frame(方法 = t$模型,
               '平均MAE（百分點）' = sprintf("%.3f", t$平均MAE),
               '平均RMSE（百分點）' = sprintf("%.3f", t$平均RMSE),
               '平均QLIKE' = sprintf("%.4f", t$平均QLIKE),
               領先股票數 = t$領先股票數,
               領先比例 = sprintf("%.1f%%", 100*t$領先股票數/nrow(z$valid)),
               check.names = FALSE)
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$v22_all_horizon_table <- shiny::renderTable({
    z<-v22_all_oos()
    if(is.null(z)||is.null(z$horizon_avg)||!nrow(z$horizon_avg))
      return(data.frame(提示="尚無有效完整的 63 日樣本外預測區塊。"))
    h<-z$horizon_avg
    data.frame(預測期=paste0(h$預測期," 日"),模型=h$模型,
      有效預測起點=round(h$預測起點數),
      股票等權平均MAE=sprintf("%.4f 百分點",h$MAE),
      股票等權平均RMSE=sprintf("%.4f 百分點",h$RMSE),
      股票等權平均QLIKE=sprintf("%.4f",h$QLIKE),
      check.names=FALSE,stringsAsFactors=FALSE)
  },striped=TRUE,bordered=TRUE,hover=TRUE)

  output$v22_all_conclusion <- shiny::renderUI({
    z <- v22_all_oos()
    if (is.null(z) || !nrow(z$valid)) return(NULL)
    t <- z$avg
    best_qlike <- t$模型[which.min(t$平均QLIKE)]
    best_mae <- t$模型[which.min(t$平均MAE)]
    n <- nrow(z$valid)
    tags$div(class = "v22-all-note",
      tags$strong("本次結果怎麼看？"),
      tags$div(paste0("以平均 MAE 衡量每日幅度誤差，", best_mae,
        " 最低；以平均 QLIKE 衡量波動預測，", best_qlike, " 最低。")),
      tags$div(paste0("GARCH 在 ", sum(z$valid$最佳方法 == "GARCH(1,1)"),
        " / ", n, " 檔股票的 QLIKE 領先。不同指標可能有不同結論；",
        "誤差較小不等於差異具有統計顯著性，也不保證投資報酬。")))
  })

  output$v22_all_stock_table <- shiny::renderTable({
    z <- v22_all_oos()
    shiny::req(!is.null(z))
    t <- z$stocks
    data.frame(股票 = paste0(t$股票, "（", t$股票代號, "）"),
      狀態 = t$狀態, 樣本外日數 = ifelse(is.na(t$樣本外天數), "—", t$樣本外天數),
      GARCH = ifelse(is.finite(t$GARCH), sprintf("%.4f", t$GARCH), "—"),
      EWMA = ifelse(is.finite(t$EWMA), sprintf("%.4f", t$EWMA), "—"),
      `21日滾動` = ifelse(is.finite(t$ROLL21), sprintf("%.4f", t$ROLL21), "—"),
      QLIKE最低 = t$最佳方法, check.names = FALSE)
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$v22_all_download <- shiny::downloadHandler(
    filename = function() paste0("0010_oos_compare_", Sys.Date(), ".csv"),
    content = function(file) {
      z <- v22_all_oos()
      shiny::req(!is.null(z))
      utils::write.csv(z$stocks, file = file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # 同一張單檔圖呈現全部三種受比較模型，沿用 v5_goos() 的現有輸出。
  output$v22_single_all_plot <- shiny::renderPlot({
    z <- v5_goos()
    shiny::req(!is.null(z), !is.null(z$series), nrow(z$series) > 0L)
    s <- z$series
    d <- rbind(
      data.frame(日數 = seq_len(nrow(s)), 值 = s$obs, 模型 = "實際 |日報酬|"),
      data.frame(日數 = seq_len(nrow(s)), 值 = s$garch, 模型 = "GARCH 預測"),
      data.frame(日數 = seq_len(nrow(s)), 值 = s$ewma, 模型 = "EWMA 預測"),
      data.frame(日數 = seq_len(nrow(s)), 值 = s$roll, 模型 = "21 日滾動")
    )
    ggplot2::ggplot(d, ggplot2::aes(x = 日數, y = 值, colour = 模型)) +
      ggplot2::geom_line(linewidth = 0.65, alpha = 0.88) +
      ggplot2::labs(title = "樣本外每日波動幅度比較", x = "測試期間交易日序號",
                    y = "日波動／|報酬|（%）", colour = NULL) +
      c40_theme_minimal() +
      ggplot2::theme(legend.position = "bottom",
                     plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })

  # v15：模型驗證頁的白話摘要；讀取現有診斷與樣本外計算結果，不改模型。
  output$v15_forecast_summary <- shiny::renderUI({
    o <- v5_goos()
    if (is.null(o) || is.null(o$table) || !nrow(o$table)) {
      return(tags$div(
        tags$strong(class = "v15-key-number", "尚無可比較結果"),
        tags$p(class = "v15-key-copy", "目前樣本不足，或尚未取得可用的模型估計結果。")
      ))
    }
    t <- o$table
    g_idx <- which(t$模型 == "GARCH(1,1)")
    if (length(g_idx) != 1L || nrow(t) < 2L) {
      return(tags$p(class = "v15-key-copy", "此檔股票沒有完整的模型比較結果。"))
    }
    metrics <- c("RMSE", "MAE", "QLIKE")
    complete <- all(vapply(metrics, function(k) {
      k %in% names(t) && all(is.finite(as.numeric(t[[k]])))
    }, logical(1)))
    if (!complete) {
      return(tags$p(class = "v15-key-copy", "目前有誤差指標尚未取得有效數值，請參考下方完整表格。"))
    }
    wins <- vapply(metrics, function(k) {
      as.numeric(t[[k]][g_idx]) < min(as.numeric(t[[k]][-g_idx]))
    }, logical(1))
    n_win <- sum(wins)
    best_qlike <- as.character(t$模型[which.min(as.numeric(t$QLIKE))])
    summary <- if (n_win == 3L) {
      "GARCH 的三項誤差都低於另外兩種方法。"
    } else if (n_win > 0L) {
      paste0("GARCH 在 ", n_win, " 項指標表現最佳；不同指標的結論不完全一致。")
    } else {
      "GARCH 在這三項指標都沒有明確領先其他兩種方法。"
    }
    tags$div(
      tags$strong(class = "v15-key-number", paste0("GARCH：", n_win, " / 3 項誤差領先")),
      tags$p(class = "v15-key-copy", summary),
      tags$p(class = "v15-key-copy", paste0("QLIKE 最低：", best_qlike, "；樣本外交易日 ", o$n_test, " 日。"))
    )
  })

  output$v15_diag_summary <- shiny::renderUI({
    g <- v5_gdiag()
    if (is.null(g) || is.null(g$table)) {
      return(tags$div(
        tags$strong(class = "v15-key-number", "尚無診斷結果"),
        tags$p(class = "v15-key-copy", "目前未取得可用的 GARCH 殘差檢定。")
      ))
    }
    ps <- as.numeric(g$table$p值)
    n_valid <- sum(is.finite(ps))
    if (!n_valid) {
      return(tags$p(class = "v15-key-copy", "目前檢定 p 值不足，無法進行摘要判讀。"))
    }
    flagged <- sum(is.finite(ps) & ps <= 0.05)
    fit_text <- if (isTRUE(g$fit$converged)) "估計已收斂。" else "估計收斂狀況需留意。"
    message <- if (flagged == 0L) {
      "目前檢定未發現顯著殘留相關；仍不代表模型一定正確。"
    } else {
      paste0("有 ", flagged, " 項檢定 p 值不大於 0.05，表示可能仍存在未捕捉的結構。")
    }
    tags$div(
      tags$strong(class = "v15-key-number", paste0(flagged, " / ", n_valid, " 項需留意")),
      tags$p(class = "v15-key-copy", message),
      tags$p(class = "v15-key-copy", fit_text)
    )
  })
  # ============================================================
  # v4 首頁：0010 總覽
  # 貼在 server 內（位置任意，建議最後）
  # 依賴：v4_score.R、v4_drawdown.R
  # ============================================================
  # v11：第二頁雙排名對照用資料；只讀現有 v4_tbl()，不重算或改寫模型分數。
  output$rank_compare_mom_top <- shiny::renderTable({
    t <- v4_tbl()
    shiny::req(!is.null(t), nrow(t) > 0)
    o <- utils::head(t[order(-t$mom_score), , drop = FALSE], 10)
    data.frame(
      名次 = seq_len(nrow(o)),
      股票 = paste0(o$name, "（", o$symbol, "）"),
      動能分 = sprintf("%.1f", o$mom_score),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$rank_compare_risk_top <- shiny::renderTable({
    t <- v4_tbl()
    shiny::req(!is.null(t), nrow(t) > 0)
    o <- utils::head(t[order(-t$risk_score), , drop = FALSE], 10)
    data.frame(
      名次 = seq_len(nrow(o)),
      股票 = paste0(o$name, "（", o$symbol, "）"),
      風險穩定分 = sprintf("%.1f", o$risk_score),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  # v12：兩側長條圖直接顯示 Top 10。沿用 v4_tbl() 現有分數，完全不改計算。
  rank_compare_bar_v8 <- function(t, score_key, bar_color, axis_name) {
    x <- t[is.finite(t[[score_key]]), , drop = FALSE]
    x <- utils::head(x[order(-x[[score_key]], x$symbol), , drop = FALSE], 10)
    shiny::validate(shiny::need(nrow(x) > 0, "目前沒有可用的評分資料。"))
    names <- paste0(x$name, "（", x$symbol, "）")
    df <- data.frame(stock = factor(names, levels = rev(names)), score = x[[score_key]])
    ggplot2::ggplot(df, ggplot2::aes(x = stock, y = score)) +
      ggplot2::geom_col(fill = bar_color, width = 0.7) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", score)),
                         hjust = -0.12, size = 3.5, fontface = "bold", color = "#405369") +
      ggplot2::coord_flip(clip = "off") +
      ggplot2::scale_y_continuous(limits = c(0, 112), breaks = c(0, 25, 50, 75, 100),
                                  expand = ggplot2::expansion(mult = c(0, 0))) +
      ggplot2::labs(x = NULL, y = axis_name) +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(plot.title = ggplot2::element_blank(),
                     panel.grid.major.y = ggplot2::element_blank(),
                     panel.grid.minor = ggplot2::element_blank(),
                     axis.text.y = ggplot2::element_text(size = 10.2, color = "#344f66"),
                     axis.text.x = ggplot2::element_text(size = 10, color = "#73869a"),
                     axis.title.x = ggplot2::element_text(size = 10, color = "#62778b"),
                     plot.margin = ggplot2::margin(8, 23, 8, 7))
  }

  output$rank_compare_mom_chart_v8 <- shiny::renderPlot({
    t <- v4_tbl()
    shiny::req(!is.null(t), nrow(t) > 0)
    rank_compare_bar_v8(t, "mom_score", "#5289c0", "動能分（0～100）")
  }, res = 110)

  output$rank_compare_risk_chart_v8 <- shiny::renderPlot({
    t <- v4_tbl()
    shiny::req(!is.null(t), nrow(t) > 0)
    rank_compare_bar_v8(t, "risk_score", "#d39651", "風險穩定分（0～100）")
  }, res = 110)

  # 原始 v6_mom_table 在 v5_server.R；改成新的顯示表，避免動到共用模組。
  output$rank_compare_mom_detail <- shiny::renderTable({
    t <- v4_tbl()
    shiny::req(!is.null(t), nrow(t) > 0)
    o <- t[order(-t$mom_score), , drop = FALSE]
    data.frame(
      名次 = seq_len(nrow(o)),
      股票 = paste0(o$name, "（", o$symbol, "）"),
      動能分 = sprintf("%.1f", o$mom_score),
      `6個月報酬` = ifelse(is.finite(o$r6), sprintf("%+.1f%%", o$r6 * 100), "—"),
      `12-1個月報酬` = ifelse(is.finite(o$r12_1), sprintf("%+.1f%%", o$r12_1 * 100), "—"),
      `0010分` = sprintf("%.1f", o$p10_smooth),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$v4_risk_decomp <- shiny::renderTable({
    t <- v4_tbl()
    shiny::req(!is.null(t))
    o <- t[order(-t$risk_score), , drop = FALSE]
    data.frame(
      排名 = seq_len(nrow(o)),
      股票 = paste0(o$name, "（", o$symbol, "）"),
      風險穩定分 = sprintf("%.1f", o$risk_score),
      波動 = sprintf("%.1f", o$p_vol),
      回撤 = sprintf("%.1f", o$p_mdd),
      `CVaR` = sprintf("%.1f", o$p_cvar),
      Sharpe = sprintf("%.1f", o$p_sharpe),
      `GARCH` = sprintf("%.1f", o$p_garch),
      `GARCH 比值` = ifelse(is.finite(o$ratio), sprintf("%.2f", o$ratio), "—"),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  
  v4_cap_amount <- 1000000   # 首頁試算金額
  
  # ---- 價格矩陣 ----
  v4_pm <- shiny::reactive({
    d <- as.data.frame(data())
    d <- d[d$symbol %in% c("0050", stock_info$symbol), , drop = FALSE]
    d <- d[!is.na(d$adjusted) & d$adjusted > 0, , drop = FALSE]
    d <- d[order(d$date), , drop = FALSE]
    
    w <- as.data.frame(
      tidyr::pivot_wider(d[, c("date", "symbol", "adjusted")],
                         names_from = symbol, values_from = adjusted)
    )
    dates <- as.Date(w$date)
    m <- as.matrix(w[, -1, drop = FALSE])
    rownames(m) <- as.character(dates)
    storage.mode(m) <- "double"
    m
  })
  
  # ---- 分數表（若 GARCH 表已存在就一併納入）----
  c55_live_garch_cache <- new.env(parent=emptyenv())
  v4_tbl <- cached_analysis("latest_score", function() NULL, function() {
    d <- as.data.frame(data())
    d$date <- as.Date(d$date)
    asof <- max(d$date[is.finite(d$adjusted)&d$adjusted>0],na.rm=TRUE)
    shiny::req(is.finite(as.numeric(asof)))
    g <- v5_garch_snapshot(d[d$date<=asof,,drop=FALSE],asof,
      c55_live_garch_cache,cache_path="data/garch_live_cache.rds")
    v4_score_table(d[d$date<=asof,,drop=FALSE],end_date=asof,garch_tbl=g)
  })
  
  v4_sel <- shiny::reactive({
    t <- v4_tbl()
    shiny::req(!is.null(t), nrow(t) >= 10)
    v4_pick(t, 10)
  })
  
  v4_w <- shiny::reactive({
    s <- v4_sel()
    shiny::req(nrow(s) > 0)
    v4_weights(s, scheme = "inv_vol", cap = 0.20)
  })
  
  # ============================================================
  # v10 第二頁：動能／風險權重實驗（只讀既有分數，不影響 v4_tbl / v4_sel）
  # ============================================================
  rank_lab_mix <- function(t, momentum_pct = 70) {
    if (is.null(t) || !nrow(t)) return(t)
    x <- t
    a <- max(0, min(100, as.numeric(momentum_pct))) / 100
    x$p10_score <- a * x$mom_score + (1 - a) * x$risk_score
    x$p10_smooth <- x$p10_score  # 現行排名未啟用跨期平滑
    x <- x[order(-x$p10_score, x$symbol), , drop = FALSE]
    x$rank <- seq_len(nrow(x))
    rownames(x) <- NULL
    x
  }

  shiny::observeEvent(input$rank_lab_all_mom, {
    shiny::updateSliderInput(session, "rank_lab_mom_weight", value = 100)
  })
  shiny::observeEvent(input$rank_lab_all_risk, {
    shiny::updateSliderInput(session, "rank_lab_mom_weight", value = 0)
  })
  shiny::observeEvent(input$rank_lab_half, {
    shiny::updateSliderInput(session, "rank_lab_mom_weight", value = 50)
  })
  shiny::observeEvent(input$rank_lab_default, {
    shiny::updateSliderInput(session, "rank_lab_mom_weight", value = 70)
  })

  output$rank_lab_date <- shiny::renderText({
    d <- as.Date(rownames(v4_pm()))
    as.character(max(d, na.rm = TRUE))
  })

  output$rank_lab_mix_text <- shiny::renderText({
    w <- input$rank_lab_mom_weight
    shiny::req(!is.null(w))
    paste0(w, "% ／ ", 100 - w, "%")
  })
  output$rank_lab_formula <- shiny::renderText({
    w <- input$rank_lab_mom_weight
    shiny::req(!is.null(w))
    sprintf("%.2f × 動能分 ＋ %.2f × 風險分", w / 100, (100 - w) / 100)
  })

  rank_lab_current <- shiny::reactive({
    shiny::req(!is.null(input$rank_lab_mom_weight))
    rank_lab_mix(v4_tbl(), input$rank_lab_mom_weight)
  })
  rank_lab_selection <- shiny::reactive({
    x <- rank_lab_current()
    shiny::req(!is.null(x), nrow(x) > 0)
    v4_pick(x, n = 10, max_industry = V4_SCREEN$max_industry)
  })

  output$rank_lab_top10_plot <- shiny::renderPlot({
    s <- rank_lab_selection()
    shiny::validate(shiny::need(nrow(s) > 0, "目前沒有符合選股條件的股票。"))
    d <- data.frame(
      label = factor(paste0(s$name, "（", s$symbol, "）"),
                     levels = rev(paste0(s$name, "（", s$symbol, "）"))),
      score = s$p10_score
    )
    ggplot2::ggplot(d, ggplot2::aes(x = label, y = score)) +
      ggplot2::geom_col(fill = "#7fa9d3", width = 0.7) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = c(0, 0.03))) +
      ggplot2::labs(title = "目前權重下選出的十檔", x = NULL, y = "合成分數（0～100）") +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })

  output$rank_lab_selected_table <- shiny::renderTable({
    s <- rank_lab_selection()
    shiny::req(nrow(s) > 0)
    data.frame(
      入選序 = seq_len(nrow(s)),
      股票 = paste0(s$name, "（", s$symbol, "）"),
      產業 = s$industry,
      動能分 = sprintf("%.1f", s$mom_score),
      風險分 = sprintf("%.1f", s$risk_score),
      合成分 = sprintf("%.1f", s$p10_score),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$rank_lab_full_table <- shiny::renderTable({
    t <- rank_lab_current()
    s <- rank_lab_selection()
    shiny::req(!is.null(t))
    state <- ifelse(!t$pass, t$reason,
                    ifelse(t$symbol %in% s$symbol, "入選", "未入選（名次或產業上限）"))
    data.frame(
      名次 = seq_len(nrow(t)),
      股票 = paste0(t$name, "（", t$symbol, "）"),
      動能分 = sprintf("%.1f", t$mom_score),
      風險分 = sprintf("%.1f", t$risk_score),
      合成分 = sprintf("%.1f", t$p10_score),
      篩選狀態 = state,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  # 共用批次預算的 21 組結果；當期權重滑桿只切換圖上的標示。
  rank_lab_garch_cache <- new.env(parent=emptyenv())
  rank_lab_history <- cached_analysis("rank_lab_history", function() NULL, function() {
    weights <- seq(0, 100, by = 5)
    labels <- paste0(weights, "／", 100 - weights)
    labels[weights == 0] <- "純風險 0／100"
    labels[weights == 50] <- "各半 50／50"
    labels[weights == 70] <- "現行 70／30"
    labels[weights == 100] <- "純動能 100／0"
    cases <- stats::setNames(weights, labels)
    d <- as.data.frame(data())
    d$date <- as.Date(d$date)
    d <- d[d$symbol %in% c("0050", stock_info$symbol) &
             is.finite(d$adjusted) & d$adjusted > 0 & !is.na(d$date),
           c("date", "symbol", "adjusted"), drop = FALSE]
    d <- d[order(d$date, d$symbol), , drop = FALSE]
    shiny::validate(shiny::need(nrow(d) > 0, "沒有足夠歷史價格資料。"))

    wide <- as.data.frame(tidyr::pivot_wider(d,
               names_from = symbol, values_from = adjusted))
    wide <- wide[order(wide$date), , drop = FALSE]
    dates <- as.Date(wide$date)
    pm <- as.matrix(wide[, setdiff(names(wide), "date"), drop = FALSE])
    storage.mode(pm) <- "double"
    rownames(pm) <- as.character(dates)
    # 和既有 v5 季度回測共用季末定義；評分日後下一交易日買入、持有 63 交易日。
    quarters <- v5_quarter_ends(dates)
    quarters <- quarters[quarters > 300 & quarters + 64 <= length(dates)]
    shiny::validate(shiny::need(length(quarters) > 0, "尚無可檢驗的完整季度。"))

    hist <- list()
    shiny::withProgress(message = "比較歷史評分權重…", value = 0, {
      for (k in seq_along(quarters)) {
        i <- quarters[k]
        shiny::setProgress(k / length(quarters),
          detail = paste0("第 ", k, "／", length(quarters), " 個評分季"))
        asof_data <- d[d$date <= dates[i], , drop = FALSE]
        garch_at_date <- try(v5_garch_snapshot(asof_data,dates[i],rank_lab_garch_cache,
          cache_path="data/garch_quarter_cache.rds"),silent=TRUE)
        if(inherits(garch_at_date,"try-error"))garch_at_date<-NULL
        score <- try(v4_score_table(asof_data,end_date=dates[i],garch_tbl=garch_at_date), silent = TRUE)
        if (inherits(score, "try-error") || is.null(score) || nrow(score) < 20) next

        buy_i <- i + 1L
        sell_i <- buy_i + 63L
        if (sell_i > nrow(pm)) next
        buy_px <- pm[buy_i, ]
        sell_px <- pm[sell_i, ]
        fwd <- sell_px / buy_px - 1
        fwd[!is.finite(buy_px) | buy_px <= 0 | !is.finite(sell_px) |
              sell_px <= 0 | !is.finite(fwd)] <- NA_real_

        for (case_name in names(cases)) {
          w <- cases[[case_name]]
          t <- rank_lab_mix(score, w)
          selected <- v4_pick(t, n = 10, max_industry = V4_SCREEN$max_industry)
          if (nrow(selected) < 3) next
          eligible <- t[t$pass & is.finite(t$p10_score), , drop = FALSE]
          bottom_pool <- eligible[!eligible$symbol %in% selected$symbol, , drop = FALSE]
          bottom_syms <- utils::tail(bottom_pool$symbol, 10)

          top_fwd <- fwd[match(selected$symbol, names(fwd))]
          bottom_fwd <- fwd[match(bottom_syms, names(fwd))]
          top_mean <- if (sum(is.finite(top_fwd)) >= 3) mean(top_fwd, na.rm = TRUE) else NA_real_
          bottom_mean <- if (length(bottom_syms) >= 3 && sum(is.finite(bottom_fwd)) >= 3)
            mean(bottom_fwd, na.rm = TRUE) else NA_real_
          spread <- if (is.finite(top_mean) && is.finite(bottom_mean))
            top_mean - bottom_mean else NA_real_

          ranked_syms <- eligible$symbol
          fut <- fwd[match(ranked_syms, names(fwd))]
          raw_score <- eligible$p10_score
          ok <- is.finite(raw_score) & is.finite(fut)
          ic <- if (sum(ok) >= 5 && stats::sd(raw_score[ok]) > 0 &&
                    stats::sd(fut[ok]) > 0)
            suppressWarnings(stats::cor(raw_score[ok], fut[ok], method = "spearman"))
          else NA_real_

          hist[[length(hist) + 1L]] <- data.frame(
            scenario = case_name, pct = w, date = dates[i],
            top = top_mean, spread = spread, ic = ic,
            stringsAsFactors = FALSE)
        }
      }
    })
    shiny::validate(shiny::need(length(hist) > 0, "歷史有效樣本不足，無法完成比較。"))
    raw <- do.call(rbind, hist)
    # 各方案只使用三項驗證結果皆有效的共同季度。
    # 不因某策略少了有效價格，而偷偷更換比較期間。
    common_dates <- unique(as.character(raw$date))
    common_dates <- common_dates[vapply(common_dates, function(day) {
      z <- raw[as.character(raw$date) == day, , drop = FALSE]
      all(names(cases) %in% z$scenario) &&
        all(is.finite(z$top) & is.finite(z$spread) & is.finite(z$ic))
    }, logical(1))]
    shiny::validate(shiny::need(length(common_dates) > 0,
      "各方案沒有共同的完整驗證季度；請確認歷史資料足夠。"))
    raw <- raw[as.character(raw$date) %in% common_dates, , drop = FALSE]
    summarise_one <- function(label) {
      z <- raw[raw$scenario == label, , drop = FALSE]
      safe_mean <- function(x) if (any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_
      data.frame(scenario = label, weight = cases[[label]],
                 n = sum(is.finite(z$top)),
                 top = safe_mean(z$top), spread = safe_mean(z$spread),
                 ic = safe_mean(z$ic), stringsAsFactors = FALSE)
    }
     list(summary = do.call(rbind, lapply(names(cases), summarise_one)),
          from = min(raw$date), to = max(raw$date))
  })

  output$rank_lab_history_status <- shiny::renderText({
    if (c55_run_all_count() == 0L)
      return("尚未執行歷史比較；可先調整滑桿觀察當期排名。")
    h <- rank_lab_history()
    shiny::req(!is.null(h))
    paste0(nrow(h$summary), " 組｜共同評分日 ", h$from, " ～ ", h$to,
           "｜", h$summary$n[1], " 個完整季度")
  })
  output$rank_lab_history_plot <- shiny::renderPlot({
    t <- rank_lab_history()$summary
    metric <- input$rank_lab_metric
    shiny::req(metric %in% c("ic", "top", "spread"))
    weight <- if (is.null(input$rank_lab_mom_weight)) 70 else input$rank_lab_mom_weight
    t$value <- t[[metric]]
    t$selected <- t$weight == weight
    format_y <- switch(metric, ic = scales::label_number(accuracy = .01),
      top = scales::label_percent(), spread = scales::label_number(scale = 100, suffix = " pp"))
    label_y <- switch(metric, ic = "平均 Spearman IC",
      top = "Top 10 後續 63 日平均報酬", spread = "Top 10 − Bottom 10 報酬差")
    point <- t[t$selected, , drop = FALSE]
    ggplot2::ggplot(t, ggplot2::aes(weight, value)) +
      ggplot2::geom_hline(yintercept = 0, colour = "#A7B4BE", linetype = "dotted") +
      ggplot2::geom_line(colour = "#216783", linewidth = 1) +
      ggplot2::geom_point(colour = "#216783", size = 1.6) +
      ggplot2::geom_point(data = point, colour = "#AF5A22", size = 3) +
      ggplot2::scale_x_continuous(breaks = seq(0, 100, by = 20)) +
      ggplot2::scale_y_continuous(labels = format_y) +
      ggplot2::labs(x = "動能權重（%）", y = label_y,
        caption = paste0("橘點為滑桿所選比例 ", weight, "／", 100 - weight)) +
      c40_theme_minimal()
  })
  output$rank_lab_history_table <- shiny::renderTable({
    if (c55_run_all_count() == 0L) return(NULL)
    h <- rank_lab_history()
    shiny::req(!is.null(h))
    t <- h$summary
    p <- function(v) ifelse(is.finite(v), sprintf("%+.2f%%", 100 * v), "—")
    fmt_ic <- function(v) ifelse(is.finite(v), sprintf("%+.3f", v), "—")
    data.frame(
      評分方案 = t$scenario,
      有效季數 = t$n,
      `Top10後續63日平均報酬` = p(t$top),
      `Top10－Bottom10` = research_pp(t$spread),
      `平均Spearman IC` = fmt_ic(t$ic),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  # ---- 上一次再平衡日（最近一個季末）----
  v4_reb <- shiny::reactive({
    m <- v4_pm()
    d <- as.Date(rownames(m))
    key <- paste0(format(d, "%Y"), "Q", ceiling(as.integer(format(d, "%m")) / 3))
    last_idx <- sort(as.integer(tapply(seq_along(d), key, max)))
    i <- if (length(last_idx) >= 2) last_idx[length(last_idx) - 1] else last_idx[1]
    list(idx = i, date = d[i])
  })
  
  # ---- 當期持有（買進持有，不算再平衡）----
  v4_hold <- shiny::reactive({
    v4_buyhold(v4_pm(), v4_w(), v4_reb()$idx)
  })
  
  v4_bench <- shiny::reactive({
    m <- v4_pm()
    i <- v4_reb()$idx
    x <- m[i:nrow(m), "0050"]
    data.frame(date = as.Date(rownames(m)[i:nrow(m)]),
               value = x / x[1])
  })
  
  output$v7_home_date <- shiny::renderText(as.character(latest_date()))
  output$v7_home_date_second <- shiny::renderText(as.character(latest_date()))

# ============================================================
# C48 | 總覽從單一回測每日淨值顯示；日期選單只改顯示。
# 保留 C44 的原版位置、五個績效指標與 C47 全寬日圖。
# ============================================================
v48_history <- shiny::reactive({
  raw <- v5_bt()
  if (is.null(raw) || !is.null(raw$error) ||
      !is.data.frame(raw$daily) || nrow(raw$daily)<3L) return(NULL)
  z <- raw # 僅顯示層擴充；v5_bt() 的季度正式統計一律不加當季暫估。
  live <- raw$ongoing
  if (!is.null(live) && is.data.frame(live$日淨值) && nrow(live$日淨值)>1L) {
    d <- live$日淨值
    d$date <- as.Date(d$date)
    hist <- z$daily
    new_rows <- d[d$date>utils::tail(hist$date,1L),
                  c("date","equity10","equity50"),drop=FALSE]
    if (nrow(new_rows)) {
      hist <- rbind(hist[,c("date","equity10","equity50"),drop=FALSE],new_rows)
      hist$log_return10 <- c(log(hist$equity10[1]),diff(log(hist$equity10)))
      hist$log_return50 <- c(0,diff(log(hist$equity50)))
      z$daily <- hist
    }
  }
  z
})
# C54: separate official completed quarter count and provisional live tracking.
output$c49_bt_status <- shiny::renderText({
  z <- v5_bt()
  if (is.null(z)) return("未完成｜請查看總覽原因")
  if (is.null(z$quarters) || !nrow(z$quarters)) return("尚無完成季度")
  live <- z$ongoing
  if (!is.null(live) && is.data.frame(live$日淨值))
    return(paste0("已完成 ", nrow(z$quarters), " 季｜當季追蹤至 ", live$截至日期))
  paste0("已完成 ", nrow(z$quarters), " 季（最新當季尚無完整追蹤價格）")
})
output$c49_home_curve_view <- shiny::renderUI({
  z <- v48_history()
  if (is.null(z)) {
    return(div(class = "c49-history-empty", role = "status",
      tags$strong("歷史績效尚未產生"),
      p("網站已嘗試建立歷史季度策略；資料或選股條件未通過檢查。"),
      div(class="c49-history-reason", textOutput("c49_full_failure", inline = TRUE)),
      p(class="c49-history-help", "請核對上方原因與資料來源；修正後可按頁首『重新執行季度回測』。不會拿現在十檔股票的回溯試算取代歷史策略。")
    ))
  }
  div(class = "c44-chart-frame c44-curve-frame",
      plotOutput("v7_home_curve", height = "420px"))
})
output$c49_full_failure <- shiny::renderText({
  v48_error()
})
# C51: Build validated, user-facing quarter labels directly from the FINAL backtest.
# Use holding quarter (entry date), not merely calendar quarter of the scoring date.
c51_quarters <- shiny::reactive({
  z <- v48_history()
  if (is.null(z) || !is.data.frame(z$quarters) || !nrow(z$quarters)) return(NULL)
  q <- z$quarters
  q$成交日 <- as.Date(q$成交日)
  q$出場日 <- as.Date(q$出場日)
  q$評分日 <- as.Date(q$評分日)
  if (anyNA(q$成交日) || anyNA(q$出場日) ||
      any(q$出場日 <= q$成交日) || anyDuplicated(q$成交日)) {
    stop("C51 季度回測日期異常，不能建立季度選單。")
  }
  q <- q[order(q$成交日), , drop=FALSE]
  q$c51_key <- format(q$成交日, "%Y-%m-%d")
  mm <- as.integer(format(q$成交日, "%m"))
  q$c51_label <- paste0(format(q$成交日, "%Y"), " Q", (mm-1L)%/%3L+1L,
    "｜",format(q$成交日, "%Y-%m-%d"), " ～ ",format(q$出場日, "%Y-%m-%d"),"｜已完成")
  q$c54_status <- "completed"
  live <- z$ongoing
  if (!is.null(live) && is.data.frame(live$日淨值) &&
      nrow(live$日淨值)>1L && is.finite(live$暫估0010) &&
      as.Date(live$截至日期)>as.Date(live$成交日)) {
    lr <- q[nrow(q),,drop=FALSE]
    lr$評分日 <- as.Date(live$評分日)
    lr$成交日 <- as.Date(live$成交日)
    lr$出場日 <- as.Date(live$截至日期)
    lr$淨報酬 <- as.numeric(live$暫估0010)
    lr$基準0050 <- as.numeric(live$暫估0050)
    lr$檔數 <- as.integer(live$檔數)
    lr$c51_key <- paste0("live:",format(lr$成交日,"%Y-%m-%d"))
    lm <- as.integer(format(lr$成交日,"%m"))
    lr$c51_label <- paste0(format(lr$成交日,"%Y")," Q",(lm-1L)%/%3L+1L,
      "｜",format(lr$成交日,"%Y-%m-%d")," ～ ",format(lr$出場日,"%Y-%m-%d"),
      "｜進行中・暫估")
    lr$c54_status <- "ongoing"
    # 此列只供季度選單與圖表；正式統計仍取 z$quarters，故不會灌入勝率。
    q <- rbind(q,lr)
  }
  q
})

shiny::observeEvent(c51_quarters(), {
  q <- c51_quarters()
  if (is.null(q) || !nrow(q)) return()
  opts <- stats::setNames(q$c51_key, q$c51_label)
  old_stats <- shiny::isolate(input$c53_stats_quarter)
  old_curve <- shiny::isolate(input$c51_curve_scope)
  old_daily <- shiny::isolate(input$c51_daily_quarter)
  latest <- utils::tail(q$c51_key,1)
  opts_extended <- c("全部已完成季度（長期累積）"="all",
                     "最近 4 個完整季度"="recent4",
                     "最近 8 個完整季度"="recent8", opts)
  valid_scope <- c("all", "recent4", "recent8", q$c51_key)
  # 選單互不影響：更新季別清單時，保留使用者的選擇；首次開站三者皆為最新完整季。
  shiny::updateSelectInput(session, "c53_stats_quarter", choices=opts_extended,
    selected=if(length(old_stats)==1L && !is.na(old_stats) && old_stats %in% valid_scope) old_stats else latest)
  shiny::updateSelectInput(session, "c51_curve_scope", choices=opts_extended,
    selected=if(length(old_curve)==1L && !is.na(old_curve) && old_curve %in% valid_scope) old_curve else latest)
  shiny::updateSelectInput(session, "c51_daily_quarter", choices=opts,
    selected=if(length(old_daily)==1L && !is.na(old_daily) && old_daily %in% q$c51_key) old_daily else latest)
}, ignoreInit=FALSE)

# C53: pure display selection; do NOT call the backtest/scoring functions here.
c53_scope_quarters <- function(q, key) {
  if(is.null(q) || !nrow(q)) return(NULL)
  if(length(key)!=1L || is.na(key) || key=="waiting")key <- utils::tail(q$c51_key,1)
  completed <- q[q$c54_status=="completed",,drop=FALSE]
  if(key=="all") return(completed)
  if(key=="recent4") return(utils::tail(completed,4L))
  if(key=="recent8") return(utils::tail(completed,8L))
  picked <- q[q$c51_key==key,,drop=FALSE]
  if(!nrow(picked)) return(utils::tail(q,1L))
  picked
}
c53_stats_quarters <- shiny::reactive({
  c53_scope_quarters(c51_quarters(), input$c53_stats_quarter)
})
c51_curve_quarters <- shiny::reactive({
  c53_scope_quarters(c51_quarters(), input$c51_curve_scope)
})

c51_daily_selected <- shiny::reactive({
  q <- c51_quarters()
  if(is.null(q)||!nrow(q))return(NULL)
  key <- input$c51_daily_quarter
  if(length(key)!=1L || is.na(key) || key=="waiting")return(utils::tail(q,1L))
  picked <- q[q$c51_key==key,,drop=FALSE]
  if(!nrow(picked))return(utils::tail(q,1L))
  picked
})

c51_curve_window <- shiny::reactive({
  q <- c51_curve_quarters()
  if(is.null(q)||!nrow(q))return(NULL)
  as.Date(c(q$成交日[1], utils::tail(q$出場日,1)))
})
c53_stats_window <- shiny::reactive({
  q <- c53_stats_quarters()
  if(is.null(q)||!nrow(q))return(NULL)
  as.Date(c(q$成交日[1], utils::tail(q$出場日,1)))
})

v48_error <- shiny::reactive({
  z <- v5_bt()
  if (is.null(z)) {
    msg <- v5_bt_error()
    return(if (is.null(msg)) "可用歷史季度資料不足，尚未建立淨值。" else msg)
  }
  if (!is.null(z$error)) return(as.character(z$error))
  if (is.null(z$daily)) return("完整季度數不足或缺少歷史價格；不會改用當期持股資料代替。")
  NULL
})
# 一份歷史淨值，一份日期視窗：選不同起點不會觸發重新選股。
v48_slice <- function(range) {
  z <- v48_history()
  if (is.null(z)) return(NULL)
  d <- z$daily
  if (is.null(range)||length(range)!=2L) return(NULL)
  take <- d$date >= as.Date(range[1]) & d$date <= as.Date(range[2])
  d <- d[take,,drop=FALSE]
  if (nrow(d)<3L) return(NULL)
  # 完整歷史區間含首日建倉成本；中途選日期只做視覺重新基準化。
  include_start <- identical(as.Date(d$date[1]),as.Date(z$daily$date[1]))
  base10 <- if (include_start) 1 else d$equity10[1]
  base50 <- if (include_start) 1 else d$equity50[1]
  data.frame(date=d$date,
             p10=d$equity10/base10,
             etf=d$equity50/base50,
             fixed10=d$equity10,fixed50=d$equity50)
}
v9_curve_pair <- shiny::reactive({v48_slice(c51_curve_window())})
v9_daily_pair <- shiny::reactive({
  q <- c51_daily_selected()
  if(is.null(q))return(NULL)
  v48_slice(c(q$成交日[1],q$出場日[1]))
})
# The headline KPI cards follow ONLY the headline quarter selector.
v7_home_pair <- shiny::reactive({v48_slice(c53_stats_window())})
output$v7_home_period <- shiny::renderText({
  z <- v7_home_pair()
  if (is.null(z)) return(paste0("歷史績效暫不可用｜",v48_error()))
  q <- c53_stats_quarters()
  tag <- if(!is.null(q) && any(q$c54_status=="ongoing")) "｜進行中・暫估" else "｜已完成"
  paste0(min(z$date)," ～ ",max(z$date),"（",nrow(z)," 個交易日）",tag)
})
output$v7_home_period_second <- shiny::renderText({
  z <- v7_home_pair()
  if (is.null(z)) return("尚無完整的歷史策略淨值")
  paste0(min(z$date)," ～ ",max(z$date))
})
# 日淨值才計每日回撤／波動度；起點為所選期間的同一共同有效日。
v48_metrics <- function(value) {
  empty <- c(ret=NA_real_,ann=NA_real_,mdd=NA_real_,vol=NA_real_,sharpe=NA_real_)
  if(length(value)<3L||any(!is.finite(value)|value<=0))return(empty)
  v <- value # v48_slice 已經統一顯示基準；不可再次除掉首季建倉成本
  lr <- diff(log(v))
  if(abs(v[1]-1)>1e-10) lr <- c(log(v[1]),lr)
  n <- length(lr)
  ret <- tail(v,1)-1
  path <- c(1,v)
  mdd <- min(path/cummax(path)-1)
  ann <- if(n>=20)exp(mean(lr)*252)-1 else NA_real_
  vol <- if(n>=20)stats::sd(lr)*sqrt(252) else NA_real_
  sharpe <- if(is.finite(vol)&&vol>0)mean(lr)*252/vol else NA_real_
  c(ret=ret,ann=ann,mdd=mdd,vol=vol,sharpe=sharpe)
}
v7_home_stats <- shiny::reactive({
  z<-v7_home_pair()
  if(is.null(z))return(list(p10=v48_metrics(numeric()),etf=v48_metrics(numeric())))
  list(p10=v48_metrics(z$p10),etf=v48_metrics(z$etf))
})

  # v35 數字：僅報酬類以正向柔綠、負向柔紅；波動、回撤、Sharpe 等維持中性色。
  v8_color_value <- function(x, label, use_color = TRUE) {
    cls <- if (!use_color || !is.finite(x)) "v8-flat" else
      if (x > 0) "v8-up" else if (x < 0) "v8-down" else "v8-flat"
    shiny::span(class=cls, label)
  }
  for (k in c("ret", "ann", "mdd", "vol", "sharpe")) {
    local({
      key <- k
      format_metric <- function(v, difference=FALSE) {
        if (length(v) != 1 || !is.finite(v)) return("—")
        if (key == "sharpe") return(sprintf("%+.2f", v))
        if (difference) return(sprintf("%+.2f pp", v * 100))
        sprintf("%+.2f%%", v * 100)
      }
      output[[paste0("v7_10_", key)]] <- shiny::renderUI({
        v <- v7_home_stats()$p10[[key]]
        v8_color_value(v, format_metric(v), key %in% c("ret", "ann"))
      })
      output[[paste0("v7_50_", key)]] <- shiny::renderUI({
        v <- v7_home_stats()$etf[[key]]
        v8_color_value(v, format_metric(v), key %in% c("ret", "ann"))
      })
      output[[paste0("v7_diff_", key)]] <- shiny::renderUI({
        x <- v7_home_stats()
        v <- x$p10[[key]] - x$etf[[key]]
        v8_color_value(v, format_metric(v, difference=TRUE), key %in% c("ret", "ann"))
      })
    })
  }


# C48: 兩張圖全部沿用歷史策略同一份日淨值；不存在第二套當期權重回溯。
output$v9_curve_actual_range <- shiny::renderText({
  z <- v9_curve_pair(); q <- c51_curve_quarters()
  if(is.null(z)||is.null(q))return(paste0("歷史績效尚未就緒：",v48_error()))
  if(nrow(q)==1L) {
    suffix <- if(identical(q$c54_status[1],"ongoing"))
      "｜當季尚未結算，暫估不計入正式勝率與報表" else
      "｜已完成季度，不重新選股"
    paste0("選定 ",q$c51_label[1],"｜",nrow(z)," 個共同交易日",suffix)
  } else {
    paste0("已完成 ",nrow(q)," 季｜",q$成交日[1]," ～ ",utils::tail(q$出場日,1),
           "｜",nrow(z)," 個共同交易日")
  }
})
output$v9_daily_actual_range <- shiny::renderText({
  q <- c51_daily_selected(); z <- v9_daily_pair()
  if(is.null(z)||is.null(q))return(paste0("歷史日報酬尚未就緒：",v48_error()))
  paste0("選定 ",q$c51_label[1],"｜評分日 ",q$評分日[1],
    if(identical(q$c54_status[1],"ongoing"))
      "｜當季暫估至最新有效收盤日；不含尚未發生的出場費用，不列入正式季度統計" else
      "｜已完成季度；交接日報酬不重複計入")
})
output$v7_home_curve <- shiny::bindCache(shiny::renderPlot({
  z <- v9_curve_pair()
  shiny::validate(shiny::need(!is.null(z)&&nrow(z)>2,
    paste0("歷史季度回測尚未通過檢查：",v48_error())))
  d<-rbind(data.frame(date=z$date,pct=(z$p10-1)*100,label="0010"),
           data.frame(date=z$date,pct=(z$etf-1)*100,label="0050"))
  ggplot2::ggplot(d,ggplot2::aes(x=date,y=pct,colour=label))+
    ggplot2::geom_hline(yintercept=0,linetype="dashed",colour="gray65")+
    ggplot2::geom_line(linewidth=1.2,linetype="solid")+
    ggplot2::scale_colour_manual(values=c("0010"="#226AA1","0050"="#B97825"))+
    ggplot2::scale_y_continuous(labels=function(x)sprintf("%+.1f%%",x))+
    ggplot2::labs(x=NULL,y="所選季度累積報酬",colour=NULL,
                  caption="同一條逐季換股淨值：季度選擇只改顯示期間，不重算歷史持股與權重")+
    c40_theme_minimal(base_size=13)+
    ggplot2::theme(legend.position="bottom",panel.grid.minor=ggplot2::element_blank())
}),
    analysis_version(), input$c51_curve_scope, "v7_home_curve", cache = "app")
v8_daily <- shiny::reactive({
  q <- c51_daily_selected(); z <- v48_history()
  if(is.null(q)||is.null(z))return(NULL)
  h <- z$daily
  h$date <- as.Date(h$date)
  entry <- as.Date(q$成交日[1]); exit <- as.Date(q$出場日[1])
  # Quarter boundary is POST-rebalance equity. For all but the first quarter,
  # log returns belong to (entry, exit], not [entry, exit] (avoid double count).
  # The first quarter includes the opening-day buy cost in its very first log return.
  first_quarter <- identical(entry,as.Date(h$date[1]))
  chosen <- h$date > entry & h$date <= exit
  if(first_quarter)chosen <- (h$date >= entry & h$date <= exit)
  d <- h[chosen,,drop=FALSE]
  if(!nrow(d))return(NULL)
  if(any(!is.finite(d$log_return10)|!is.finite(d$log_return50)))
    stop("C51 選定季度的日報酬存在缺值，請檢查回測資料。")
  # Sum of quarter log returns must reproduce exactly the corresponding quarter return.
  q10 <- expm1(sum(d$log_return10))
  q50 <- expm1(sum(d$log_return50))
  if(abs(q10-q$淨報酬[1])>1e-7 || abs(q50-q$基準0050[1])>1e-7)
    stop(paste0("C54 ",q$c51_label[1]," 季度報酬與每日淨值不一致；請核對資料及成本。"))
  data.frame(date=d$date,p10=100*d$log_return10,etf=100*d$log_return50)
})
v8_daily_limits <- shiny::reactive({
  z <- v8_daily()
  if(is.null(z)) return(c(-1,1))
  vmax <- max(abs(c(z$p10,z$etf)),na.rm=TRUE)
  if (!is.finite(vmax)||vmax<=0)vmax<-1
  c(-vmax*1.12,vmax*1.12)
})
v8_daily_plot <- function(z,col,title) {
  d <- data.frame(date=z$date,pct=z[[col]])
  ggplot2::ggplot(d,ggplot2::aes(x=date,y=pct))+
    ggplot2::geom_hline(yintercept=0,colour="gray65")+
    ggplot2::geom_col(ggplot2::aes(fill=pct>=0),width=.85,show.legend=FALSE)+
    ggplot2::scale_fill_manual(values=c("TRUE"="#C04F58","FALSE"="#278066"))+
    ggplot2::scale_y_continuous(limits=v8_daily_limits(),
                                labels=function(x)paste0(round(x,1),"%"))+
    ggplot2::labs(x=NULL,y="日對數報酬率（%）")+
    c40_theme_minimal(base_size=11)+
    ggplot2::theme(panel.grid.minor=ggplot2::element_blank())
}
output$v8_p10_daily_log <- shiny::bindCache(shiny::renderPlot({
  z<-v8_daily();shiny::validate(shiny::need(!is.null(z)&&nrow(z)>0,
       paste0("歷史日報酬未就緒：",v48_error())))
  v8_daily_plot(z,"p10","0010")
}),
    analysis_version(), input$c51_daily_quarter, "v8_p10_daily_log", cache = "app")
output$v8_0050_daily_log <- shiny::bindCache(shiny::renderPlot({
  z<-v8_daily();shiny::validate(shiny::need(!is.null(z)&&nrow(z)>0,
       paste0("歷史日報酬未就緒：",v48_error())))
  v8_daily_plot(z,"etf","0050")
}),
    analysis_version(), input$c51_daily_quarter, "v8_0050_daily_log", cache = "app")

  output$v8_market_log_return <- shiny::renderUI({
    d <- selected_market_date()
    z <- data() %>% dplyr::filter(symbol=="0050", date<=d, is.finite(log_return)) %>%
      dplyr::arrange(dplyr::desc(date)) %>% dplyr::slice_head(n=1)
    shiny::req(nrow(z)>0)
    v <- z$log_return[1]
    v8_color_value(v,sprintf("%+.2f%%",100*v))
  })
  output$v8_market_ytd <- shiny::renderUI({
    d <- selected_market_date()
    z <- data() %>% dplyr::filter(symbol=="0050", date<=d,
       format(date,"%Y")==format(d,"%Y"), is.finite(adjusted)) %>% dplyr::arrange(date)
    shiny::req(nrow(z)>=2)
    v <- tail(z$adjusted,1)/head(z$adjusted,1)-1
    v8_color_value(v,sprintf("%+.2f%%",100*v))
  })

  output$v7_home_result <- shiny::renderText({
    a <- v7_home_stats()
    extra <- (a$p10[["ret"]] - a$etf[["ret"]]) * 100
    risk <- (a$p10[["vol"]] - a$etf[["vol"]]) * 100
    direction <- if (!is.finite(extra)) "尚無法比較" else if (extra > 0) "高於" else if (extra < 0) "低於" else "與其相同"
    volatility <- if (!is.finite(risk)) "本期資料不足，暫不比較年化波動。" else
      sprintf("年化波動相差 %+.2f 個百分點。", risk)
    if (!is.finite(extra)) return(paste0("歷史績效暫時無法比較：",v48_error()))
    paste0("在目前選擇的績效基期下，0010 扣成本累積報酬", direction,
           " 0050（差額 ", sprintf("%+.2f", extra), " 個百分點）。", volatility,
           "風險指標以同一段每日淨值估計；回測不代表未來績效。")
  })

  v4_hold_ret <- shiny::reactive({
    h <- v4_hold()
    shiny::req(!is.null(h))
    h$value[nrow(h)] - 1
  })
  
  v4_bench_ret <- shiny::reactive({
    b <- v4_bench()
    shiny::req(!is.null(b))
    b$value[nrow(b)] - 1
  })
  
  output$v4_k_ret <- shiny::renderText({
    v <- v4_hold_ret()
    ifelse(is.finite(v), sprintf("%+.2f%%", v * 100), "—")
  })
  
  output$v4_k_bench <- shiny::renderText({
    v <- v4_bench_ret()
    ifelse(is.finite(v), sprintf("%+.2f%%", v * 100), "—")
  })
  
  output$v4_k_excess <- shiny::renderText({
    v <- v4_hold_ret() - v4_bench_ret()
    ifelse(is.finite(v), sprintf("%+.2f%%", v * 100), "—")
  })
  
  output$v4_k_mdd <- shiny::renderText({
    h <- v4_hold()
    shiny::req(!is.null(h))
    s <- v4_dd_series(h$value, h$date)
    st <- v4_dd_stats(s)
    if (is.null(st)) "—" else sprintf("%.2f%%", st$max_dd * 100)
  })
  
  # ---- 名單 ----
  output$v4_home_table <- shiny::renderTable({
    s <- v4_sel()
    w <- v4_w()
    data.frame(
      名次 = seq_len(nrow(s)),
      股票 = paste0(s$name, "（", s$symbol, "）"),
      產業 = s$industry,
      動能分 = sprintf("%.1f", s$mom_score),
      風險分 = sprintf("%.1f", s$risk_score),
      `0010 分` = sprintf("%.1f", s$p10_smooth),
      權重 = sprintf("%.1f%%", as.numeric(w[s$symbol]) * 100),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  # ---- 回撤圖 ----
  output$v4_home_dd <- shiny::renderPlot({
    h <- v4_hold()
    b <- v4_bench()
    shiny::req(!is.null(h), !is.null(b))
    
    sh <- v4_dd_series(h$value, h$date)
    sb <- v4_dd_series(b$value, b$date)
    
    df <- rbind(
      data.frame(date = sh$date, dd = sh$dd, series = "0010"),
      data.frame(date = sb$date, dd = sb$dd, series = "0050")
    )
    
    ggplot2::ggplot(df, ggplot2::aes(x = date, y = dd, colour = series)) +
      ggplot2::geom_line(linewidth = 0.9) +
      ggplot2::scale_y_continuous(labels = function(z) paste0(round(z * 100), "%")) +
      ggplot2::labs(title = "本期回撤（自上次再平衡起）", x = NULL, y = "回撤", colour = NULL) +
      c40_theme_minimal() +
      ggplot2::theme(legend.position = "bottom",
                     plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })
  
  output$v4_home_dd_text <- shiny::renderText({
    h <- v4_hold()
    shiny::req(!is.null(h))
    st <- v4_dd_stats(v4_dd_series(h$value, h$date))
    if (is.null(st)) return("資料不足")
    paste0(
      "最大回撤 ", sprintf("%.2f%%", st$max_dd * 100),
      "（", as.character(st$trough_date), "）",
      "；水下時間 ", sprintf("%.0f%%", st$underwater_pct * 100),
      "；最長連續水下 ", st$longest_underwater, " 個交易日。"
    )
  })
  
  # ---- 權重與金額 ----
  output$v4_home_weight <- shiny::renderTable({
    s <- v4_sel()
    w <- v4_w()
    amt <- as.numeric(w[s$symbol]) * v4_cap_amount
    fee <- pmax(20, amt * 0.001425)
    
    data.frame(
      股票 = paste0(s$name, "（", s$symbol, "）"),
      權重 = sprintf("%.1f%%", as.numeric(w[s$symbol]) * 100),
      金額 = formatC(round(amt), format = "d", big.mark = ","),
      買進手續費 = formatC(round(fee), format = "d", big.mark = ","),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$v4_home_note <- shiny::renderText({
    d <- as.Date(rownames(v4_pm()))
    last <- max(d, na.rm = TRUE)
    y <- as.integer(format(last, "%Y")); mo <- as.integer(format(last, "%m"))
    q <- (mo - 1) %/% 3 + 1
    if (q == 4) { y <- y + 1; mo <- 1 } else { mo <- q * 3 + 1 }
    nd <- as.Date(sprintf("%04d-%02d-01", y, mo))
    while (as.integer(format(nd, "%u")) > 5) nd <- nd + 1
    
    paste0("評分日：", as.character(v4_reb()$date),
           "｜下次再平衡：", as.character(nd),
           "｜投入金額試算：", formatC(v4_cap_amount, format = "d", big.mark = ","), " 元")
  })
  
  # ---- 50 檔完整表 ----
  output$v4_all_table <- shiny::renderTable({
    t <- v4_tbl()
    shiny::req(!is.null(t))
    data.frame(
      排名 = seq_len(nrow(t)),
      股票 = paste0(t$name, "（", t$symbol, "）"),
      產業 = t$industry,
      動能 = sprintf("%.1f", t$mom_score),
      風險 = sprintf("%.1f", t$risk_score),
      `0010` = sprintf("%.1f", t$p10_smooth),
      波動 = sprintf("%.1f%%", t$vol * 100),
      回撤 = sprintf("%.1f%%", t$mdd * 100),
      CVaR = sprintf("%.2f%%", t$cvar * 100),
      篩選 = t$reason,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  
  # ==========================================================
  # 1. 自動讀取資料
  # ==========================================================
  #
  # 每 60 秒檢查一次 stock_data.rds。
  # 如果 update_data.R 更新了 RDS，
  # Dashboard 會重新讀取資料。
  #
  # 不需要重新啟動網站。
  # ==========================================================
  
  data <- reactive(stock_snapshot()$data)

  trading_dates <- reactive({
    sort(
      unique(
        data()$date
      )
    )
  })
  
  latest_date <- reactive({
    max(
      data()$date,
      na.rm = TRUE
    )
  })
  
  earliest_date <- reactive({
    min(
      data()$date,
      na.rm = TRUE
    )
  })
  
  
  # ==========================================================
  # 1-1. 融合版研究指標與綜合評分
  # ==========================================================
  
  research_metrics <- reactive({
    
    x <- data() %>%
      filter(
        symbol %in% dashboard_symbols,
        is.finite(log_return),
        is.finite(adjusted)
      ) %>%
      arrange(symbol, date)
    
    req(nrow(x) > 0)
    
    # --------------------------------------------------------
    # 共同比較日期：所有股票都使用同一段市場交易日期
    # --------------------------------------------------------
    common_dates <- trading_dates()
    common_end_date <- tail(common_dates, 1)
    
    base_start_index <- max(
      1,
      length(common_dates) - SCORING_BASE_DAYS + 1
    )
    
    base_common_start <- common_dates[base_start_index]
    
    # --------------------------------------------------------
    # 主要風險 / 夏普 / 年化報酬：統一使用最近 1 年
    # --------------------------------------------------------
    base <- x %>%
      filter(
        date >= base_common_start,
        date <= common_end_date
      ) %>%
      group_by(symbol) %>%
      summarise(
        n_obs = n(),
        base_start_date = base_common_start,
        base_end_date = common_end_date,
        annual_return = ifelse(
          n_obs >= floor(SCORING_BASE_DAYS * 0.75),
          exp(mean(log_return, na.rm = TRUE) * TRADING_DAYS_PER_YEAR) - 1,
          NA_real_
        ),
        annual_volatility = ifelse(
          n_obs >= floor(SCORING_BASE_DAYS * 0.75),
          sd(log_return, na.rm = TRUE) * sqrt(TRADING_DAYS_PER_YEAR),
          NA_real_
        ),
        max_drawdown = ifelse(
          n_obs >= floor(SCORING_BASE_DAYS * 0.75),
          min(drawdown_value(adjusted), na.rm = TRUE),
          NA_real_
        ),
        cvar_95 = ifelse(
          n_obs >= floor(SCORING_BASE_DAYS * 0.75),
          cvar_value(log_return, 0.95),
          NA_real_
        ),
        mean_daily_log = ifelse(
          n_obs >= floor(SCORING_BASE_DAYS * 0.75),
          mean(log_return, na.rm = TRUE),
          NA_real_
        ),
        .groups = "drop"
      ) %>%
      mutate(
        sharpe = ifelse(
          is.finite(annual_volatility) & annual_volatility > 0,
          mean_daily_log * TRADING_DAYS_PER_YEAR / annual_volatility,
          NA_real_
        )
      )
    
    # --------------------------------------------------------
    # 多時間尺度：1週 / 1月 / 3月 / 6月 / 1年 / 3年
    # --------------------------------------------------------
    period_days <- ANALYSIS_WINDOWS
    period_weights <- RETURN_PERIOD_WEIGHTS
    
    period_list <- lapply(
      names(period_days),
      function(period_name) {
        
        n_day <- period_days[[period_name]]
        
        period_start_index <- max(
          1,
          length(common_dates) - n_day + 1
        )
        
        common_period_start <- common_dates[period_start_index]
        
        target_days <- min(
          n_day,
          length(common_dates)
        )
        
        x %>%
          filter(
            date >= common_period_start,
            date <= common_end_date
          ) %>%
          group_by(symbol) %>%
          summarise(
            period = period_name,
            n = n(),
            start_date = common_period_start,
            end_date = common_end_date,
            period_log_return = ifelse(
              n >= max(3, floor(target_days * 0.75)),
              sum(log_return, na.rm = TRUE),
              NA_real_
            ),
            annualized_log_mean = ifelse(
              n >= max(3, floor(target_days * 0.75)),
              mean(log_return, na.rm = TRUE) * TRADING_DAYS_PER_YEAR,
              NA_real_
            ),
            # 1 週太短，不把它硬塞進風險穩定性。
            annualized_volatility = ifelse(
              n_day >= 21 &&
                n >= max(15, floor(target_days * 0.75)),
              sd(log_return, na.rm = TRUE) * sqrt(TRADING_DAYS_PER_YEAR),
              NA_real_
            ),
            .groups = "drop"
          )
      }
    )
    
    period_long <- bind_rows(period_list) %>%
      group_by(period) %>%
      mutate(return_percentile = cross_section_score(period_log_return, TRUE)) %>%
      ungroup()
    
    # --------------------------------------------------------
    # 穩定性：排名、報酬、風險
    # --------------------------------------------------------
    stability_raw <- period_long %>%
      group_by(symbol) %>%
      summarise(
        rank_variation = ifelse(
          sum(is.finite(return_percentile)) >= 3,
          sd(return_percentile, na.rm = TRUE),
          NA_real_
        ),
        return_variation = ifelse(
          sum(is.finite(annualized_log_mean)) >= 3,
          sd(annualized_log_mean, na.rm = TRUE),
          NA_real_
        ),
        risk_variation = ifelse(
          sum(is.finite(annualized_volatility)) >= 2,
          sd(annualized_volatility, na.rm = TRUE),
          NA_real_
        ),
        valid_periods = sum(is.finite(period_log_return)),
        .groups = "drop"
      ) %>%
      mutate(
        rank_stability_score = cross_section_score(rank_variation, FALSE),
        return_stability_score = cross_section_score(return_variation, FALSE),
        risk_stability_score = cross_section_score(risk_variation, FALSE),
        stability_score =
          0.30 * rank_stability_score +
          0.40 * return_stability_score +
          0.30 * risk_stability_score
      )
    
    # --------------------------------------------------------
    # 多期間報酬分數
    # --------------------------------------------------------
    period_scored <- period_long %>%
      mutate(weight = period_weights[period])
    
    multi_return <- period_scored %>%
      group_by(symbol) %>%
      summarise(
        multi_period_return_score = ifelse(
          sum(is.finite(return_percentile)) >= 3,
          weighted.mean(return_percentile, weight, na.rm = TRUE),
          NA_real_
        ),
        .groups = "drop"
      )
    
    momentum_6m <- period_long %>%
      filter(period == "6個月") %>%
      transmute(
        symbol,
        momentum_6m_score = return_percentile
      )
    
    period_wide <- period_long %>%
      select(symbol, period, period_log_return, return_percentile) %>%
      pivot_wider(
        names_from = period,
        values_from = c(period_log_return, return_percentile),
        names_sep = "_"
      )
    
    # --------------------------------------------------------
    # 四大面向分數
    # --------------------------------------------------------
    score <- base %>%
      mutate(
        annual_return_score = cross_section_score(annual_return, TRUE),
        volatility_score = cross_section_score(annual_volatility, FALSE),
        drawdown_score = cross_section_score(max_drawdown, TRUE),
        cvar_score = cross_section_score(cvar_95, TRUE),
        sharpe_score = cross_section_score(sharpe, TRUE)
      ) %>%
      left_join(stability_raw, by = "symbol") %>%
      left_join(multi_return, by = "symbol") %>%
      left_join(momentum_6m, by = "symbol") %>%
      left_join(period_wide, by = "symbol") %>%
      mutate(
        return_score = 0.70 * multi_period_return_score + 0.30 * annual_return_score,
        risk_score = 0.35 * volatility_score + 0.35 * drawdown_score + 0.30 * cvar_score,
        growth_score =
          GROWTH_WEIGHTS[["ret"]] * return_score +
          GROWTH_WEIGHTS[["sharpe"]] * sharpe_score,
        # 舊綜合分數保留，只作歷史比較，不再作網站主排名。
        composite_score =
          LEGACY_COMPOSITE_WEIGHTS[["stability"]] * stability_score +
          LEGACY_COMPOSITE_WEIGHTS[["ret"]] * return_score +
          LEGACY_COMPOSITE_WEIGHTS[["risk"]] * risk_score +
          LEGACY_COMPOSITE_WEIGHTS[["sharpe"]] * sharpe_score
      )
    
    # --------------------------------------------------------
    # 0050 比較基準
    # --------------------------------------------------------
    benchmark_score <- score %>%
      filter(symbol == "0050") %>%
      slice_head(n = 1)
    
    if (nrow(benchmark_score) == 1) {
      score <- score %>%
        mutate(
          score_diff_0050 = growth_score - benchmark_score$growth_score,
          relative_0050 = case_when(
            score_diff_0050 >= 3 ~ "成長分數高於 0050",
            score_diff_0050 <= -3 ~ "成長分數低於 0050",
            TRUE ~ "成長分數接近 0050"
          )
        )
    } else {
      score <- score %>%
        mutate(
          score_diff_0050 = NA_real_,
          relative_0050 = "無法比較"
        )
    }
    
    # --------------------------------------------------------
    # 白話標籤
    # --------------------------------------------------------
    component <- score %>% filter(symbol %in% stock_info$symbol)
    q_return_80 <- quantile(component$annual_return, 0.80, na.rm = TRUE)
    q_stability_80 <- quantile(component$stability_score, 0.80, na.rm = TRUE)
    q_vol_80 <- quantile(component$annual_volatility, 0.80, na.rm = TRUE)
    q_dd_20 <- quantile(component$max_drawdown, 0.20, na.rm = TRUE)
    q_cvar_20 <- quantile(component$cvar_95, 0.20, na.rm = TRUE)
    
    b_ann_return <- if (nrow(benchmark_score) == 1) benchmark_score$annual_return else NA_real_
    b_stability <- if (nrow(benchmark_score) == 1) benchmark_score$stability_score else NA_real_
    b_vol <- if (nrow(benchmark_score) == 1) benchmark_score$annual_volatility else NA_real_
    b_dd <- if (nrow(benchmark_score) == 1) benchmark_score$max_drawdown else NA_real_
    b_cvar <- if (nrow(benchmark_score) == 1) benchmark_score$cvar_95 else NA_real_
    
    score$labels <- vapply(
      seq_len(nrow(score)),
      function(i) {
        
        row <- score[i, ]
        lab <- character(0)
        
        if (is.finite(row$annual_return) &&
            row$annual_return >= q_return_80 &&
            (!is.finite(b_ann_return) || row$annual_return > b_ann_return)) {
          lab <- c(lab, "高報酬")
        }
        
        if (is.finite(row$stability_score) &&
            row$stability_score >= q_stability_80 &&
            (!is.finite(b_stability) || row$stability_score > b_stability)) {
          lab <- c(lab, "跨期表現一致")
        }
        
        if (is.finite(row$annual_volatility) &&
            row$annual_volatility >= q_vol_80 &&
            (!is.finite(b_vol) || row$annual_volatility > b_vol)) {
          lab <- c(lab, "高波動")
        }
        
        if (is.finite(row$max_drawdown) &&
            row$max_drawdown <= q_dd_20 &&
            (!is.finite(b_dd) || row$max_drawdown < b_dd)) {
          lab <- c(lab, "深度回撤")
        }
        
        if (is.finite(row$cvar_95) &&
            row$cvar_95 <= q_cvar_20 &&
            (!is.finite(b_cvar) || row$cvar_95 < b_cvar)) {
          lab <- c(lab, "尾端風險偏高")
        }
        
        if (
          "return_percentile_1週" %in% names(row) &&
          "return_percentile_1年" %in% names(row) &&
          is.finite(row$return_percentile_1週) &&
          is.finite(row$return_percentile_1年) &&
          row$return_percentile_1週 + 30 < row$return_percentile_1年
        ) {
          lab <- c(lab, "近期轉弱")
        }
        
        if (length(lab) == 0) "一般" else paste(lab, collapse = "｜")
      },
      character(1)
    )
    
    score %>%
      mutate(
        name = get_stock_name(symbol),
        industry = get_stock_industry(symbol)
      )
  })
  
  
  # 排名頁明確列出每個時間尺度真正使用的日期。
  research_period_table <- reactive({
    
    dates <- trading_dates()
    req(length(dates) > 0)
    
    bind_rows(
      lapply(
        names(ANALYSIS_WINDOWS),
        function(period_name) {
          
          n_day <- ANALYSIS_WINDOWS[[period_name]]
          
          start_index <- max(
            1,
            length(dates) - n_day + 1
          )
          
          start_date <- dates[start_index]
          end_date <- tail(dates, 1)
          
          counts <- data() %>%
            filter(
              date >= start_date,
              date <= end_date,
              symbol %in% dashboard_symbols,
              is.finite(log_return)
            ) %>%
            count(
              symbol,
              name = "n_obs"
            )
          
          component_counts <- counts %>%
            filter(
              symbol %in% stock_info$symbol
            )
          
          benchmark_n <- counts$n_obs[
            counts$symbol == "0050"
          ]
          
          data.frame(
            時間尺度 = period_name,
            目標交易日 = n_day,
            實際起始日 = format(
              start_date,
              "%Y-%m-%d"
            ),
            實際結束日 = format(
              end_date,
              "%Y-%m-%d"
            ),
            `0050有效觀測` = ifelse(
              length(benchmark_n) == 1,
              benchmark_n,
              NA_integer_
            ),
            `成分股最少有效觀測` = ifelse(
              nrow(component_counts) > 0,
              min(
                component_counts$n_obs,
                na.rm = TRUE
              ),
              NA_integer_
            ),
            用途 = ifelse(
              period_name == "1週",
              "近期報酬與相對排名",
              ifelse(
                period_name %in% c(
                  "1個月",
                  "3個月"
                ),
                "短中期報酬、排名與穩定性",
                "中長期報酬、風險與穩定性"
              )
            ),
            stringsAsFactors = FALSE,
            check.names = FALSE
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # 1-2. 主成分與分群
  # ==========================================================
  
  pca_cluster_result <- reactive({
    
    window_days <- as.integer(input$pca_window)
    req(is.finite(window_days))
    
    m <- compute_pca_features(
      data(),
      window_days
    )
    
    req(nrow(m) >= 6)
    
    feature_names <- c(
      "annual_return",
      "annual_volatility",
      "max_drawdown",
      "cvar_95",
      "sharpe",
      "return_stability_score",
      "rank_stability_score",
      "risk_stability_score"
    )
    
    ok <- complete.cases(m[, feature_names, drop = FALSE])
    m2 <- m[ok, , drop = FALSE]
    
    req(nrow(m2) >= 6)
    
    pca <- prcomp(
      m2[, feature_names, drop = FALSE],
      center = TRUE,
      scale. = TRUE
    )
    
    # 分群使用能保留大部分資訊的前幾個主成分，最多取 4 個。
    variance_ratio <- (pca$sdev ^ 2) / sum(pca$sdev ^ 2)
    pc_count <- which(cumsum(variance_ratio) >= 0.80)[1]
    if (!is.finite(pc_count)) pc_count <- min(3, ncol(pca$x))
    pc_count <- max(2, min(pc_count, 4, ncol(pca$x)))
    
    cluster_x <- pca$x[, seq_len(pc_count), drop = FALSE]
    
    max_k <- min(6, nrow(m2) - 1)
    k_candidates <- 2:max_k
    
    quality <- lapply(
      k_candidates,
      function(k) {
        
        set.seed(50 + k)
        
        km <- kmeans(
          cluster_x,
          centers = k,
          nstart = 30
        )
        
        data.frame(
          k = k,
          total_withinss = km$tot.withinss,
          silhouette = average_silhouette(cluster_x, km$cluster),
          stringsAsFactors = FALSE
        )
      }
    ) %>%
      bind_rows()
    
    best_k <- quality$k[which.max(quality$silhouette)]
    
    set.seed(50)
    
    km <- kmeans(
      cluster_x,
      centers = best_k,
      nstart = 50
    )
    
    m2$cluster <- km$cluster
    m2$PC1 <- pca$x[, 1]
    m2$PC2 <- if (ncol(pca$x) >= 2) pca$x[, 2] else 0
    
    m2 <- m2 %>%
      mutate(
        overall_stability =
          rowMeans(
            cbind(
              return_stability_score,
              rank_stability_score,
              risk_stability_score
            ),
            na.rm = TRUE
          )
      )
    
    ret_mid <- median(m2$annual_return, na.rm = TRUE)
    vol_mid <- median(m2$annual_volatility, na.rm = TRUE)
    stab_mid <- median(m2$overall_stability, na.rm = TRUE)
    sharpe_mid <- median(m2$sharpe, na.rm = TRUE)
    
    group_character <- m2 %>%
      group_by(cluster) %>%
      summarise(
        股票數 = n(),
        avg_return = mean(annual_return, na.rm = TRUE),
        avg_volatility = mean(annual_volatility, na.rm = TRUE),
        avg_drawdown = mean(max_drawdown, na.rm = TRUE),
        avg_cvar = mean(cvar_95, na.rm = TRUE),
        avg_sharpe = mean(sharpe, na.rm = TRUE),
        avg_stability = mean(overall_stability, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        type = case_when(
          avg_stability >= stab_mid &
            avg_volatility <= vol_mid &
            avg_return >= ret_mid ~ "穩健成長型",
          
          avg_stability >= stab_mid &
            avg_volatility <= vol_mid ~ "低波動穩定型",
          
          avg_return >= ret_mid &
            avg_volatility > vol_mid ~ "高報酬高風險型",
          
          avg_return < ret_mid &
            avg_volatility > vol_mid ~ "高波動承壓型",
          
          avg_sharpe >= sharpe_mid ~ "均衡效率型",
          
          TRUE ~ "均衡型"
        ),
        cluster_label = paste0(
          "第",
          cluster,
          "群｜",
          type
        )
      )
    
    m2 <- m2 %>%
      left_join(
        group_character %>%
          select(
            cluster,
            cluster_label
          ),
        by = "cluster"
      )
    
    list(
      data = m2,
      pca = pca,
      quality = quality,
      best_k = best_k,
      group_character = group_character,
      window_days = window_days,
      pc_count = pc_count
    )
  })
  
  
  # ==========================================================
  # 2. 共用日期工具
  # ==========================================================
  
  selected_market_date <- reactive({
    req(input$market_observation_date)
    requested <- as.Date(input$market_observation_date)
    benchmark <- stock_benchmark()
    available <- benchmark$date[is.finite(benchmark$adjusted) & benchmark$adjusted > 0]
    # Market snapshots are point-in-time: a holiday/weekend maps backward only.
    c55_date_on_or_before(available,requested)
  })
  
  selected_monitor_date <- reactive({
    
    req(
      input$monitor_date
    )
    
    nearest_date(
      trading_dates(),
      input$monitor_date
    )
  })
  
  
  output$header_latest_date <- renderText({
    format(latest_date(), "%Y-%m-%d")
  })
  
  # ==========================================================
  # 3. 市場總覽
  # ==========================================================
  
  output$global_latest_date <- renderText({
    format(
      latest_date(),
      "%Y-%m-%d"
    )
  })
  
  output$global_earliest_date <- renderText({
    format(
      earliest_date(),
      "%Y-%m-%d"
    )
  })
  
  output$global_stock_count <- renderText({
    n_distinct(
      data()$symbol
    )
  })
  
  output$global_observation_count <- renderText({
    fmt_num(
      nrow(data())
    )
  })
  
  output$global_file_modified <- renderText({
    
    info <- file.info(
      DATA_FILE
    )
    
    if (
      nrow(info) == 0 ||
      is.na(info$mtime)
    ) {
      
      return("無法取得")
      
    }
    
    format(
      info$mtime,
      "%Y-%m-%d %H:%M:%S"
    )
  })
  
  
  # ----------------------------------------------------------
  # 市場觀察日期自動同步
  # ----------------------------------------------------------
  
  observe({
    
    req(
      latest_date()
    )
    
    updateDateInput(
      session,
      "market_observation_date",
      value = latest_date(),
      min = earliest_date(),
      max = latest_date()
    )
    
  })
  
  
  observe({
    
    req(
      latest_date()
    )
    
    updateDateInput(
      session,
      "monitor_date",
      value = latest_date(),
      min = earliest_date(),
      max = latest_date()
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 0050 最新價格
  # ----------------------------------------------------------
  
  output$market_0050_price <- renderText({
    
    d <- selected_market_date()
    
    x <- data() %>%
      filter(
        symbol == "0050",
        date <= d,
        is.finite(adjusted)
      ) %>%
      arrange(
        desc(date)
      ) %>%
      slice_head(
        n = 1
      )
    
    req(
      nrow(x) > 0
    )
    
    fmt_price(
      x$adjusted[1]
    )
  })
  
  
  # ----------------------------------------------------------
  # 0050 最近一日普通報酬
  # ----------------------------------------------------------
  
  output$market_0050_daily_return <- renderText({
    
    d <- selected_market_date()
    
    x <- data() %>%
      filter(
        symbol == "0050",
        date <= d,
        is.finite(log_return)
      ) %>%
      arrange(
        desc(date)
      ) %>%
      slice_head(
        n = 1
      )
    
    req(
      nrow(x) > 0
    )
    
    fmt_pct(
      x$log_return[1]
    )
  })
  
  
  # ----------------------------------------------------------
  # 0050 YTD
  # ----------------------------------------------------------
  
  output$market_ytd_return <- renderText({
    
    d <- selected_market_date()
    
    year_now <-
      format(
        d,
        "%Y"
      )
    
    x <- data() %>%
      filter(
        symbol == "0050",
        date <= d,
        format(date, "%Y") == year_now,
        is.finite(adjusted)
      ) %>%
      arrange(date)
    
    req(
      nrow(x) >= 2
    )
    
    ytd <-
      tail(x$adjusted, 1) /
      head(x$adjusted, 1) - 1
    
    fmt_pct(
      ytd
    )
  })
  
  
  # ----------------------------------------------------------
  # 50 檔成分股漲跌家數
  # ----------------------------------------------------------
  
  output$market_breadth <- renderText({
    
    d <- selected_market_date()
    
    x <- data() %>%
      filter(
        symbol %in% stock_info$symbol,
        date <= d,
        is.finite(daily_return)
      ) %>%
      group_by(symbol) %>%
      arrange(
        desc(date)
      ) %>%
      slice_head(n = 1) %>%
      ungroup()
    
    up <- sum(
      x$daily_return > 0,
      na.rm = TRUE
    )
    
    down <- sum(
      x$daily_return < 0,
      na.rm = TRUE
    )
    
    flat <- sum(
      x$daily_return == 0,
      na.rm = TRUE
    )
    
    paste0(
      up,
      " ↑ / ",
      down,
      " ↓ / ",
      flat,
      " –"
    )
  })
  
  
  # ----------------------------------------------------------
  # 0050 歷史價格
  # ----------------------------------------------------------
  
  output$market_0050_price_chart <- renderPlot({
    
    req(
      input$market_chart_date_range
    )
    
    x <- stock_benchmark() %>%
      filter(
        symbol == "0050",
        date >= as.Date(
          input$market_chart_date_range[1]
        ),
        date <= as.Date(
          input$market_chart_date_range[2]
        ),
        is.finite(adjusted)
      ) %>%
      arrange(date)
    
    req(
      nrow(x) > 1
    )
    
    # ----------------------------------------------------------
    # 未勾選：
    # 整條線維持黑色
    # ----------------------------------------------------------
    
    if (
      !isTRUE(
        input$market_price_color_by_change
      )
    ) {
      
      return(
        
        ggplot(
          x,
          aes(
            x = date,
            y = adjusted
          )
        ) +
          
          geom_line(
            color = stock_colors["0050"],
            linewidth = 1.0
          ) +
          
          labs(
            title = "0050 調整後收盤價",
            x = "日期",
            y = "調整後價格"
          ) +
          
          c40_theme_minimal() +
          
          theme(
            plot.title =
              element_text(
                hjust = 0.5,
                face = "bold"
              ),
            
            axis.text.x =
              element_text(
                angle = 45,
                hjust = 1
              )
          )
        
      )
    }
    
    
    # ----------------------------------------------------------
    # 勾選：
    # 依當日漲跌把線段染色
    #
    # 紅 = 上漲
    # 綠 = 下跌
    # 灰 = 持平
    # ----------------------------------------------------------
    
    x <- x %>%
      mutate(
        next_date = lead(date),
        next_price = lead(adjusted),
        
        direction = case_when(
          lead(adjusted) > adjusted ~ "上漲",
          lead(adjusted) < adjusted ~ "下跌",
          TRUE ~ "持平"
        )
      ) %>%
      filter(
        is.finite(next_price)
      )
    
    
    ggplot() +
      
      geom_segment(
        data = x,
        aes(
          x = date,
          y = adjusted,
          xend = next_date,
          yend = next_price,
          color = direction
        ),
        linewidth = 0.85
      ) +
      
      scale_color_manual(
        values = c(
          "上漲" = UP_COLOR,
          "下跌" = DOWN_COLOR,
          "持平" = NEUTRAL_COLOR
        )
      ) +
      
      labs(
        title = "0050 調整後收盤價",
        x = "日期",
        y = "調整後價格",
        color = NULL
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          ),
        
        legend.position =
          "bottom",
        
        axis.text.x =
          element_text(
            angle = 45,
            hjust = 1
          )
      )
    
  })
  
  
  # ----------------------------------------------------------
  # 0050 近一年每日對數報酬
  # ----------------------------------------------------------
  
  output$market_0050_daily_return_timeseries <- renderPlot({
    
    d <- selected_market_date()
    
    dates <- trading_dates()
    
    end_index <- max(
      which(
        dates <= d
      )
    )
    
    start_index <- max(
      1,
      end_index - 251
    )
    
    x <- stock_benchmark() %>%
      filter(
        symbol == "0050",
        date >= dates[start_index],
        date <= d,
        is.finite(log_return)
      ) %>%
      arrange(date)
    
    req(
      nrow(x) > 1
    )
    
    # --------------------------------------------------------
    # 不啟用著色：黑色
    # --------------------------------------------------------
    
    if (
      !isTRUE(
        input$market_return_color_by_change
      )
    ) {
      
      return(
        
        ggplot(
          x,
          aes(
            x = date,
            y = log_return
          )
        ) +
          
          geom_hline(
            yintercept = 0,
            linetype = "dashed"
          ) +
          
          geom_line(
            color = stock_colors["0050"],
            linewidth = 0.8
          ) +
          
          labs(
            title = "0050 近一年每日對數報酬率",
            x = "日期",
            y = "日對數報酬率"
          ) +
          
          scale_y_continuous(
            labels = function(z) {
              paste0(
                round(
                  z * 100,
                  2
                ),
                "%"
              )
            }
          ) +
          
          c40_theme_minimal() +
          
          theme(
            plot.title =
              element_text(
                hjust = 0.5,
                face = "bold"
              )
          )
        
      )
    }
    
    # --------------------------------------------------------
    # 啟用著色
    # --------------------------------------------------------
    
    x <- x %>%
      mutate(
        next_date =
          lead(date),
        
        next_return =
          lead(log_return),
        
        direction =
          case_when(
            next_return > log_return ~ "上升",
            next_return < log_return ~ "下降",
            TRUE ~ "持平"
          )
      ) %>%
      filter(
        is.finite(next_return)
      )
    
    ggplot(
      x
    ) +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed"
      ) +
      
      geom_segment(
        aes(
          x = date,
          y = log_return,
          xend = next_date,
          yend = next_return,
          color = direction
        ),
        linewidth = 0.8
      ) +
      
      scale_color_manual(
        values = c(
          "上升" = UP_COLOR,
          "下降" = DOWN_COLOR,
          "持平" = NEUTRAL_COLOR
        )
      ) +
      
      labs(
        title = "0050 近一年每日對數報酬率",
        x = "日期",
        y = "日對數報酬率",
        color = NULL
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              2
            ),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          ),
        
        legend.position =
          "bottom"
      )
    
  })
  
  # ----------------------------------------------------------
  # 近 30 個交易日排名
  # ----------------------------------------------------------
  
  output$market_30d_return_ranking <- shiny::bindCache(renderPlot({
    
    d <- selected_market_date()
    
    stocks <- stock_by_symbol()
    symbols <- intersect(names(stocks), stock_info$symbol)
    returns <- vapply(stocks[symbols], function(stock) {
      r <- tail(stock$log_return[stock$date <= d & is.finite(stock$log_return)], 30L)
      if (length(r) >= 20L) sum(r) else NA_real_
    }, numeric(1))
    x <- data.frame(symbol = symbols, return_30d = unname(returns))
    x <- x[is.finite(x$return_30d), , drop = FALSE]

    req(
      nrow(x) > 0
    )
    
    x <- x %>%
      arrange(return_30d) %>%
      mutate(
        label = paste0(
          symbol,
          " ",
          get_stock_name(symbol)
        )
      )
    
    x <- x %>%
      mutate(
        direction = case_when(
          return_30d > 0 ~ "上漲",
          return_30d < 0 ~ "下跌",
          TRUE ~ "持平"
        )
      )
    
    ggplot(
      x,
      aes(
        x = return_30d,
        y = reorder(label, return_30d),
        fill = direction
      )
    ) +
      
      geom_col(
        width = 0.7
      ) +
      
      scale_fill_manual(
        values = c(
          "上漲" = UP_COLOR,
          "下跌" = DOWN_COLOR,
          "持平" = NEUTRAL_COLOR
        )
      )  +
      geom_vline(
        xintercept = 0,
        linetype = "dashed"
      ) +
      labs(
        title = "50 檔成分股近 30 個交易日\n累積對數報酬",
        x = "累積對數報酬",
        y = NULL
      ) +
      scale_x_continuous(
        labels = function(z) {
          paste0(
            round(z * 100, 1),
            "%"
          )
        }
      ) +
      c40_theme_minimal() +
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold",
          size = 12
        ),
        axis.text.y = element_text(size = 9),
        plot.margin = ggplot2::margin(12, 16, 12, 12)
      )
    
  }),
    analysis_version(), selected_market_date(), "market_30d_return_ranking", cache = "app")
  
  
  # ----------------------------------------------------------
  # 最新行情表
  # ----------------------------------------------------------
  
  latest_market_table <- reactive({
    
    d <- selected_market_date()
    
    symbols <- c(
      "0050",
      stock_info$symbol
    )
    
    result <- lapply(
      symbols,
      function(s) {
        
        x <- data() %>%
          filter(
            symbol == s,
            date <= d
          ) %>%
          arrange(
            desc(date)
          ) %>%
          slice_head(n = 1)
        
        if (nrow(x) == 0) {
          return(NULL)
        }
        
        data.frame(
          股票代號 = s,
          股票名稱 = get_stock_name(s),
          日期 = x$date[1],
          調整後價格 = x$adjusted[1],
          日對數報酬率 = x$log_return[1],
          成交量 = x$volume[1],
          stringsAsFactors = FALSE
        )
      }
    )
    
    bind_rows(result)
    
  })
  
  
  output$realtime_monitor_table <- renderTable({
    
    latest_market_table() %>%
      mutate(
        日期 = format(
          日期,
          "%Y-%m-%d"
        ),
        調整後價格 = fmt_price(
          調整後價格
        ),
        日對數報酬率 = fmt_pct(
          日對數報酬率
        ),
        成交量 = fmt_num(
          成交量
        )
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  
  # ==========================================================
  # 4. 51 檔行情監控
  # ==========================================================
  
  monitor_data <- reactive({
    
    d <- selected_monitor_date()
    
    symbols <- c(
      "0050",
      stock_info$symbol
    )
    
    result <- lapply(
      symbols,
      function(s) {
        
        x <- data() %>%
          filter(
            symbol == s,
            date <= d
          ) %>%
          arrange(
            desc(date)
          ) %>%
          slice_head(
            n = 1
          )
        
        if (
          nrow(x) == 0
        ) {
          return(NULL)
        }
        
        data.frame(
          股票代號 = s,
          股票名稱 = get_stock_name(s),
          日期 = x$date[1],
          收盤價 = x$close[1],
          調整後價格 = x$adjusted[1],
          日對數報酬率 = x$log_return[1],
          成交量 = x$volume[1],
          stringsAsFactors = FALSE
        )
        
      }
    )
    
    bind_rows(
      result
    )
    
  })
  
  
  output$monitor_table <- renderTable({
    
    monitor_data() %>%
      mutate(
        日期 = format(
          日期,
          "%Y-%m-%d"
        ),
        收盤價 = fmt_price(
          收盤價
        ),
        調整後價格 = fmt_price(
          調整後價格
        ),
        日對數報酬率 = fmt_pct(
          日對數報酬率
        ),
        成交量 = fmt_num(
          成交量
        )
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ==========================================================
  # 5. 個股分析
  # ==========================================================
  
  analysis_range <- reactive({
    
    req(
      input$date_range
    )
    
    as.Date(
      input$date_range
    )
    
  })
  
  
  analysis_symbols <- reactive({
    
    s <- input$selected_stock
    
    if (
      is.null(s) ||
      length(s) == 0
    ) {
      return("0050")
    }
    
    head(
      unique(s),
      MAX_SELECTED_STOCKS
    )
    
  })
  
  
  analysis_data <- reactive({
    
    r <- analysis_range()
    
    data() %>%
      filter(
        symbol %in% analysis_symbols(),
        date >= r[1],
        date <= r[2]
      )
    
  })
  
  
  output$analysis_period_text <- renderText({
    
    r <- analysis_range()
    
    paste0(
      "目前分析期間：",
      format(r[1], "%Y-%m-%d"),
      " 至 ",
      format(r[2], "%Y-%m-%d")
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 快速期間
  # ----------------------------------------------------------
  
  update_analysis_range <- function(
    start_date,
    end_date
  ) {
    
    start_date <- nearest_date(
      trading_dates(),
      start_date
    )
    
    end_date <- nearest_date(
      trading_dates(),
      end_date
    )
    
    if (
      start_date > end_date
    ) {
      tmp <- start_date
      start_date <- end_date
      end_date <- tmp
    }
    
    updateDateRangeInput(
      session,
      "date_range",
      start = start_date,
      end = end_date
    )
  }
  
  
  observeEvent(
    input$period_research,
    {
      update_analysis_range(
        RESEARCH_START_DATE,
        min(
          RESEARCH_END_DATE,
          latest_date()
        )
      )
    }
  )
  
  
  observeEvent(
    input$period_all,
    {
      update_analysis_range(
        earliest_date(),
        latest_date()
      )
    }
  )
  
  
  
  observeEvent(
    input$period_1w,
    {
      dates <- trading_dates()
      n <- length(dates)
      
      if (n >= 5) {
        update_analysis_range(
          dates[n - 4],
          dates[n]
        )
      }
    }
  )
  
  observeEvent(
    input$period_1m,
    {
      dates <- trading_dates()
      n <- length(dates)
      
      if (n >= 21) {
        update_analysis_range(
          dates[n - 20],
          dates[n]
        )
      }
    }
  )
  
  
  observeEvent(
    input$period_1q,
    {
      dates <- trading_dates()
      n <- length(dates)
      
      if (n >= 63) {
        update_analysis_range(
          dates[n - 62],
          dates[n]
        )
      }
    }
  )
  
  
  observeEvent(
    input$period_6m,
    {
      dates <- trading_dates()
      n <- length(dates)
      
      if (n >= 126) {
        update_analysis_range(
          dates[n - 125],
          dates[n]
        )
      }
    }
  )
  
  
  observeEvent(
    input$period_1y,
    {
      dates <- trading_dates()
      n <- length(dates)
      
      if (n >= 252) {
        update_analysis_range(
          dates[n - 251],
          dates[n]
        )
      }
    }
  )
  
  
  
  observeEvent(
    input$period_3y,
    {
      dates <- trading_dates()
      n <- length(dates)
      
      if (n >= 756) {
        update_analysis_range(
          dates[n - 755],
          dates[n]
        )
      } else if (n >= 2) {
        update_analysis_range(
          dates[1],
          dates[n]
        )
      }
    }
  )
  
  observeEvent(
    input$period_ytd,
    {
      d <- latest_date()
      
      y <- format(
        d,
        "%Y"
      )
      
      y_dates <- trading_dates()[
        format(
          trading_dates(),
          "%Y"
        ) == y &
          trading_dates() <= d
      ]
      
      if (length(y_dates) >= 2) {
        
        update_analysis_range(
          min(y_dates),
          max(y_dates)
        )
      }
    }
  )
  
  
  # ----------------------------------------------------------
  # 個股資料期間
  # ----------------------------------------------------------
  
  output$selected_stock_ranges <- renderTable({
    
    result <- lapply(
      analysis_symbols(),
      function(s) {
        
        x <- data() %>%
          filter(
            symbol == s,
            is.finite(adjusted)
          )
        
        if (nrow(x) == 0) {
          return(NULL)
        }
        
        data.frame(
          股票代號 = s,
          股票名稱 = get_stock_name(s),
          最早日期 = format(
            min(x$date),
            "%Y-%m-%d"
          ),
          最新日期 = format(
            max(x$date),
            "%Y-%m-%d"
          ),
          有效觀測數 = nrow(x),
          stringsAsFactors = FALSE
        )
      }
    )
    
    bind_rows(result)
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 資料期間警告
  # ----------------------------------------------------------
  
  output$stock_warning <- renderUI({
    
    r <- analysis_range()
    
    selected <- analysis_symbols()
    
    warnings <- lapply(
      selected,
      function(s) {
        
        x <- data() %>%
          filter(
            symbol == s,
            is.finite(adjusted)
          )
        
        if (nrow(x) == 0) {
          return(
            div(
              class = "warning-note",
              paste0(
                get_stock_label(s),
                " 沒有有效價格資料。"
              )
            )
          )
        }
        
        actual_start <- min(x$date)
        actual_end <- max(x$date)
        
        if (
          actual_start > r[1] ||
          actual_end < r[2]
        ) {
          
          div(
            class = "warning-note",
            paste0(
              get_stock_label(s),
              " 的實際資料範圍為 ",
              format(actual_start, "%Y-%m-%d"),
              " 至 ",
              format(actual_end, "%Y-%m-%d"),
              "，與目前分析期間不完全重疊。"
            )
          )
          
        } else {
          
          NULL
        }
      }
    )
    
    do.call(
      tagList,
      warnings
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 個股調整後收盤價
  # 所選股票全部合併在同一張圖
  # ----------------------------------------------------------
  
  market_chart_options <- function(width) {
    compact <- isTRUE(width < 480)
    list(compact = compact,
         dates = if (compact) scale_x_date(breaks = scales::breaks_pretty(n = 3),
                                          date_labels = "%m/%d/%y",
                                          guide = guide_axis(check.overlap = TRUE)),
         legend = if (compact) guides(color = guide_legend(ncol = 1)))
  }

  market_price_chart <- function(compact_width, dataset = analysis_data(),
                                 symbols = analysis_symbols()) {
    layout <- market_chart_options(compact_width)
    
    req(
      length(symbols) >= 1
    )
    
    x <- dataset %>%
      filter(
        symbol %in% symbols,
        is.finite(adjusted)
      ) %>%
      arrange(
        date
      )
    
    req(
      nrow(x) > 0
    )
    
    # --------------------------------------------------------
    # 建立目前選擇股票的代表色
    # --------------------------------------------------------
    
    plot_colors <- v6_order_colors(symbols)
    
    # --------------------------------------------------------
    # 建立股票名稱
    # --------------------------------------------------------
    
    plot_labels <- get_stock_label(
      symbols
    )
    
    names(plot_labels) <- symbols
    
    # --------------------------------------------------------
    # 繪圖
    # --------------------------------------------------------
    
    ggplot(
      x,
      aes(
        x = date,
        y = adjusted,
        color = symbol,
        group = symbol
      )
    ) +
      
      geom_line(
        linewidth = 0.9,
        na.rm = TRUE
      ) +
      
      scale_color_manual(
        values = plot_colors,
        breaks = symbols,
        labels = plot_labels,
        drop = FALSE
      ) +
      
      labs(
        title = "個股調整後收盤價",
        x = "日期",
        y = "調整後價格",
        color = NULL
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          ),
        
        legend.position =
          "bottom",
        
        legend.text =
          element_text(
            size = 10
          ),
        
        axis.text.x =
          element_text(
            angle = if (layout$compact) 0 else 45,
            hjust = if (layout$compact) 0.5 else 1
          )
      ) + layout$dates + layout$legend
  }
  output$price_plot <- renderPlot({
    market_price_chart(session$clientData$output_price_plot_width)
  }, execOnResize = TRUE)
  
  
  # ----------------------------------------------------------
  # 累積報酬（補回舊版 UI 原本缺少的 Server 輸出）
  # ----------------------------------------------------------
  
  market_chart_display <- function(id, title) {
    default_range <- as.Date(c(data_max_date - 365, min(RESEARCH_END_DATE, data_max_date)))
    default_selection <- identical(analysis_symbols(), "0050") &&
      identical(as.numeric(analysis_range()), as.numeric(default_range))
    figures <- if (default_selection) precomputed()[[analysis_key("market_figures", NULL)]]
    formats <- figures[[id]]
    if (is.null(formats)) {
      return(div(class = "market-plot-frame", plotOutput(id, height = "500px")))
    }
    uri <- function(bytes) paste0("data:image/png;base64,", jsonlite::base64_enc(bytes))
    div(class = "market-plot-frame",
        tags$picture(
          tags$source(media = "(max-width: 767px)", srcset = uri(formats$mobile)),
          tags$img(src = uri(formats$desktop), alt = title)))
  }

  output$market_price_display <- renderUI({
    market_chart_display("price_plot", "0050 調整後收盤價走勢")
  })

  output$cumulative_return_display <- renderUI({
    market_chart_display("cumulative_return_plot", "0050 期間累積報酬走勢")
  })
  
  market_return_chart <- function(compact_width, dataset = analysis_data(),
                                  symbols = analysis_symbols()) {
    layout <- market_chart_options(compact_width)
    x <- dataset %>%
      filter(symbol %in% symbols, is.finite(log_return)) %>%
      group_by(symbol) %>%
      arrange(date, .by_group = TRUE) %>%
      mutate(cumulative_return = exp(cumsum(log_return)) - 1) %>%
      ungroup()
    req(nrow(x) > 0)
    ggplot(x, aes(x=date, y=cumulative_return, color=symbol, group=symbol)) +
      geom_hline(yintercept=0, linetype="dashed", color="#94a3b8") +
      geom_line(linewidth=1.0) +
      scale_color_manual(
        values=v6_order_colors(symbols),
        breaks=symbols,
        labels=setNames(get_stock_label(symbols), symbols),
        drop=FALSE
      ) +
      scale_y_continuous(labels=function(z) paste0(round(z*100,1), "%")) +
      labs(title="期間累積報酬", x="日期", y="累積報酬率", color=NULL) +
      c40_theme_minimal() +
      theme(plot.title=element_text(hjust=0.5, face="bold"), legend.position="bottom") +
      layout$dates + layout$legend
  }
  output$cumulative_return_plot <- renderPlot({
    market_return_chart(session$clientData$output_cumulative_return_plot_width)
  }, execOnResize = TRUE)
  
  # ----------------------------------------------------------
  # 日對數報酬描述統計
  # ----------------------------------------------------------
  
  output$return_summary <- renderTable({
    
    x <- analysis_data() %>%
      filter(
        is.finite(log_return)
      ) %>%
      group_by(symbol) %>%
      summarise(
        有效交易日 = n(),
        平均數 = mean(
          log_return,
          na.rm = TRUE
        ),
        標準差 = sd(
          log_return,
          na.rm = TRUE
        ),
        最大值 = max(
          log_return,
          na.rm = TRUE
        ),
        最小值 = min(
          log_return,
          na.rm = TRUE
        ),
        .groups = "drop"
      )
    
    req(
      nrow(x) > 0
    )
    
    x %>%
      mutate(
        股票代號 = symbol,
        股票名稱 = vapply(
          symbol,
          get_stock_name,
          character(1)
        ),
        平均數 = fmt_pct(平均數, 3),
        標準差 = fmt_pct(
          標準差,
          3,
          show_sign = FALSE
        ),
        最大值 = fmt_pct(最大值, 3),
        最小值 = fmt_pct(最小值, 3)
      ) %>%
      select(
        股票代號,
        股票名稱,
        有效交易日,
        平均數,
        標準差,
        最大值,
        最小值
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 日對數報酬分布
  # ----------------------------------------------------------
  
  output$return_distribution_ui <- renderUI({
    
    symbols <- analysis_symbols()
    
    req(
      length(symbols) > 0
    )
    
    lapply(
      
      seq(
        1,
        length(symbols),
        by = 3
      ),
      
      function(i) {
        
        ids <-
          symbols[
            i:min(
              i + 2,
              length(symbols)
            )
          ]
        
        fluidRow(
          
          lapply(
            
            ids,
            
            function(symbol) {
              
              local({
                
                s <- symbol
                
                plot_id <-
                  paste0(
                    "return_distribution_plot_",
                    s
                  )
                
                output[[plot_id]] <- renderPlot({
                  
                  x <- analysis_data() %>%
                    filter(
                      symbol == s,
                      is.finite(log_return)
                    )
                  
                  req(
                    nrow(x) > 10
                  )
                  
                  base_col <-
                    stock_colors[s]
                  
                  light_col <-
                    adjustcolor(
                      base_col,
                      alpha.f = 0.50
                    )
                  
                  hist_col <-
                    adjustcolor(
                      base_col,
                      alpha.f = 0.35
                    )
                  
                  mu <-
                    mean(
                      x$log_return,
                      na.rm = TRUE
                    )
                  
                  sig <-
                    sd(
                      x$log_return,
                      na.rm = TRUE
                    )
                  
                  p <- ggplot(
                    
                    x,
                    
                    aes(
                      x = log_return
                    )
                    
                  ) +
                    
                    geom_histogram(
                      
                      aes(
                        y =
                          after_stat(
                            density
                          )
                      ),
                      
                      bins = 40,
                      
                      fill =
                        light_col,
                      
                      color =
                        hist_col,
                      
                      linewidth = 0.3
                      
                    ) +
                    
                    labs(
                      
                      title =
                        get_stock_label(s),
                      
                      x =
                        "日對數報酬率",
                      
                      y =
                        "密度"
                      
                    ) +
                    
                    scale_x_continuous(
                      
                      labels =
                        function(z) {
                          
                          paste0(
                            round(
                              z * 100,
                              1
                            ),
                            "%"
                          )
                          
                        }
                      
                    ) +
                    
                    c40_theme_minimal() +
                    
                    theme(
                      
                      plot.title =
                        element_text(
                          hjust = 0.5,
                          face = "bold"
                        )
                      
                    )
                  
                  if (
                    is.finite(sig) &&
                    sig > 0
                  ) {
                    
                    p <- p +
                      
                      stat_function(
                        
                        fun = dnorm,
                        
                        args = list(
                          mean = mu,
                          sd = sig
                        ),
                        
                        color =
                          base_col,
                        
                        linewidth =
                          1.2
                        
                      )
                    
                  }
                  
                  p
                  
                })
                
                column(
                  
                  width = 4,
                  
                  plotOutput(
                    plot_id,
                    height = "350px"
                  )
                  
                )
                
              })
              
            }
            
          )
          
        )
        
      }
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 日對數報酬箱型圖
  # 固定 1 × 5 排版
  # 即使只選 1 檔，也保留 5 個固定位置
  # ----------------------------------------------------------
  
  output$return_boxplot_ui <- renderUI({
    
    symbols <- analysis_symbols()
    
    req(
      length(symbols) > 0
    )
    
    div(
      style = "
      display:flex;
      width:100%;
      align-items:flex-start;
    ",
      
      lapply(
        seq_len(5),
        function(i) {
          
          if (i <= length(symbols)) {
            
            local({
              
              s <- symbols[i]
              
              plot_id <- paste0(
                "return_boxplot_",
                s
              )
              
              output[[plot_id]] <- renderPlot({
                
                x <- analysis_data() %>%
                  filter(
                    symbol == s,
                    is.finite(log_return)
                  )
                
                req(
                  nrow(x) > 0
                )
                
                current_color <-
                  stock_colors[s]
                
                ggplot(
                  x,
                  aes(
                    x = "",
                    y = log_return
                  )
                ) +
                  
                  geom_hline(
                    yintercept = 0,
                    linetype = "dashed"
                  ) +
                  
                  geom_boxplot(
                    width = 0.55,
                    fill = current_color,
                    color = current_color,
                    outlier.alpha = 0.35
                  ) +
                  
                  labs(
                    title = get_stock_label(s),
                    x = NULL,
                    y = "日對數報酬率"
                  ) +
                  
                  scale_y_continuous(
                    labels = function(z) {
                      paste0(
                        round(
                          z * 100,
                          2
                        ),
                        "%"
                      )
                    }
                  ) +
                  
                  c40_theme_minimal() +
                  
                  theme(
                    plot.title =
                      element_text(
                        hjust = 0.5,
                        face = "bold",
                        size = 12
                      ),
                    
                    axis.text.x =
                      element_blank(),
                    
                    axis.ticks.x =
                      element_blank(),
                    
                    plot.margin =
                      margin(
                        10,
                        5,
                        10,
                        5
                      )
                  )
                
              })
              
              div(
                style = "
                flex:0 0 20%;
                width:20%;
                padding:0 5px;
              ",
                
                plotOutput(
                  plot_id,
                  height = "400px"
                )
              )
              
            })
            
          } else {
            
            div(
              style = "
              flex:0 0 20%;
              width:20%;
              padding:0 5px;
              height:400px;
            "
            )
            
          }
          
        }
      )
    )
    
  })
  
  # ----------------------------------------------------------
  # 每檔股票獨立日對數報酬時間序列
  # ----------------------------------------------------------
  
  output$log_return_series_ui <- renderUI({
    
    symbols <- analysis_symbols()
    
    lapply(
      
      seq(
        1,
        length(symbols),
        by = 2
      ),
      
      function(i) {
        
        ids <-
          symbols[
            i:min(
              i + 1,
              length(symbols)
            )
          ]
        
        fluidRow(
          
          lapply(
            
            ids,
            
            function(symbol) {
              
              local({
                
                s <- symbol
                
                plot_id <-
                  paste0(
                    "log_return_plot_",
                    s
                  )
                
                output[[plot_id]] <- renderPlot({
                  
                  x <- analysis_data() %>%
                    filter(
                      symbol == s,
                      is.finite(log_return)
                    )
                  
                  req(
                    nrow(x) > 1
                  )
                  
                  ggplot(
                    
                    x,
                    
                    aes(
                      x = date,
                      y = log_return
                    )
                    
                  ) +
                    
                    geom_hline(
                      yintercept = 0,
                      linetype = "dashed"
                    ) +
                    
                    geom_line(
                      color =
                        stock_colors[s],
                      linewidth = 0.7
                    ) +
                    
                    labs(
                      title =
                        get_stock_label(s),
                      x = "日期",
                      y = "日對數報酬率"
                    ) +
                    
                    scale_y_continuous(
                      labels = function(z) {
                        paste0(
                          round(
                            z * 100,
                            2
                          ),
                          "%"
                        )
                      }
                    ) +
                    
                    c40_theme_minimal() +
                    
                    theme(
                      plot.title =
                        element_text(
                          hjust = 0.5,
                          face = "bold"
                        ),
                      axis.text.x =
                        element_text(
                          angle = 45,
                          hjust = 1
                        )
                    )
                  
                })
                
                column(
                  
                  width = 6,
                  
                  plotOutput(
                    plot_id,
                    height = "270px"
                  )
                  
                )
                
              })
              
            }
            
          )
          
        )
        
      }
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 期間績效
  # ----------------------------------------------------------
  
  output$period_performance <- renderTable({
    
    x <- analysis_data() %>%
      filter(
        is.finite(adjusted)
      ) %>%
      group_by(symbol) %>%
      arrange(date, .by_group = TRUE) %>%
      summarise(
        起始日期 = first(date),
        結束日期 = last(date),
        起始價格 = first(adjusted),
        結束價格 = last(adjusted),
        有效交易日 = n(),
        .groups = "drop"
      ) %>%
      mutate(
        累積報酬率 =
          結束價格 /
          起始價格 - 1,
        年化報酬率 =
          mapply(
            annualized_return,
            起始價格,
            結束價格,
            有效交易日
          )
      )
    
    x %>%
      mutate(
        股票代號 = symbol,
        股票名稱 = vapply(
          symbol,
          get_stock_name,
          character(1)
        ),
        起始日期 = format(
          起始日期,
          "%Y-%m-%d"
        ),
        結束日期 = format(
          結束日期,
          "%Y-%m-%d"
        ),
        起始價格 = fmt_price(
          起始價格
        ),
        結束價格 = fmt_price(
          結束價格
        ),
        累積報酬率 = fmt_pct(
          累積報酬率
        ),
        年化報酬率 = fmt_pct(
          年化報酬率
        )
      ) %>%
      select(
        股票代號,
        股票名稱,
        起始日期,
        起始價格,
        結束日期,
        結束價格,
        有效交易日,
        累積報酬率,
        年化報酬率
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 價格摘要
  # ----------------------------------------------------------
  
  output$price_summary <- renderTable({
    
    x <- analysis_data() %>%
      filter(
        is.finite(adjusted)
      ) %>%
      group_by(symbol) %>%
      summarise(
        平均價格 = mean(
          adjusted,
          na.rm = TRUE
        ),
        價格標準差 = sd(
          adjusted,
          na.rm = TRUE
        ),
        期間最低價 = min(
          adjusted,
          na.rm = TRUE
        ),
        期間最高價 = max(
          adjusted,
          na.rm = TRUE
        ),
        .groups = "drop"
      )
    
    x %>%
      mutate(
        股票代號 = symbol,
        股票名稱 = vapply(
          symbol,
          get_stock_name,
          character(1)
        ),
        平均價格 = fmt_price(
          平均價格
        ),
        價格標準差 = fmt_price(
          價格標準差
        ),
        期間最低價 = fmt_price(
          期間最低價
        ),
        期間最高價 = fmt_price(
          期間最高價
        )
      ) %>%
      select(
        股票代號,
        股票名稱,
        平均價格,
        價格標準差,
        期間最低價,
        期間最高價
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 風險摘要
  # ----------------------------------------------------------
  
  risk_data <- reactive({
    
    x <- analysis_data() %>%
      filter(
        is.finite(log_return),
        is.finite(adjusted)
      ) %>%
      group_by(symbol) %>%
      arrange(
        date,
        .by_group = TRUE
      ) %>%
      summarise(
        
        annual_volatility =
          sd(
            log_return,
            na.rm = TRUE
          ) *
          sqrt(
            TRADING_DAYS_PER_YEAR
          ),
        
        max_drawdown =
          min(
            drawdown_value(adjusted),
            na.rm = TRUE
          ),
        
        mean_daily =
          mean(
            log_return,
            na.rm = TRUE
          ),
        
        .groups = "drop"
      ) %>%
      mutate(
        
        sharpe =
          ifelse(
            annual_volatility > 0,
            mean_daily *
              TRADING_DAYS_PER_YEAR /
              annual_volatility,
            NA_real_
          )
        
      )
    
    x
    
  })
  
  
  output$risk_summary <- renderTable({
    
    x <- risk_data()
    
    x %>%
      mutate(
        股票代號 = symbol,
        股票名稱 = vapply(
          symbol,
          get_stock_name,
          character(1)
        ),
        年化波動度 = fmt_pct(
          annual_volatility,
          2,
          FALSE
        ),
        最大回撤 = fmt_pct(
          max_drawdown
        ),
        夏普比率 =
          ifelse(
            is.finite(sharpe),
            sprintf(
              "%.3f",
              sharpe
            ),
            "NA"
          )
      ) %>%
      select(
        股票代號,
        股票名稱,
        年化波動度,
        最大回撤,
        夏普比率
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 回撤圖
  # ----------------------------------------------------------
  
  output$drawdown_charts_ui <- renderUI({
    
    symbols <- analysis_symbols()
    
    lapply(
      
      seq(
        1,
        length(symbols),
        by = 2
      ),
      
      function(i) {
        
        ids <- symbols[
          i:min(
            i + 1,
            length(symbols)
          )
        ]
        
        fluidRow(
          
          lapply(
            
            ids,
            
            function(symbol) {
              
              local({
                
                s <- symbol
                
                plot_id <-
                  paste0(
                    "drawdown_plot_",
                    s
                  )
                
                output[[plot_id]] <- renderPlot({
                  
                  x <- analysis_data() %>%
                    filter(
                      symbol == s,
                      is.finite(adjusted)
                    ) %>%
                    arrange(date)
                  
                  req(
                    nrow(x) > 1
                  )
                  
                  x$drawdown <-
                    drawdown_value(
                      x$adjusted
                    )
                  
                  ggplot(
                    x,
                    aes(
                      x = date,
                      y = drawdown
                    )
                  ) +
                    
                    geom_hline(
                      yintercept = 0,
                      linetype = "dashed"
                    ) +
                    
                    geom_line(
                      color =
                        stock_colors[s],
                      linewidth = 0.9
                    ) +
                    
                    labs(
                      title =
                        get_stock_label(s),
                      x = "日期",
                      y = "回撤"
                    ) +
                    
                    scale_y_continuous(
                      labels = function(z) {
                        paste0(
                          round(
                            z * 100,
                            1
                          ),
                          "%"
                        )
                      }
                    ) +
                    
                    c40_theme_minimal() +
                    
                    theme(
                      plot.title =
                        element_text(
                          hjust = 0.5,
                          face = "bold"
                        ),
                      
                      axis.text.x =
                        element_text(
                          angle = 45,
                          hjust = 1
                        )
                    )
                  
                })
                
                column(
                  6,
                  plotOutput(
                    plot_id,
                    height = "320px"
                  )
                )
                
              })
              
            }
            
          )
          
        )
        
      }
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 報酬與風險圖
  # ----------------------------------------------------------
  
  output$return_risk_chart <- renderPlot({
    
    x <- analysis_data() %>%
      filter(
        is.finite(log_return),
        is.finite(adjusted)
      ) %>%
      group_by(symbol) %>%
      arrange(
        date,
        .by_group = TRUE
      ) %>%
      summarise(
        
        annual_return =
          annualized_return(
            first(adjusted),
            last(adjusted),
            n()
          ),
        
        annual_volatility =
          sd(
            log_return,
            na.rm = TRUE
          ) *
          sqrt(
            TRADING_DAYS_PER_YEAR
          ),
        
        .groups = "drop"
        
      )
    
    req(
      nrow(x) > 0
    )
    
    ggplot(
      
      x,
      
      aes(
        x = annual_volatility,
        y = annual_return,
        color = symbol,
        label = symbol
      )
      
    ) +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed"
      ) +
      
      geom_point(
        size = 3
      ) +
      
      geom_text(
        vjust = -0.8
      ) +
      
      scale_color_manual(
        values = stock_colors,
        guide = "none"
      ) +
      
      labs(
        title = "報酬與風險關係",
        x = "年化波動度",
        y = "年化報酬率"
      ) +
      
      scale_x_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          )
      )
    
  })
  
  
  
  # ----------------------------------------------------------
  # 個股 vs 0050：整體相關係數、Beta、60 日滾動相關性
  # ----------------------------------------------------------
  individual_relation_data <- reactive({
    symbols <- setdiff(analysis_symbols(), "0050")
    if (length(symbols) == 0) return(data.frame())
    r <- analysis_range()
    bench <- data() %>%
      filter(symbol == "0050", date >= r[1], date <= r[2], is.finite(log_return)) %>%
      select(date, benchmark_return = log_return)
    bind_rows(lapply(symbols, function(s) {
      z <- data() %>%
        filter(symbol == s, date >= r[1], date <= r[2], is.finite(log_return)) %>%
        select(date, stock_return = log_return) %>%
        inner_join(bench, by = "date") %>%
        arrange(date)
      if (nrow(z) < 20) return(NULL)
      bvar <- var(z$benchmark_return, na.rm = TRUE)
      beta <- if (is.finite(bvar) && bvar > 0) cov(z$stock_return, z$benchmark_return, use = "complete.obs") / bvar else NA_real_
      data.frame(
        symbol = s,
        name = get_stock_name(s),
        observations = nrow(z),
        correlation = cor(z$stock_return, z$benchmark_return, use = "complete.obs"),
        beta = beta,
        stringsAsFactors = FALSE
      )
    }))
  })
  
  output$individual_correlation_table <- renderTable({
    x <- individual_relation_data()
    if (nrow(x) == 0) {
      return(data.frame(說明 = "請至少再選 1 檔成分股，才能和 0050 比較相關性與 Beta。"))
    }
    x %>% transmute(
      股票 = paste0(name, " (", symbol, ")"),
      有效交易日 = observations,
      與0050相關係數 = sprintf("%.3f", correlation),
      Beta = sprintf("%.3f", beta),
      白話解讀 = case_when(
        correlation >= 0.8 ~ "和 0050 的漲跌通常很同步",
        correlation >= 0.5 ~ "和 0050 有中度同步",
        correlation > 0 ~ "有同向關係，但同步程度較弱",
        TRUE ~ "和 0050 的同向關係不明顯"
      )
    )
  }, striped = FALSE, bordered = TRUE, hover = TRUE)
  
  output$individual_rolling_correlation_chart <- renderPlot({
    symbols <- setdiff(analysis_symbols(), "0050")
    req(length(symbols) > 0)
    r <- analysis_range()
    bench <- data() %>%
      filter(symbol == "0050", date >= r[1], date <= r[2], is.finite(log_return)) %>%
      select(date, benchmark_return = log_return)
    long <- bind_rows(lapply(symbols, function(s) {
      z <- data() %>%
        filter(symbol == s, date >= r[1], date <= r[2], is.finite(log_return)) %>%
        select(date, stock_return = log_return) %>%
        inner_join(bench, by = "date") %>%
        arrange(date)
      if (nrow(z) < 60) return(NULL)
      z$rolling_correlation <- rolling_correlation_fast(z$stock_return, z$benchmark_return, 60)
      z$symbol <- s
      z
    })) %>% filter(is.finite(rolling_correlation))
    req(nrow(long) > 0)
    ggplot(long, aes(x = date, y = rolling_correlation, color = symbol)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#b4bec8") +
      geom_line(linewidth = 0.9) +
      scale_color_manual(values = stock_colors, labels = function(z) get_stock_label(z)) +
      scale_y_continuous(limits = c(-1, 1)) +
      labs(title = "與 0050 的 60 日滾動相關性", x = "日期", y = "相關係數", color = NULL) +
      c40_theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"), legend.position = "bottom")
  })
  
  # ==========================================================
  # 6. 融合版：0050 摘要、綜合排名、風險穩定性、主成分與分群
  # ==========================================================
  
  output$market_0050_growth_score <- renderText({
    x <- research_metrics() %>% filter(symbol == "0050")
    req(nrow(x) == 1)
    paste0(fmt_score(x$growth_score), " / 100")
  })
  
  output$market_0050_risk_score <- renderText({
    x <- research_metrics() %>% filter(symbol == "0050")
    req(nrow(x) == 1)
    paste0(fmt_score(x$risk_score), " / 100")
  })
  
  output$market_0050_stability_score <- renderText({
    x <- research_metrics() %>% filter(symbol == "0050")
    req(nrow(x) == 1)
    paste0(fmt_score(x$stability_score), " / 100")
  })
  
  output$market_0050_volatility <- renderText({
    x <- research_metrics() %>% filter(symbol == "0050")
    req(nrow(x) == 1)
    fmt_pct(x$annual_volatility, 2, FALSE)
  })
  
  output$market_0050_max_drawdown <- renderText({
    x <- research_metrics() %>% filter(symbol == "0050")
    req(nrow(x) == 1)
    fmt_pct(x$max_drawdown, 2, TRUE)
  })
  
  market_snapshot <- reactive({
    d <- selected_market_date()
    req(!is.na(d))
    benchmark <- stock_benchmark()
    price <- benchmark[benchmark$date <= d & is.finite(benchmark$adjusted) &
      benchmark$adjusted > 0, , drop = FALSE]
    ret <- benchmark[benchmark$date <= d & is.finite(benchmark$log_return), , drop = FALSE]
    actual_date <- if(nrow(price)) utils::tail(price$date,1L) else as.Date(NA)
    if(nrow(price)) {
      p <- utils::tail(price$adjusted,1L)
      ma20 <- if(nrow(price)>=20L) mean(utils::tail(price$adjusted,20L)) else NA_real_
      ma60 <- if(nrow(price)>=60L) mean(utils::tail(price$adjusted,60L)) else NA_real_
      trend <- if(!is.finite(ma60)) "資料不足（需 60 個收盤日）" else
        if(p>ma20 && ma20>ma60) "偏強" else if(p<ma20 && ma20<ma60) "偏弱" else "整理"
      rv <- if(nrow(price)>=15L) rsi_value(price$adjusted,14) else NA_real_
      rsi <- if(!is.finite(rv)) "資料不足（需 14 個價格變動）" else
        paste0(sprintf("%.1f",rv),"｜",if(rv>=70)"動能偏熱" else if(rv<=30)"動能偏弱" else "中性")
      y <- price[format(price$date,"%Y")==format(actual_date,"%Y"),,drop=FALSE]
      ytd <- if(nrow(y)>=2L) utils::tail(y$adjusted,1L)/y$adjusted[1L]-1 else NA_real_
    } else {p<-ma20<-ma60<-rv<-ytd<-NA_real_;trend<-rsi<-"資料不足"}
    recent <- if(nrow(ret)>=21L) stats::sd(utils::tail(ret$log_return,21L)) else NA_real_
    annual <- if(nrow(ret)>=252L) stats::sd(utils::tail(ret$log_return,252L)) else NA_real_
    ratio <- if(is.finite(recent)&&is.finite(annual)&&annual>0) recent/annual else NA_real_
    vol <- if(!is.finite(ratio)) "資料不足（需 21／252 個報酬日）" else
      if(ratio>=1.20) "波動偏高" else if(ratio<=0.80) "波動偏低" else "接近一年水準"
    x <- data()
    today <- x[x$date == actual_date & is.finite(x$daily_return) &
      x$symbol %in% stock_info$symbol, , drop = FALSE]
    list(date=actual_date,requested=as.Date(input$market_observation_date),price=p,
      trend=trend,rsi=rsi,vol=vol,ratio=ratio,recent_vol=recent,annual_vol=annual,
      last_return=if(nrow(ret)&&utils::tail(ret$date,1L)==actual_date) utils::tail(ret$log_return,1L) else NA_real_,
      ytd=ytd,up=sum(today$daily_return>0),down=sum(today$daily_return<0),
      flat=sum(today$daily_return==0),breadth_n=nrow(today),n_price=nrow(price),n_return=nrow(ret))
  })
  output$market_observation_status <- renderText({
    z<-market_snapshot();paste0("選擇日期 ",z$requested,"｜統一資料截止日 ",z$date,
      "｜0050 有效價格樣本 ",z$n_price," 日、報酬樣本 ",z$n_return," 日")
  })
  output$market_0050_trend <- renderText({market_snapshot()$trend})
  output$market_0050_rsi <- renderText({market_snapshot()$rsi})
  output$market_0050_vol_state <- renderText({market_snapshot()$vol})
  output$market_0050_price <- renderText({
    p<-market_snapshot()$price;if(!is.finite(p))"資料不足" else fmt_price(p)
  })
  output$v8_market_log_return <- renderUI({
    v<-market_snapshot()$last_return
    if(!is.finite(v)) return(shiny::HTML("資料不足（觀察日無有效報酬）"))
    v8_color_value(v,sprintf("%+.2f%%",100*v))
  })
  output$v8_market_ytd <- renderUI({
    v<-market_snapshot()$ytd
    if(!is.finite(v)) return(shiny::HTML("資料不足（需年內至少兩個價格日）"))
    v8_color_value(v,sprintf("%+.2f%%",100*v))
  })
  output$market_breadth <- renderText({
    z<-market_snapshot();paste0(z$up," 漲／",z$down," 跌／",z$flat," 平（同日有效 ",z$breadth_n," 檔）")
  })
  
  output$ranking_period_info <- renderText({
    x <- research_metrics() %>%
      filter(symbol == "0050") %>%
      slice_head(n = 1)
    
    req(nrow(x) == 1)
    
    paste0(
      "主風險、近 1 年年化報酬與夏普：",
      format(x$base_start_date, "%Y-%m-%d"),
      " 至 ",
      format(x$base_end_date, "%Y-%m-%d"),
      "；穩定性與多期間報酬另外同時比較 1週、1月、3月、6月、1年、3年。"
    )
  })
  
  output$risk_period_info <- renderText({
    x <- research_metrics() %>%
      filter(symbol == "0050") %>%
      slice_head(n = 1)
    
    req(nrow(x) == 1)
    
    paste0(
      "波動度、最大回撤、CVaR、夏普與近 1 年年化報酬統一使用 ",
      format(x$base_start_date, "%Y-%m-%d"),
      " 至 ",
      format(x$base_end_date, "%Y-%m-%d"),
      "；穩定性則比較 1週、1月、3月、6月、1年、3年六個時間尺度。"
    )
  })
  
  output$ranking_period_table <- renderTable({
    research_period_table()
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  output$composite_ranking_chart <- renderPlot({
    x <- research_metrics() %>%
      filter(symbol %in% stock_info$symbol, is.finite(growth_score)) %>%
      arrange(desc(growth_score)) %>%
      slice_head(n = 10) %>%
      mutate(label = paste0(symbol, " ", name))
    req(nrow(x) > 0)
    ggplot(x, aes(x = growth_score, y = reorder(label, growth_score), fill = symbol)) +
      geom_col(width = 0.72) +
      scale_fill_manual(values = stock_colors, guide = "none") +
      geom_vline(
        xintercept = research_metrics() %>% filter(symbol == "0050") %>% pull(growth_score),
        linetype = "dashed"
      ) +
      labs(
        title = "成分股成長分數前 10 名",
        subtitle = "虛線為 0050 成長分數；Risk / Stability 為輔助判讀",
        x = "成長分數（Growth Score，0–100）",
        y = NULL
      ) +
      xlim(0, 100) +
      c40_theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  })
  
  output$composite_ranking_table <- renderTable({
    x <- research_metrics() %>%
      filter(symbol %in% stock_info$symbol, is.finite(growth_score)) %>%
      arrange(desc(growth_score)) %>%
      mutate(
        排名 = row_number(),
        股票代號 = symbol,
        股票名稱 = name,
        `成長分數（Growth）` = fmt_score(growth_score),
        `報酬分數（Return）` = fmt_score(return_score),
        `夏普分數（Sharpe）` = fmt_score(sharpe_score),
        `風險控制分數（Risk）` = fmt_score(risk_score),
        `穩定性分數（Stability）` = fmt_score(stability_score),
        `相對0050成長` = relative_0050,
        `成長分數差` = ifelse(is.finite(score_diff_0050), sprintf("%+.1f", score_diff_0050), "NA"),
        標籤 = labels
      ) %>%
      select(排名, 股票代號, 股票名稱, `成長分數（Growth）`, `報酬分數（Return）`, `夏普分數（Sharpe）`, `風險控制分數（Risk）`, `穩定性分數（Stability）`, `相對0050成長`, `成長分數差`, 標籤)
    x
  }, striped = FALSE, bordered = TRUE, hover = TRUE)
  
  output$stability_ranking_chart <- renderPlot({
    x <- research_metrics() %>%
      filter(symbol %in% stock_info$symbol, is.finite(stability_score)) %>%
      arrange(desc(stability_score)) %>%
      slice_head(n = 10) %>%
      mutate(label = paste0(symbol, " ", name))
    req(nrow(x) > 0)
    ggplot(x, aes(x = stability_score, y = reorder(label, stability_score), fill = symbol)) +
      geom_col(width = 0.72) +
      scale_fill_manual(values = stock_colors, guide = "none") +
      labs(
        title = "成分股穩定性分數前 10 名",
        x = "穩定性分數（0–100）",
        y = NULL
      ) +
      xlim(0, 100) +
      c40_theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  })
  
  output$risk_stability_table <- renderTable({
    research_metrics() %>%
      filter(symbol %in% c("0050", stock_info$symbol)) %>%
      arrange(desc(stability_score)) %>%
      transmute(
        股票代號 = symbol,
        股票名稱 = name,
        `風險控制分數（Risk）` = fmt_score(risk_score),
        `穩定性分數（Stability）` = fmt_score(stability_score),
        年化波動度 = fmt_pct(annual_volatility, 2, FALSE),
        `最大回撤（Maximum Drawdown）` = fmt_pct(max_drawdown, 2, TRUE),
        `95%條件風險值（CVaR）` = fmt_pct(cvar_95, 2, TRUE),
        `夏普比率（Sharpe Ratio）` = ifelse(is.finite(sharpe), sprintf("%.3f", sharpe), "NA"),
        標籤 = labels
      )
  }, striped = FALSE, bordered = TRUE, hover = TRUE)
  
  output$pca_period_info <- renderText({
    
    r <- pca_cluster_result()
    x <- r$data
    
    req(nrow(x) > 0)
    
    period_name <- names(ANALYSIS_WINDOWS)[
      match(r$window_days, ANALYSIS_WINDOWS)
    ]
    
    paste0(
      ifelse(length(period_name) == 1 && !is.na(period_name), period_name, paste0(r$window_days, " 個交易日")),
      "｜",
      format(min(x$start_date), "%Y-%m-%d"),
      " 至 ",
      format(max(x$end_date), "%Y-%m-%d"),
      "｜納入 ",
      nrow(x),
      " 檔股票；每檔至少需有約 80% 的有效觀測。"
    )
  })
  
  output$pca_variance_table <- renderTable({
    
    p <- pca_cluster_result()$pca
    variance <- (p$sdev ^ 2) / sum(p$sdev ^ 2)
    
    data.frame(
      主成分 = paste0("PC", seq_along(variance)),
      解釋變異比例 = paste0(round(variance * 100, 2), "%"),
      累積比例 = paste0(round(cumsum(variance) * 100, 2), "%"),
      stringsAsFactors = FALSE
    )
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  output$pca_loading_table <- renderTable({
    
    p <- pca_cluster_result()$pca
    
    loading <- as.data.frame(
      round(
        p$rotation[
          ,
          seq_len(min(3, ncol(p$rotation))),
          drop = FALSE
        ],
        3
      )
    )
    
    feature_label <- c(
      annual_return = "年化報酬率",
      annual_volatility = "年化波動度",
      max_drawdown = "最大回撤",
      cvar_95 = "95% 條件風險值（CVaR）",
      sharpe = "夏普比率",
      return_stability_score = "報酬穩定性",
      rank_stability_score = "排名穩定性",
      risk_stability_score = "風險穩定性"
    )
    
    loading$指標 <- feature_label[rownames(loading)]
    
    loading <- loading %>%
      select(
        指標,
        everything()
      )
    
    loading
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  output$pca_plain_explanation <- renderText({
    
    p <- pca_cluster_result()$pca
    
    feature_label <- c(
      annual_return = "年化報酬",
      annual_volatility = "波動度",
      max_drawdown = "最大回撤",
      cvar_95 = "極端損失",
      sharpe = "夏普效率",
      return_stability_score = "報酬穩定性",
      rank_stability_score = "排名穩定性",
      risk_stability_score = "風險穩定性"
    )
    
    pc_text <- function(pc) {
      
      if (ncol(p$rotation) < pc) return(NULL)
      
      z <- p$rotation[, pc]
      top <- names(sort(abs(z), decreasing = TRUE))[1:min(3, length(z))]
      
      paste0(
        "PC",
        pc,
        " 主要受到 ",
        paste(feature_label[top], collapse = "、"),
        " 影響"
      )
    }
    
    paste(
      c(
        "白話解讀：",
        pc_text(1),
        pc_text(2)
      ),
      collapse = "；"
    )
  })
  
  output$cluster_quality_table <- renderTable({
    
    x <- pca_cluster_result()$quality %>%
      mutate(
        群數 = k,
        群內平方和 = round(total_withinss, 2),
        平均輪廓係數 = round(silhouette, 3),
        建議 = ifelse(
          k == pca_cluster_result()$best_k,
          "目前較佳",
          ""
        )
      ) %>%
      select(
        群數,
        群內平方和,
        平均輪廓係數,
        建議
      )
    
    x
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  output$pca_cluster_chart <- renderPlot({
    
    x <- pca_cluster_result()$data
    
    req(nrow(x) > 0)
    
    ggplot(
      x,
      aes(
        x = PC1,
        y = PC2,
        color = cluster_label,
        label = symbol
      )
    ) +
      geom_point(size = 3) +
      geom_text(vjust = -0.7, size = 3) +
      labs(
        title = paste0(
          "主成分分群圖（",
          pca_cluster_result()$best_k,
          " 群）"
        ),
        subtitle = paste0(
          "分析期間：最近 ",
          pca_cluster_result()$window_days,
          " 個交易日"
        ),
        x = "第一主成分",
        y = "第二主成分",
        color = "分群"
      ) +
      c40_theme_minimal() +
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        plot.subtitle = element_text(
          hjust = 0.5
        ),
        legend.position = "bottom"
      )
  })
  
  output$cluster_summary_table <- renderTable({
    
    x <- pca_cluster_result()$group_character %>%
      transmute(
        分群類型 = cluster_label,
        股票數 = 股票數,
        平均年化報酬 = fmt_pct(avg_return, 2, TRUE),
        平均年化波動 = fmt_pct(avg_volatility, 2, FALSE),
        平均最大回撤 = fmt_pct(avg_drawdown, 2, TRUE),
        平均CVaR = fmt_pct(avg_cvar, 2, TRUE),
        平均夏普 = ifelse(
          is.finite(avg_sharpe),
          sprintf("%.3f", avg_sharpe),
          "NA"
        ),
        平均穩定性 = fmt_score(avg_stability)
      )
    
    x
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  observe({
    
    r <- pca_cluster_result()
    
    choices <- c(
      "全部" = "ALL",
      setNames(
        unique(r$data$cluster_label),
        unique(r$data$cluster_label)
      )
    )
    
    current <- isolate(input$cluster_filter)
    
    selected_choice <- if (
      !is.null(current) &&
      length(current) == 1 &&
      current %in% unname(choices)
    ) {
      current
    } else {
      "ALL"
    }
    
    updateSelectInput(
      session,
      "cluster_filter",
      choices = choices,
      selected = selected_choice
    )
  })
  
  output$cluster_membership_table <- renderTable({
    
    x <- pca_cluster_result()$data
    
    if (
      !is.null(input$cluster_filter) &&
      input$cluster_filter != "ALL"
    ) {
      x <- x %>%
        filter(
          cluster_label == input$cluster_filter
        )
    }
    
    x %>%
      arrange(
        cluster,
        desc(annual_return)
      ) %>%
      transmute(
        股票代號 = symbol,
        股票名稱 = name,
        產業 = industry,
        群組 = cluster_label,
        有效觀測數 = n_obs,
        資料起始日 = format(start_date, "%Y-%m-%d"),
        資料結束日 = format(end_date, "%Y-%m-%d"),
        年化報酬 = fmt_pct(annual_return, 2, TRUE),
        年化波動 = fmt_pct(annual_volatility, 2, FALSE),
        最大回撤 = fmt_pct(max_drawdown, 2, TRUE),
        夏普 = ifelse(
          is.finite(sharpe),
          sprintf("%.3f", sharpe),
          "NA"
        )
      )
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ==========================================================
  # 6-1. 不確定性分析：區塊拔靴法
  # ==========================================================
  
  bootstrap_result <- eventReactive(input$run_bootstrap, {
    
    req(input$bootstrap_stock)
    
    
    
    window_days <- as.integer(input$bootstrap_window)
    block_length <- as.integer(input$bootstrap_block)
    reps <- as.integer(input$bootstrap_reps)
    
    dates <- trading_dates()
    req(length(dates) >= 63)
    
    start_index <- max(
      1,
      length(dates) - window_days + 1
    )
    
    selected_dates <- dates[
      start_index:length(dates)
    ]
    
    x <- data() %>%
      filter(
        date >= min(selected_dates),
        date <= max(selected_dates),
        symbol %in% dashboard_symbols,
        is.finite(log_return)
      )
    
    m <- return_wide_matrix(
      x,
      dashboard_symbols
    )
    
    req(
      !is.null(m),
      nrow(m) >= 63,
      "0050" %in% colnames(m),
      input$bootstrap_stock %in% colnames(m)
    )
    
    diffs <- rep(
      NA_real_,
      reps
    )
    
    withProgress(
      message = "正在重新抽樣並檢查結果…",
      value = 0,
      {
        
        for (b in seq_len(reps)) {
          
          idx <- block_bootstrap_indices(
            nrow(m),
            block_length
          )
          
          s <- score_return_matrix(
            m[idx, , drop = FALSE]
          )
          
          if (nrow(s) > 0) {
            
            stock_score <- s$growth_score[
              s$symbol == input$bootstrap_stock
            ]
            
            bench_score <- s$growth_score[
              s$symbol == "0050"
            ]
            
            if (
              length(stock_score) == 1 &&
              length(bench_score) == 1 &&
              is.finite(stock_score) &&
              is.finite(bench_score)
            ) {
              diffs[b] <- stock_score - bench_score
            }
          }
          
          if (
            b %% max(1, floor(reps / 20)) == 0 ||
            b == reps
          ) {
            setProgress(
              value = b / reps,
              detail = paste0(
                "已完成 ",
                b,
                " / ",
                reps,
                " 次"
              )
            )
          }
        }
      }
    )
    
    diffs <- diffs[
      is.finite(diffs)
    ]
    
    req(
      length(diffs) >= max(
        20,
        reps * 0.4
      )
    )
    
    ci <- as.numeric(
      quantile(
        diffs,
        c(0.025, 0.975),
        na.rm = TRUE,
        names = FALSE
      )
    )
    
    prob_above <- mean(
      diffs > 0,
      na.rm = TRUE
    )
    
    label <- if (ci[1] > 0) {
      "多數重新抽樣後仍高於 0050，結果相對穩定"
    } else if (ci[2] < 0) {
      "多數重新抽樣後仍低於 0050"
    } else {
      "結果有時高、有時低，暫時無法說優勢穩定"
    }
    
    list(
      diffs = diffs,
      ci = ci,
      prob_above = prob_above,
      label = label,
      reps = length(diffs),
      stock = input$bootstrap_stock,
      window_days = window_days,
      block = block_length,
      start_date = min(selected_dates),
      end_date = max(selected_dates),
      n_matrix_days = nrow(m)
    )
  },
  ignoreInit = TRUE
  )
  
  
  output$bootstrap_period_info <- renderText({
    
    window_days <- as.integer(input$bootstrap_window)
    
    dates <- trading_dates()
    req(length(dates) > 0)
    
    start_index <- max(
      1,
      length(dates) - window_days + 1
    )
    
    paste0(
      format(dates[start_index], "%Y-%m-%d"),
      " 至 ",
      format(tail(dates, 1), "%Y-%m-%d"),
      "｜目標約 ",
      window_days,
      " 個交易日。這個期間只用來做本次拔靴法，不會自動延伸到更久的歷史。"
    )
  })
  
  
  output$bootstrap_summary_table <- renderTable({
    
    r <- bootstrap_result()
    
    data.frame(
      比較標的 = get_stock_label(r$stock),
      資料期間 = paste0(
        format(r$start_date, "%Y-%m-%d"),
        " ～ ",
        format(r$end_date, "%Y-%m-%d")
      ),
      有效交易日 = r$n_matrix_days,
      有效重複次數 = r$reps,
      區塊長度 = paste0(
        r$block,
        " 個交易日"
      ),
      `平均成長分數差` = sprintf(
        "%+.2f",
        mean(r$diffs)
      ),
      `95%區間下限` = sprintf(
        "%+.2f",
        r$ci[1]
      ),
      `95%區間上限` = sprintf(
        "%+.2f",
        r$ci[2]
      ),
      `高於0050比例` = paste0(
        round(
          r$prob_above * 100,
          1
        ),
        "%"
      ),
      結論 = r$label,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$bootstrap_diff_chart <- renderPlot({
    
    r <- bootstrap_result()
    
    x <- data.frame(
      diff = r$diffs
    )
    
    ggplot(
      x,
      aes(
        x = diff
      )
    ) +
      geom_histogram(
        aes(
          y = after_stat(density)
        ),
        bins = 36,
        fill = "#a28bd2",
        color = "white",
        alpha = 0.85
      ) +
      geom_density(
        color = "#5b8ecb",
        linewidth = 1.1
      ) +
      geom_vline(
        xintercept = 0,
        linetype = "dashed",
        color = "#d95b5b",
        linewidth = 1
      ) +
      geom_vline(
        xintercept = r$ci,
        linetype = "dotted",
        color = "#dca75a",
        linewidth = 1
      ) +
      labs(
        title = paste0(
          get_stock_label(r$stock),
          " 相對 0050 的成長分數區塊拔靴分布"
        ),
        subtitle = paste0(
          format(r$start_date, "%Y-%m-%d"),
          " ～ ",
          format(r$end_date, "%Y-%m-%d"),
          "｜95% 區間：",
          sprintf("%+.2f", r$ci[1]),
          " ～ ",
          sprintf("%+.2f", r$ci[2])
        ),
        x = "成長分數差（成分股－0050）",
        y = "密度"
      ) +
      c40_theme_minimal() +
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        plot.subtitle = element_text(
          hjust = 0.5
        )
      )
  })
  
  
  # ==========================================================
  # 6-2. 歷史回測：排名模型驗證
  # ==========================================================
  
  backtest_result <- eventReactive(input$run_backtest, {
    
    tryCatch({
      
      lookback_days <- as.integer(input$backtest_lookback_days)
      forward_days <- as.integer(input$backtest_forward_days)
      frequency_days <- as.integer(input$backtest_frequency)
      start_year <- as.integer(input$backtest_start_year)
      model_key <- as.character(input$backtest_model)
      
      model_score_column <- switch(
        model_key,
        growth = "growth_score",
        return = "return_score",
        momentum_6m = "momentum_6m_score",
        legacy_composite = "composite_score",
        "growth_score"
      )
      
      model_label <- switch(
        model_key,
        growth = "新版成長分數（70% 報酬 + 30% 夏普）",
        return = "報酬分數（Return Score）",
        momentum_6m = "6 個月動能（Momentum）",
        legacy_composite = "舊綜合分數（40/25/20/15）",
        "新版成長分數"
      )
      
      dates <- trading_dates()
      
      if (
        length(dates) <
        lookback_days + forward_days + 1
      ) {
        return(
          list(
            error = paste0(
              "目前資料長度不足。需要至少約 ",
              lookback_days + forward_days,
              " 個交易日，才能同時保留評分資料與未來驗證資料。"
            )
          )
        )
      }
      
      min_index <- lookback_days
      max_index <- length(dates) - forward_days
      
      eval_index <- seq(
        min_index,
        max_index,
        by = max(1, frequency_days)
      )
      
      eval_index <- eval_index[
        as.integer(
          format(
            dates[eval_index],
            "%Y"
          )
        ) >= start_year
      ]
      
      if (length(eval_index) < 1) {
        return(
          list(
            error = "目前設定下沒有可用的評分日期，請把起始年度往前或縮短評分／驗證期間。"
          )
        )
      }
      
      result_rows <- list()
      spearman_rows <- list()
      row_counter <- 0
      spearman_counter <- 0
      
      withProgress(
        message = "正在做滾動樣本外模型驗證…",
        value = 0,
        {
          
          for (
            ii in seq_along(eval_index)
          ) {
            
            idx <- eval_index[ii]
            score_date <- dates[idx]
            
            hist_dates <- dates[
              (idx - lookback_days + 1):idx
            ]
            
            future_dates <- dates[
              (idx + 1):(idx + forward_days)
            ]
            
            hist <- data() %>%
              filter(
                date >= min(hist_dates),
                date <= max(hist_dates),
                symbol %in% dashboard_symbols,
                is.finite(log_return)
              )
            
            m <- return_wide_matrix(
              hist,
              dashboard_symbols
            )
            
            if (
              is.null(m) ||
              nrow(m) < min(63, floor(lookback_days * 0.75))
            ) {
              next
            }
            
            scores <- score_return_matrix(
              m
            ) %>%
              mutate(
                model_score = .data[[model_score_column]]
              ) %>%
              filter(
                symbol %in% stock_info$symbol,
                is.finite(model_score)
              ) %>%
              arrange(
                desc(model_score)
              )
            
            if (nrow(scores) < 20) {
              next
            }
            
            top5 <- head(
              scores$symbol,
              5
            )
            
            top10 <- head(
              scores$symbol,
              min(10, nrow(scores))
            )
            
            bottom5 <- tail(
              scores$symbol,
              min(5, nrow(scores))
            )
            
            future_all <- data() %>%
              filter(
                date >= min(future_dates),
                date <= max(future_dates),
                symbol %in% c(
                  "0050",
                  stock_info$symbol
                ),
                is.finite(log_return)
              )
            
            if (nrow(future_all) == 0) {
              next
            }
            
            # --------------------------------------------------
            # 分數高低 vs 未來個股表現：Spearman 等級相關
            # --------------------------------------------------
            future_stock <- future_all %>%
              filter(
                symbol %in% stock_info$symbol
              ) %>%
              group_by(symbol) %>%
              summarise(
                n = n(),
                future_return = exp(
                  sum(
                    log_return,
                    na.rm = TRUE
                  )
                ) - 1,
                .groups = "drop"
              ) %>%
              mutate(
                future_return = ifelse(
                  n >= max(
                    2,
                    floor(
                      forward_days * 0.75
                    )
                  ),
                  future_return,
                  NA_real_
                )
              )
            
            rank_check <- scores %>%
              select(
                symbol,
                model_score
              ) %>%
              inner_join(
                future_stock,
                by = "symbol"
              ) %>%
              filter(
                is.finite(model_score),
                is.finite(future_return)
              )
            
            if (nrow(rank_check) >= 10) {
              
              rho <- suppressWarnings(
                cor(
                  rank_check$model_score,
                  rank_check$future_return,
                  method = "spearman",
                  use = "complete.obs"
                )
              )
              
              if (is.finite(rho)) {
                
                spearman_counter <- spearman_counter + 1
                
                spearman_rows[[spearman_counter]] <- data.frame(
                  評分日期 = score_date,
                  驗證截止日 = max(future_dates),
                  有效股票數 = nrow(rank_check),
                  Spearman = rho,
                  stringsAsFactors = FALSE
                )
              }
            }
            
            # --------------------------------------------------
            # Top / Bottom / 0050 後續表現
            # --------------------------------------------------
            group_list <- list(
              Top5 = top5,
              Top10 = top10,
              Bottom5 = bottom5,
              `0050` = "0050"
            )
            
            for (
              strategy_name in names(group_list)
            ) {
              
              g <- validation_group_metrics(
                future_all,
                group_list[[strategy_name]]
              )
              
              row_counter <- row_counter + 1
              
              result_rows[[row_counter]] <- data.frame(
                評分日期 = score_date,
                驗證截止日 = max(future_dates),
                策略 = strategy_name,
                後續報酬 = as.numeric(g[["future_return"]]),
                年化波動 = as.numeric(g[["annual_volatility"]]),
                最大回撤 = as.numeric(g[["max_drawdown"]]),
                夏普 = as.numeric(g[["sharpe"]]),
                有效交易日 = as.numeric(g[["n_days"]]),
                stringsAsFactors = FALSE,
                check.names = FALSE
              )
            }
            
            setProgress(
              value = ii / length(eval_index),
              detail = paste0(
                "評分日期：",
                format(score_date, "%Y-%m-%d")
              )
            )
          }
        }
      )
      
      detail <- bind_rows(
        result_rows
      )
      
      if (nrow(detail) == 0) {
        return(
          list(
            error = "目前條件下找不到足夠的完整資料完成模型驗證。可以縮短評分期間、縮短未來驗證期間，或把起始年度往後調整。"
          )
        )
      }
      
      benchmark <- detail %>%
        filter(
          策略 == "0050"
        ) %>%
        select(
          評分日期,
          benchmark_return = 後續報酬
        )
      
      detail <- detail %>%
        left_join(
          benchmark,
          by = "評分日期"
        ) %>%
        mutate(
          勝過0050 = ifelse(
            策略 == "0050" |
              !is.finite(後續報酬) |
              !is.finite(benchmark_return),
            NA,
            後續報酬 > benchmark_return
          )
        )
      
      summary <- detail %>%
        group_by(策略) %>%
        summarise(
          有效驗證次數 = sum(
            is.finite(後續報酬)
          ),
          平均後續報酬 = mean(
            後續報酬,
            na.rm = TRUE
          ),
          中位數後續報酬 = median(
            後續報酬,
            na.rm = TRUE
          ),
          平均年化波動 = ifelse(
            sum(is.finite(年化波動)) > 0,
            mean(
              年化波動,
              na.rm = TRUE
            ),
            NA_real_
          ),
          平均最大回撤 = mean(
            最大回撤,
            na.rm = TRUE
          ),
          平均夏普 = ifelse(
            sum(is.finite(夏普)) > 0,
            mean(
              夏普,
              na.rm = TRUE
            ),
            NA_real_
          ),
          勝過0050比例 = ifelse(
            first(策略) == "0050",
            NA_real_,
            mean(
              勝過0050,
              na.rm = TRUE
            )
          ),
          .groups = "drop"
        )
      
      spearman_detail <- bind_rows(
        spearman_rows
      )
      
      if (nrow(spearman_detail) > 0) {
        
        spearman_summary <- data.frame(
          有效驗證次數 = nrow(spearman_detail),
          平均Spearman = mean(
            spearman_detail$Spearman,
            na.rm = TRUE
          ),
          中位數Spearman = median(
            spearman_detail$Spearman,
            na.rm = TRUE
          ),
          正相關比例 = mean(
            spearman_detail$Spearman > 0,
            na.rm = TRUE
          ),
          stringsAsFactors = FALSE
        )
        
      } else {
        
        spearman_summary <- data.frame(
          有效驗證次數 = 0,
          平均Spearman = NA_real_,
          中位數Spearman = NA_real_,
          正相關比例 = NA_real_,
          stringsAsFactors = FALSE
        )
      }
      
      wide <- detail %>%
        select(
          評分日期,
          驗證截止日,
          策略,
          後續報酬
        ) %>%
        pivot_wider(
          names_from = 策略,
          values_from = 後續報酬
        ) %>%
        arrange(
          評分日期
        )
      
      separation_detail <- wide %>%
        mutate(
          Spread = ifelse(
            is.finite(Top5) & is.finite(Bottom5),
            Top5 - Bottom5,
            NA_real_
          ),
          Top5勝 = ifelse(
            is.finite(Top5) & is.finite(Bottom5),
            Top5 > Bottom5,
            NA
          )
        )
      
      separation_summary <- data.frame(
        有效驗證次數 = sum(is.finite(separation_detail$Spread)),
        平均報酬差距 = mean(separation_detail$Spread, na.rm = TRUE),
        Top5勝率 = mean(separation_detail$Top5勝, na.rm = TRUE),
        stringsAsFactors = FALSE
      )
      
      list(
        error = NULL,
        detail = detail,
        summary = summary,
        spearman_detail = spearman_detail,
        spearman_summary = spearman_summary,
        wide = wide,
        separation_detail = separation_detail,
        separation_summary = separation_summary,
        lookback_days = lookback_days,
        forward_days = forward_days,
        frequency_days = frequency_days,
        model_key = model_key,
        model_label = model_label,
        first_score_date = min(detail$評分日期),
        last_score_date = max(detail$評分日期)
      )
      
    },
    error = function(e) {
      
      list(
        error = paste0(
          "模型驗證暫時無法完成：",
          conditionMessage(e)
        )
      )
    })
  },
  ignoreInit = TRUE
  )
  
  
  output$backtest_status <- renderUI({
    
    r <- backtest_result()
    
    if (!is.null(r$error)) {
      
      div(
        class = "warning-note",
        strong("目前無法完成驗證： "),
        r$error
      )
      
    } else {
      
      div(
        class = "reading-guide",
        strong("驗證完成： "),
        paste0(
          "目前驗證模型：",
          r$model_label,
          "；評分資料往回看 ",
          r$lookback_days,
          " 個交易日；評分後觀察 ",
          r$forward_days,
          " 個交易日。評分日期範圍：",
          format(r$first_score_date, "%Y-%m-%d"),
          " 至 ",
          format(r$last_score_date, "%Y-%m-%d"),
          "。所有未來資料都只在算完當時分數後才拿來驗證。"
        )
      )
    }
  })
  
  
  output$backtest_cumulative_chart <- renderPlot({
    
    r <- backtest_result()
    
    req(
      is.null(r$error),
      nrow(r$detail) > 0
    )
    
    x <- r$detail %>%
      filter(
        is.finite(後續報酬)
      )
    
    ggplot(
      x,
      aes(
        x = 評分日期,
        y = 後續報酬,
        color = 策略,
        group = 策略
      )
    ) +
      geom_hline(
        yintercept = 0,
        linetype = "dashed",
        color = "#94a3b8"
      ) +
      geom_line(
        linewidth = 0.9,
        alpha = 0.85
      ) +
      geom_point(
        size = 1.8
      ) +
      scale_color_manual(
        values = c(
          "Top5" = "#65B5F1",
          "Top10" = "#7D92BD",
          "Bottom5" = "#8B7395",
          "0050" = "#F0AC58"
        )
      ) +
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      labs(
        title = "每次評分後的實際後續報酬",
        subtitle = "這張圖不是交易策略累積線，而是逐次檢查高分組與低分組後來表現如何",
        x = "評分日期",
        y = "後續報酬",
        color = "比較組別"
      ) +
      c40_theme_minimal() +
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        plot.subtitle = element_text(
          hjust = 0.5
        ),
        legend.position = "bottom"
      )
  })
  
  
  output$backtest_summary_table <- renderTable({
    
    r <- backtest_result()
    
    req(
      is.null(r$error),
      nrow(r$summary) > 0
    )
    
    r$summary %>%
      mutate(
        平均後續報酬 = fmt_pct(
          平均後續報酬,
          2,
          TRUE
        ),
        中位數後續報酬 = fmt_pct(
          中位數後續報酬,
          2,
          TRUE
        ),
        平均年化波動 = fmt_pct(
          平均年化波動,
          2,
          FALSE
        ),
        平均最大回撤 = fmt_pct(
          平均最大回撤,
          2,
          TRUE
        ),
        平均夏普 = ifelse(
          is.finite(平均夏普),
          sprintf(
            "%.3f",
            平均夏普
          ),
          "NA"
        ),
        勝過0050比例 = ifelse(
          is.finite(勝過0050比例),
          paste0(
            round(
              勝過0050比例 * 100,
              1
            ),
            "%"
          ),
          "—"
        )
      )
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$backtest_separation_table <- renderTable({
    
    r <- backtest_result()
    
    req(
      is.null(r$error),
      nrow(r$separation_summary) > 0
    )
    
    r$separation_summary %>%
      mutate(
        平均報酬差距 = fmt_pct(平均報酬差距, 2, TRUE),
        Top5勝率 = ifelse(
          is.finite(Top5勝率),
          paste0(round(Top5勝率 * 100, 1), "%"),
          "NA"
        )
      ) %>%
      rename(
        `平均 Spread（Top5－Bottom5）` = 平均報酬差距
      )
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$backtest_spearman_table <- renderTable({
    
    r <- backtest_result()
    
    req(
      is.null(r$error)
    )
    
    x <- r$spearman_summary
    
    data.frame(
      有效驗證次數 = x$有效驗證次數,
      平均Spearman = ifelse(
        is.finite(x$平均Spearman),
        sprintf(
          "%.3f",
          x$平均Spearman
        ),
        "NA"
      ),
      中位數Spearman = ifelse(
        is.finite(x$中位數Spearman),
        sprintf(
          "%.3f",
          x$中位數Spearman
        ),
        "NA"
      ),
      正相關比例 = ifelse(
        is.finite(x$正相關比例),
        paste0(
          round(
            x$正相關比例 * 100,
            1
          ),
          "%"
        ),
        "NA"
      ),
      解讀 = ifelse(
        is.finite(x$平均Spearman) &&
          x$平均Spearman > 0,
        "平均為正：高分股票之後傾向有較高的相對表現",
        "平均未呈正向：目前沒有看到穩定的正向排序能力"
      ),
      stringsAsFactors = FALSE
    )
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$backtest_yearly_table <- renderTable({
    
    r <- backtest_result()
    
    req(
      is.null(r$error),
      nrow(r$wide) > 0
    )
    
    x <- r$wide %>%
      arrange(
        desc(評分日期)
      ) %>%
      slice_head(
        n = 40
      ) %>%
      mutate(
        評分日期 = format(
          評分日期,
          "%Y-%m-%d"
        ),
        驗證截止日 = format(
          驗證截止日,
          "%Y-%m-%d"
        )
      )
    
    for (
      nm in intersect(
        c(
          "Top5",
          "Top10",
          "Bottom5",
          "0050"
        ),
        names(x)
      )
    ) {
      x[[nm]] <- fmt_pct(
        x[[nm]],
        2,
        TRUE
      )
    }
    
    x
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ==========================================================
  # 7. 產業比較
  # ==========================================================
  
  output$industry_period_info <- renderText({
    r <- analysis_range()
    
    paste0(
      format(r[1], "%Y-%m-%d"),
      " 至 ",
      format(r[2], "%Y-%m-%d"),
      "。產業比較沿用個股分析目前選定的日期範圍，避免同一份網站使用兩套不同期間。"
    )
  })
  
  selected_industry_stocks <- reactive({
    
    stock_info %>%
      filter(
        industry_group ==
          input$selected_industry
      ) %>%
      pull(symbol)
    
  })
  
  
  selected_industry_data <- reactive({
    
    data() %>%
      filter(
        symbol %in%
          selected_industry_stocks(),
        date >= analysis_range()[1],
        date <= analysis_range()[2],
        is.finite(log_return)
      )
    
  })
  
  
  industry_daily <- reactive({
    
    selected_industry_data() %>%
      group_by(date) %>%
      summarise(
        log_return =
          mean(
            log_return,
            na.rm = TRUE
          ),
        .groups = "drop"
      ) %>%
      arrange(date)
    
  })
  
  
  output$industry_stock_table <- renderTable({
    
    stock_info %>%
      filter(
        industry_group ==
          input$selected_industry
      ) %>%
      transmute(
        股票代號 = symbol,
        股票名稱 = name,
        產業 = industry_group
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$industry_summary <- renderTable({
    
    x <- industry_daily()
    
    req(
      nrow(x) > 1
    )
    
    data.frame(
      
      產業 =
        input$selected_industry,
      
      成分股數 =
        length(
          selected_industry_stocks()
        ),
      
      平均日對數報酬 =
        fmt_pct(
          mean(
            x$log_return,
            na.rm = TRUE
          ),
          3
        ),
      
      日對數報酬標準差 =
        fmt_pct(
          sd(
            x$log_return,
            na.rm = TRUE
          ),
          3,
          FALSE
        ),
      
      累積報酬率 =
        fmt_pct(
          exp(
            sum(
              x$log_return,
              na.rm = TRUE
            )
          ) - 1
        ),
      
      有效交易日 =
        nrow(x),
      
      stringsAsFactors = FALSE
      
    )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 單一產業累積報酬
  # ----------------------------------------------------------
  
  output$industry_cumulative_chart <- renderPlot({
    
    industry_x <- industry_daily() %>%
      mutate(
        cumulative =
          exp(
            cumsum(
              log_return
            )
          ) - 1
      )
    
    benchmark <- data() %>%
      filter(
        symbol == "0050",
        date >= analysis_range()[1],
        date <= analysis_range()[2],
        is.finite(log_return)
      ) %>%
      arrange(date) %>%
      mutate(
        cumulative =
          exp(
            cumsum(
              log_return
            )
          ) - 1,
        series = "0050"
      )
    
    req(
      nrow(industry_x) > 1,
      nrow(benchmark) > 1
    )
    
    ggplot() +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed"
      ) +
      
      geom_line(
        data = industry_x,
        aes(
          x = date,
          y = cumulative
        ),
        color =
          industry_colors[
            input$selected_industry
          ],
        linewidth = 1
      ) +
      
      geom_line(
        data = benchmark,
        aes(
          x = date,
          y = cumulative
        ),
        color = "#F0AC58",
        linewidth = 1
      ) +
      
      labs(
        title =
          paste0(
            input$selected_industry,
            " 與 0050 累積報酬比較"
          ),
        x = "日期",
        y = "累積報酬率"
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          )
      )
    
  })
  
  
  # ----------------------------------------------------------
  # 單一產業風險報酬
  # ----------------------------------------------------------
  
  output$industry_risk_return_chart <- renderPlot({
    
    x <- selected_industry_data() %>%
      group_by(symbol) %>%
      arrange(
        date,
        .by_group = TRUE
      ) %>%
      summarise(
        
        annual_return =
          exp(
            mean(
              log_return,
              na.rm = TRUE
            ) *
              TRADING_DAYS_PER_YEAR
          ) - 1,
        
        annual_volatility =
          sd(
            log_return,
            na.rm = TRUE
          ) *
          sqrt(
            TRADING_DAYS_PER_YEAR
          ),
        
        .groups = "drop"
        
      )
    
    req(
      nrow(x) > 0
    )
    
    ggplot(
      x,
      aes(
        x = annual_volatility,
        y = annual_return,
        label = symbol
      )
    ) +
      
      geom_point(
        size = 3,
        color =
          industry_colors[
            input$selected_industry
          ]
      ) +
      
      geom_text(
        vjust = -0.8,
        color =
          industry_colors[
            input$selected_industry
          ]
      ) +
      
      labs(
        title =
          paste0(
            input$selected_industry,
            " 成分股風險與報酬"
          ),
        x = "年化波動度",
        y = "年化報酬率"
      ) +
      
      scale_x_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          )
      )
    
  })
  
  
  # ==========================================================
  # 所有產業綜合比較
  # ==========================================================
  
  all_industry_daily <- reactive({
    
    data() %>%
      filter(
        symbol %in%
          stock_info$symbol,
        date >= analysis_range()[1],
        date <= analysis_range()[2],
        is.finite(log_return)
      ) %>%
      group_by(
        industry_group,
        date
      ) %>%
      summarise(
        log_return =
          mean(
            log_return,
            na.rm = TRUE
          ),
        .groups = "drop"
      ) %>%
      arrange(
        industry_group,
        date
      )
    
  })
  
  
  output$industry_all_cumulative_chart <- renderPlot({
    
    x <- all_industry_daily() %>%
      group_by(
        industry_group
      ) %>%
      arrange(
        date,
        .by_group = TRUE
      ) %>%
      mutate(
        cumulative =
          exp(
            cumsum(
              log_return
            )
          ) - 1
      ) %>%
      ungroup()
    
    ggplot(
      x,
      aes(
        x = date,
        y = cumulative,
        color = industry_group
      )
    ) +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed"
      ) +
      
      geom_line(
        linewidth = 0.9
      ) +
      
      scale_color_manual(
        values =
          industry_colors
      ) +
      
      labs(
        title =
          "所有產業累積報酬比較",
        x = "日期",
        y = "累積報酬率",
        color = "產業"
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          ),
        legend.position =
          "bottom"
      )
    
  })
  
  
  # ----------------------------------------------------------
  # 所有產業報酬分布
  # 3 × N
  # ----------------------------------------------------------
  
  output$industry_all_distribution_ui <- renderUI({
    
    industries <-
      sort(
        unique(
          all_industry_daily()$industry_group
        )
      )
    
    lapply(
      
      seq(
        1,
        length(industries),
        by = 3
      ),
      
      function(i) {
        
        ids <-
          industries[
            i:min(
              i + 2,
              length(industries)
            )
          ]
        
        fluidRow(
          
          lapply(
            
            ids,
            
            function(industry) {
              
              local({
                
                ind <- industry
                
                plot_id <-
                  paste0(
                    "industry_distribution_",
                    make.names(ind)
                  )
                
                output[[plot_id]] <- renderPlot({
                  
                  x <- all_industry_daily() %>%
                    filter(
                      industry_group == ind,
                      is.finite(log_return)
                    )
                  
                  req(
                    nrow(x) > 10
                  )
                  
                  col <-
                    industry_colors[ind]
                  
                  light <-
                    adjustcolor(
                      col,
                      alpha.f = 0.50
                    )
                  
                  edge <-
                    adjustcolor(
                      col,
                      alpha.f = 0.35
                    )
                  
                  mu <-
                    mean(
                      x$log_return,
                      na.rm = TRUE
                    )
                  
                  sig <-
                    sd(
                      x$log_return,
                      na.rm = TRUE
                    )
                  
                  p <- ggplot(
                    x,
                    aes(
                      x = log_return
                    )
                  ) +
                    
                    geom_histogram(
                      aes(
                        y =
                          after_stat(
                            density
                          )
                      ),
                      bins = 40,
                      fill = light,
                      color = edge
                    ) +
                    
                    labs(
                      title = ind,
                      x = "平均日對數報酬率",
                      y = "密度"
                    ) +
                    
                    scale_x_continuous(
                      labels = function(z) {
                        paste0(
                          round(
                            z * 100,
                            1
                          ),
                          "%"
                        )
                      }
                    ) +
                    
                    c40_theme_minimal() +
                    
                    theme(
                      plot.title =
                        element_text(
                          hjust = 0.5,
                          face = "bold"
                        )
                    )
                  
                  if (
                    is.finite(sig) &&
                    sig > 0
                  ) {
                    
                    p <- p +
                      stat_function(
                        fun = dnorm,
                        args = list(
                          mean = mu,
                          sd = sig
                        ),
                        color = col,
                        linewidth = 1.1
                      )
                    
                  }
                  
                  p
                  
                })
                
                column(
                  width = 4,
                  plotOutput(
                    plot_id,
                    height = "340px"
                  )
                )
                
              })
              
            }
            
          )
          
        )
        
      }
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 所有產業風險報酬
  # ----------------------------------------------------------
  
  output$industry_all_risk_return_chart <- renderPlot({
    
    x <- all_industry_daily() %>%
      group_by(
        industry_group
      ) %>%
      summarise(
        
        annual_return =
          exp(
            mean(
              log_return,
              na.rm = TRUE
            ) *
              TRADING_DAYS_PER_YEAR
          ) - 1,
        
        annual_volatility =
          sd(
            log_return,
            na.rm = TRUE
          ) *
          sqrt(
            TRADING_DAYS_PER_YEAR
          ),
        
        .groups = "drop"
        
      )
    
    req(
      nrow(x) > 0
    )
    
    ggplot(
      
      x,
      
      aes(
        x = annual_volatility,
        y = annual_return,
        color = industry_group,
        label = industry_group
      )
      
    ) +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed"
      ) +
      
      geom_point(
        size = 4
      ) +
      
      geom_text(
        vjust = -0.8
      ) +
      
      scale_color_manual(
        values =
          industry_colors
      ) +
      
      labs(
        title =
          "所有產業報酬與風險比較",
        x = "年化波動度",
        y = "年化報酬率",
        color = "產業"
      ) +
      
      scale_x_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(
              z * 100,
              1
            ),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title =
          element_text(
            hjust = 0.5,
            face = "bold"
          ),
        legend.position =
          "bottom"
      )
    
  })
  
  
  # ==========================================================
  # 7. 相關性分析
  # ==========================================================
  
  correlation_data <- reactive({
    
    req(
      input$cor_stock
    )
    
    data() %>%
      filter(
        symbol %in% input$cor_stock,
        date >= analysis_range()[1],
        date <= analysis_range()[2],
        is.finite(log_return)
      ) %>%
      select(
        date,
        symbol,
        log_return
      ) %>%
      pivot_wider(
        names_from = symbol,
        values_from = log_return
      )
    
  })
  
  
  correlation_matrix <- reactive({
    
    x <- correlation_data()
    
    req(
      nrow(x) >= 2,
      ncol(x) >= 3
    )
    
    r <- cor(
      x %>%
        select(-date),
      use = "pairwise.complete.obs"
    )
    
    r
    
  })
  
  
  output$correlation_table <- renderTable({
    
    r <- correlation_matrix()
    
    result <- as.data.frame(
      round(
        r,
        3
      )
    )
    
    result$股票 <- rownames(
      result
    )
    
    result <- result %>%
      select(
        股票,
        everything()
      )
    
    names(result)[-1] <-
      vapply(
        names(result)[-1],
        function(s) {
          get_stock_label(s)
        },
        character(1)
      )
    
    result
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$correlation_heatmap <- renderPlot({
    
    r <- correlation_matrix()
    
    long <- as.data.frame(
      as.table(r)
    )
    
    names(long) <- c(
      "Stock1",
      "Stock2",
      "Correlation"
    )
    
    ggplot(
      long,
      aes(
        x = Stock1,
        y = Stock2,
        fill = Correlation
      )
    ) +
      geom_tile(
        color = "white"
      ) +
      geom_text(
        aes(
          label =
            sprintf(
              "%.2f",
              Correlation
            )
        ),
        size = 5
      ) +
      scale_fill_gradient2(
        limits = c(-1, 1),
        midpoint = 0
      ) +
      scale_x_discrete(
        labels = function(z) {
          vapply(
            z,
            get_stock_name,
            character(1)
          )
        }
      ) +
      scale_y_discrete(
        labels = function(z) {
          vapply(
            z,
            get_stock_name,
            character(1)
          )
        }
      ) +
      labs(
        title = "日對數報酬相關係數熱圖",
        x = NULL,
        y = NULL,
        fill = "相關係數"
      ) +
      c40_theme_minimal() +
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        )
      )
    
  })
  
  
  # ==========================================================
  # 8. 投資組合
  # ==========================================================
  
  # ----------------------------------------------------------
  # 動態交易設定
  # ----------------------------------------------------------
  
  output$portfolio_trade_inputs <- renderUI({
    
    req(
      input$portfolio_stock
    )
    
    tagList(
      
      lapply(
        
        input$portfolio_stock,
        
        function(symbol) {
          
          x <- data() %>%
            filter(
              symbol == !!symbol,
              is.finite(adjusted)
            ) %>%
            arrange(date)
          
          if (nrow(x) == 0) {
            return(
              div(
                class = "warning-note",
                paste0(
                  get_stock_label(symbol),
                  " 沒有可用資料。"
                )
              )
            )
          }
          
          dates <- unique(
            x$date
          )
          buy_default <- nearest_date(
            dates,
            max(
              min(dates),
              max(dates) - 365
            )
          )
          
          sell_default <- nearest_date(
            dates,
            max(dates)
          )
          
          if (
            sell_default < buy_default
          ) {
            sell_default <- max(dates)
          }
          
          div(
            
            class = "portfolio-trade-box",
            
            h4(
              get_stock_label(symbol)
            ),
            
            fluidRow(
              
              column(
                
                4,
                
                dateInput(
                  paste0(
                    "portfolio_buy_",
                    symbol
                  ),
                  "買入日期：",
                  value = buy_default,
                  min = min(dates),
                  max = max(dates),
                  format = "yyyy-mm-dd",
                  language = "zh-TW"
                )
                
              ),
              
              column(
                
                4,
                
                dateInput(
                  paste0(
                    "portfolio_sell_",
                    symbol
                  ),
                  "賣出日期：",
                  value = sell_default,
                  min = min(dates),
                  max = max(dates),
                  format = "yyyy-mm-dd",
                  language = "zh-TW"
                )
                
              ),
              
              column(
                
                4,
                
                if (
                  input$portfolio_trade_mode ==
                  "以投入金額設定"
                ) {
                  
                  numericInput(
                    paste0(
                      "portfolio_amount_",
                      symbol
                    ),
                    "配置資金（元）：",
                    value = 100000,
                    min = 0,
                    step = 10000
                  )
                  
                } else {
                  
                  numericInput(
                    paste0(
                      "portfolio_shares_",
                      symbol
                    ),
                    "持有股數：",
                    value = 1000,
                    min = 0,
                    step = TRADE_UNIT
                  )
                }
                
              )
            ),
            
            p(
              class = "control-description",
              "若輸入日期不是交易日，計算時會自動使用該股票最近的有效交易日。"
            )
            
          )
          
        }
        
      )
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 手續費函數
  # ----------------------------------------------------------
  
  brokerage_fee <- function(
    value
  ) {
    
    rate <- max(
      0,
      input$brokerage_rate
    ) / 100
    
    minimum <- max(
      0,
      input$minimum_fee
    )
    
    if (
      !is.finite(value) ||
      value <= 0
    ) {
      return(0)
    }
    
    max(
      value * rate,
      minimum
    )
    
  }
  
  
  # ----------------------------------------------------------
  # 證交稅
  # ----------------------------------------------------------
  
  sell_tax <- function(
    symbol,
    value
  ) {
    
    if (
      !is.finite(value) ||
      value <= 0
    ) {
      return(0)
    }
    
    rate <- if (
      symbol == "0050"
    ) {
      input$etf_tax_rate
    } else {
      input$stock_tax_rate
    }
    
    value * max(
      0,
      rate
    ) / 100
    
  }
  
  
  # ----------------------------------------------------------
  # 股票最近有效價格
  # ----------------------------------------------------------
  
  price_on_or_before <- function(
    symbol,
    d
  ) {
    
    x <- data() %>%
      filter(
        symbol == !!symbol,
        date <= d,
        is.finite(adjusted)
      ) %>%
      arrange(
        desc(date)
      ) %>%
      slice_head(
        n = 1
      )
    
    if (
      nrow(x) == 0
    ) {
      return(NA_real_)
    }
    
    x$adjusted[1]
  }
  
  
  # ----------------------------------------------------------
  # 投資組合交易資料
  # ----------------------------------------------------------
  
  portfolio_trades <- reactive({
    
    req(
      input$portfolio_stock
    )
    
    result <- lapply(
      
      input$portfolio_stock,
      
      function(symbol) {
        
        x <- data() %>%
          filter(
            symbol == !!symbol,
            is.finite(adjusted)
          ) %>%
          arrange(date)
        
        if (
          nrow(x) == 0
        ) {
          return(NULL)
        }
        
        dates <- unique(
          x$date
        )
        
        buy_input <- input[[
          paste0(
            "portfolio_buy_",
            symbol
          )
        ]]
        
        sell_input <- input[[
          paste0(
            "portfolio_sell_",
            symbol
          )
        ]]
        
        if (
          is.null(buy_input) ||
          is.null(sell_input)
        ) {
          return(NULL)
        }
        
        buy_date <- nearest_date(
          dates,
          buy_input
        )
        
        sell_date <- nearest_date(
          dates,
          sell_input
        )
        
        if (
          is.na(buy_date) ||
          is.na(sell_date) ||
          sell_date < buy_date
        ) {
          
          return(
            data.frame(
              股票代號 = symbol,
              股票名稱 = get_stock_name(symbol),
              狀態 = "日期設定無效",
              stringsAsFactors = FALSE
            )
          )
        }
        
        buy_price <- price_on_or_before(
          symbol,
          buy_date
        )
        
        sell_price <- price_on_or_before(
          symbol,
          sell_date
        )
        
        if (
          !is.finite(buy_price) ||
          !is.finite(sell_price)
        ) {
          return(NULL)
        }
        
        if (
          input$portfolio_trade_mode ==
          "以投入金額設定"
        ) {
          
          amount_input <- input[[
            paste0(
              "portfolio_amount_",
              symbol
            )
          ]]
          
          amount_input <- gsub(
            ",",
            "",
            amount_input
          )
          
          amount <- suppressWarnings(
            as.numeric(amount_input)
          )
          
          if (
            !is.finite(amount)
          ) {
            amount <- 0
          }
          
          amount <- max(
            0,
            amount
          )
          
          shares <- floor(
            amount /
              (
                buy_price *
                  TRADE_UNIT
              )
          ) *
            TRADE_UNIT
          
          while (
            shares > 0 &&
            (
              shares *
              buy_price +
              brokerage_fee(
                shares *
                buy_price
              )
            ) > amount
          ) {
            
            shares <-
              shares -
              TRADE_UNIT
            
          }
          
          allocation <- amount
          
        } else {
          
          shares <- max(
            0,
            floor(
              input[[
                paste0(
                  "portfolio_shares_",
                  symbol
                )
              ]] /
                TRADE_UNIT
            ) *
              TRADE_UNIT
          )
          
          allocation <-
            shares *
            buy_price +
            brokerage_fee(
              shares *
                buy_price
            )
        }
        
        buy_value <-
          shares *
          buy_price
        
        buy_fee <-
          brokerage_fee(
            buy_value
          )
        
        sell_value <-
          shares *
          sell_price
        
        sell_fee <-
          brokerage_fee(
            sell_value
          )
        
        tax <-
          sell_tax(
            symbol,
            sell_value
          )
        
        net_sell <-
          sell_value -
          sell_fee -
          tax
        
        data.frame(
          
          股票代號 = symbol,
          
          股票名稱 =
            get_stock_name(symbol),
          
          買入日期 =
            buy_date,
          
          買入價格 =
            buy_price,
          
          賣出日期 =
            sell_date,
          
          賣出價格 =
            sell_price,
          
          股數 =
            shares,
          
          配置資金 =
            allocation,
          
          買入成交金額 =
            buy_value,
          
          買入手續費 =
            buy_fee,
          
          實際投入資金 =
            buy_value +
            buy_fee,
          
          賣出成交金額 =
            sell_value,
          
          賣出手續費 =
            sell_fee,
          
          證交稅 =
            tax,
          
          賣出後所得 =
            net_sell,
          
          狀態 = ifelse(
            shares > 0,
            "有效",
            "股數為 0"
          ),
          
          stringsAsFactors =
            FALSE
          
        )
      }
    )
    
    trades <- bind_rows(
      result
    )
    
    # --------------------------------------------------------
    # 確保交易資料具有固定欄位
    # --------------------------------------------------------
    
    required_cols <- c(
      "股票代號",
      "股票名稱",
      "買入日期",
      "買入價格",
      "賣出日期",
      "賣出價格",
      "股數",
      "配置資金",
      "買入成交金額",
      "買入手續費",
      "實際投入資金",
      "賣出成交金額",
      "賣出手續費",
      "證交稅",
      "賣出後所得",
      "狀態"
    )
    
    date_cols <- c(
      "買入日期",
      "賣出日期"
    )
    
    character_cols <- c(
      "股票代號",
      "股票名稱",
      "狀態"
    )
    
    for (
      nm in setdiff(
        required_cols,
        names(trades)
      )
    ) {
      
      if (
        nm %in% date_cols
      ) {
        
        trades[[nm]] <- as.Date(
          NA
        )
        
      } else if (
        nm %in% character_cols
      ) {
        
        trades[[nm]] <- NA_character_
        
      } else {
        
        trades[[nm]] <- NA_real_
        
      }
    }
    
    trades <- trades[
      ,
      required_cols,
      drop = FALSE
    ]
    
    trades
    
  })
  
  
  output$portfolio_trade_table <- renderTable({
    
    x <- portfolio_trades()
    
    req(
      nrow(x) > 0
    )
    
    x %>%
      mutate(
        買入日期 =
          ifelse(
            is.na(買入日期),
            "NA",
            format(
              as.Date(買入日期),
              "%Y-%m-%d"
            )
          ),
        賣出日期 =
          ifelse(
            is.na(賣出日期),
            "NA",
            format(
              as.Date(賣出日期),
              "%Y-%m-%d"
            )
          ),
        買入價格 =
          fmt_price(買入價格),
        賣出價格 =
          fmt_price(賣出價格),
        股數 =
          fmt_num(股數),
        配置資金 =
          fmt_num(配置資金, 2),
        買入成交金額 =
          fmt_num(買入成交金額, 2),
        買入手續費 =
          fmt_num(買入手續費, 2),
        實際投入資金 =
          fmt_num(實際投入資金, 2),
        賣出成交金額 =
          fmt_num(賣出成交金額, 2),
        賣出手續費 =
          fmt_num(賣出手續費, 2),
        證交稅 =
          fmt_num(證交稅, 2),
        賣出後所得 =
          fmt_num(賣出後所得, 2)
      )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 投資組合每日資產價值
  # ----------------------------------------------------------
  
  portfolio_daily <- reactive({
    
    trades <- portfolio_trades() %>%
      filter(
        狀態 == "有效",
        股數 > 0,
        is.finite(買入價格),
        is.finite(賣出價格)
      )
    
    req(
      nrow(trades) > 0
    )
    
    # --------------------------------------------------------
    # 初始資金
    # --------------------------------------------------------
    
    initial_capital <- if (
      input$portfolio_trade_mode ==
      "以投入金額設定"
    ) {
      
      sum(
        trades$配置資金,
        na.rm = TRUE
      )
      
    } else {
      
      sum(
        trades$實際投入資金,
        na.rm = TRUE
      )
    }
    
    req(
      is.finite(initial_capital),
      initial_capital > 0
    )
    
    
    # --------------------------------------------------------
    # 投資組合期間
    # 第一筆買入 → 最後一筆賣出
    # --------------------------------------------------------
    
    start_date <- min(
      trades$買入日期,
      na.rm = TRUE
    )
    
    end_date <- max(
      trades$賣出日期,
      na.rm = TRUE
    )
    
    req(
      is.finite(start_date),
      is.finite(end_date),
      start_date <= end_date
    )
    
    
    # 只使用投資組合期間內的交易日
    dates <- trading_dates()[
      trading_dates() >= start_date &
        trading_dates() <= end_date
    ]
    
    req(
      length(dates) > 0
    )
    
    
    # --------------------------------------------------------
    # 每一個交易日計算
    # --------------------------------------------------------
    
    result <- lapply(
      
      dates,
      
      function(d) {
        
        # ======================================================
        # 1. 從初始資金開始
        # ======================================================
        
        cash <- initial_capital
        
        
        # ======================================================
        # 2. 扣除截至今天已經完成的買入
        # ======================================================
        
        bought <- trades[
          trades$買入日期 <= d,
          ,
          drop = FALSE
        ]
        
        if (
          nrow(bought) > 0
        ) {
          
          cash <-
            cash -
            sum(
              bought$實際投入資金,
              na.rm = TRUE
            )
          
        }
        
        
        # ======================================================
        # 3. 加回截至今天已經完成的賣出
        # ======================================================
        
        sold <- trades[
          trades$賣出日期 <= d,
          ,
          drop = FALSE
        ]
        
        if (
          nrow(sold) > 0
        ) {
          
          cash <-
            cash +
            sum(
              sold$賣出後所得,
              na.rm = TRUE
            )
          
        }
        
        
        # ======================================================
        # 4. 計算目前仍然持有的股票市值
        # ======================================================
        
        holdings <- 0
        
        active_trades <- trades[
          trades$買入日期 <= d &
            trades$賣出日期 > d,
          ,
          drop = FALSE
        ]
        
        if (
          nrow(active_trades) > 0
        ) {
          
          for (
            i in seq_len(
              nrow(active_trades)
            )
          ) {
            
            tr <- active_trades[i, ]
            
            current_price <- price_on_or_before(
              tr$股票代號,
              d
            )
            
            if (
              is.finite(current_price)
            ) {
              
              holdings <-
                holdings +
                tr$股數 *
                current_price
              
            }
          }
        }
        
        
        # ======================================================
        # 5. 投資組合總資產
        # ======================================================
        
        portfolio_value <-
          cash +
          holdings
        
        
        data.frame(
          date = d,
          cash = cash,
          holdings = holdings,
          portfolio_value = portfolio_value,
          stringsAsFactors = FALSE
        )
        
      }
      
    )
    
    
    result <- bind_rows(
      result
    )
    
    
    # --------------------------------------------------------
    # 數值安全檢查
    # --------------------------------------------------------
    
    result <- result %>%
      mutate(
        cash = ifelse(
          is.finite(cash),
          cash,
          NA_real_
        ),
        holdings = ifelse(
          is.finite(holdings),
          holdings,
          NA_real_
        ),
        portfolio_value = ifelse(
          is.finite(portfolio_value),
          portfolio_value,
          NA_real_
        )
      )
    
    
    result
    
  })
  
  
  output$portfolio_value_chart <- renderPlot({
    
    x <- portfolio_daily()
    
    req(
      input$portfolio_value_date_range
    )
    
    x <- x %>%
      filter(
        date >= as.Date(
          input$portfolio_value_date_range[1]
        ),
        date <= as.Date(
          input$portfolio_value_date_range[2]
        )
      )
    
    req(
      nrow(x) > 0
    )
    
    ggplot(
      x,
      aes(
        x = date,
        y = portfolio_value
      )
    ) +
      geom_line(
        linewidth = 0.9
      ) +
      labs(
        title = "投資組合每日資產價值",
        x = "日期",
        y = "資產價值（元）"
      ) +
      scale_y_continuous(
        labels = function(z) {
          format(
            round(z),
            big.mark = ","
          )
        }
      ) +
      c40_theme_minimal() +
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        )
      )
    
  })
  
  
  # ----------------------------------------------------------
  # 投資組合績效摘要
  # ----------------------------------------------------------
  
  portfolio_metrics <- reactive({
    
    x <- portfolio_daily()
    trades <- portfolio_trades() %>%
      filter(
        狀態 == "有效",
        股數 > 0
      )
    
    initial <- if (
      input$portfolio_trade_mode ==
      "以投入金額設定"
    ) {
      sum(
        trades$配置資金,
        na.rm = TRUE
      )
    } else {
      sum(
        trades$實際投入資金,
        na.rm = TRUE
      )
    }
    
    final <- tail(
      x$portfolio_value,
      1
    )
    
    daily_ret <- log(
      x$portfolio_value /
        lag(x$portfolio_value)
    )
    
    daily_ret <-
      daily_ret[
        is.finite(daily_ret)
      ]
    
    total_return <-
      final /
      initial - 1
    
    ann_return <-
      annualized_return(
        initial,
        final,
        nrow(x)
      )
    
    ann_vol <-
      sd(
        daily_ret,
        na.rm = TRUE
      ) *
      sqrt(
        TRADING_DAYS_PER_YEAR
      )
    
    sharpe <-
      if (
        is.finite(ann_vol) &&
        ann_vol > 0
      ) {
        mean(
          daily_ret,
          na.rm = TRUE
        ) *
          TRADING_DAYS_PER_YEAR /
          ann_vol
      } else {
        NA_real_
      }
    
    dd <- drawdown_value(
      x$portfolio_value
    )
    
    max_dd <- min(
      dd,
      na.rm = TRUE
    )
    
    list(
      initial = initial,
      final = final,
      total_return = total_return,
      annual_return = ann_return,
      annual_volatility = ann_vol,
      sharpe = sharpe,
      max_drawdown = max_dd,
      days = nrow(x)
    )
    
  })
  
  
  output$portfolio_summary <- renderTable({
    
    m <- portfolio_metrics()
    
    data.frame(
      
      指標 = c(
        "初始配置資金",
        "期末資產價值",
        "累積報酬率",
        "年化報酬率",
        "有效交易日數"
      ),
      
      數值 = c(
        
        fmt_num(
          m$initial,
          0
        ),
        
        fmt_num(
          m$final,
          2
        ),
        
        fmt_pct(
          m$total_return
        ),
        
        fmt_pct(
          m$annual_return
        ),
        
        fmt_num(
          m$days
        )
      ),
      
      stringsAsFactors = FALSE
      
    )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$portfolio_performance_metrics <- renderTable({
    
    m <- portfolio_metrics()
    
    data.frame(
      
      指標 = c(
        "年化報酬率",
        "年化波動度",
        "最大回撤",
        "夏普比率"
      ),
      
      數值 = c(
        
        fmt_pct(
          m$annual_return
        ),
        
        fmt_pct(
          m$annual_volatility,
          2,
          FALSE
        ),
        
        fmt_pct(
          m$max_drawdown
        ),
        
        ifelse(
          is.finite(m$sharpe),
          sprintf(
            "%.3f",
            m$sharpe
          ),
          "NA"
        )
      ),
      
      stringsAsFactors = FALSE
      
    )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 投資組合與 0050 比較
  # ----------------------------------------------------------
  
  portfolio_benchmark <- reactive({
    
    p <- portfolio_daily()
    
    req(
      nrow(p) > 1
    )
    
    start <- min(
      p$date
    )
    
    end <- max(
      p$date
    )
    
    b <- data() %>%
      filter(
        symbol == "0050",
        date >= start,
        date <= end,
        is.finite(adjusted)
      ) %>%
      arrange(date)
    
    req(
      nrow(b) > 1
    )
    
    p_return <-
      p$portfolio_value /
      first(p$portfolio_value) - 1
    
    b_return <-
      b$adjusted /
      first(b$adjusted) - 1
    
    p2 <- data.frame(
      date = p$date,
      portfolio_return = p_return
    )
    
    b2 <- data.frame(
      date = b$date,
      benchmark_return = b_return
    )
    
    list(
      portfolio = p2,
      benchmark = b2
    )
    
  })
  
  
  output$portfolio_benchmark_summary <- renderTable({
    
    x <- portfolio_benchmark()
    
    p <- tail(
      x$portfolio$portfolio_return,
      1
    )
    
    b <- tail(
      x$benchmark$benchmark_return,
      1
    )
    
    data.frame(
      
      指標 = c(
        "投資組合",
        "0050",
        "超額報酬"
      ),
      
      累積報酬率 = c(
        fmt_pct(p),
        fmt_pct(b),
        fmt_pct(p - b)
      ),
      
      stringsAsFactors = FALSE
      
    )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  output$portfolio_benchmark_chart <- renderPlot({
    
    x <- portfolio_benchmark()
    
    p <- x$portfolio
    b <- x$benchmark
    
    merged <- full_join(
      p,
      b,
      by = "date"
    ) %>%
      arrange(date)
    
    ggplot(
      merged,
      aes(
        x = date
      )
    ) +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed"
      ) +
      
      geom_line(
        aes(
          y = portfolio_return,
          color = "投資組合"
        ),
        linewidth = 1
      ) +
      
      geom_line(
        aes(
          y = benchmark_return,
          color = "0050"
        ),
        linewidth = 1
      ) +
      
      scale_color_manual(
        values = c(
          "投資組合" = "#226AA1",
          "0050" = "#B97825"
        )
      ) +
      
      labs(
        title = "投資組合與 0050 累積報酬比較",
        x = "日期",
        y = "累積報酬率",
        color = "比較標的"
      ) +
      
      scale_y_continuous(
        labels = function(z) {
          paste0(
            round(z * 100, 1),
            "%"
          )
        }
      ) +
      
      c40_theme_minimal() +
      
      theme(
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        legend.position = "bottom",
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        )
      )
    
  })
  
  
  # ==========================================================
  # 9. 資料明細
  # ==========================================================
  
  output$stock_table <- renderTable({
    
    x <- data()
    
    symbols <- c(
      "0050",
      stock_info$symbol
    )
    
    result <- lapply(
      symbols,
      function(s) {
        
        z <- x %>%
          filter(
            symbol == s,
            is.finite(adjusted)
          )
        
        if (
          nrow(z) == 0
        ) {
          return(NULL)
        }
        
        data.frame(
          
          股票代號 = s,
          
          股票名稱 =
            get_stock_name(s),
          
          產業 =
            get_stock_industry(s),
          
          最早日期 =
            format(
              min(z$date),
              "%Y-%m-%d"
            ),
          
          最新日期 =
            format(
              max(z$date),
              "%Y-%m-%d"
            ),
          
          有效觀測數 =
            nrow(z),
          
          stringsAsFactors =
            FALSE
          
        )
      }
    )
    
    bind_rows(
      result
    )
    
  },
  striped = FALSE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ==========================================================
  # 10. 日期同步
  # ==========================================================
  
  # ----------------------------------------------------------
  # 市場價格圖：資料更新後同步可選日期範圍
  # ----------------------------------------------------------
  
  observe({
    
    req(
      latest_date(),
      earliest_date()
    )
    
    updateDateRangeInput(
      session,
      "market_chart_date_range",
      min = earliest_date(),
      max = latest_date()
    )
    
  })
  
  
  # ----------------------------------------------------------
  # 投資組合：跟著實際交易期間同步
  # ----------------------------------------------------------
  
  observeEvent(
    portfolio_trades(),
    {
      
      trades <- portfolio_trades() %>%
        filter(
          狀態 == "有效",
          股數 > 0,
          !is.na(買入日期),
          !is.na(賣出日期)
        )
      
      if (
        nrow(trades) == 0
      ) {
        return()
      }
      
      portfolio_start <- min(
        trades$買入日期,
        na.rm = TRUE
      )
      
      portfolio_end <- max(
        trades$賣出日期,
        na.rm = TRUE
      )
      
      if (
        !is.finite(portfolio_start) ||
        !is.finite(portfolio_end) ||
        portfolio_start > portfolio_end
      ) {
        return()
      }
      
      updateDateRangeInput(
        session,
        "portfolio_value_date_range",
        start = portfolio_start,
        end = portfolio_end,
        min = earliest_date(),
        max = latest_date()
      )
      
    },
    ignoreInit = FALSE
  )
  # ============================================================
  # 第 3 版：GARCH 波動預測與 0010 組合
  # 整段貼在 server 內（位置任意，建議貼在最後）
  # 所有名稱都加 g10_ 前綴
  # ============================================================
  
  g10_pct <- function(x, d = 2, sign = TRUE) {
    ifelse(is.finite(x), sprintf(if (sign) paste0("%+.", d, "f%%") else paste0("%.", d, "f%%"), x * 100), "—")
  }
  g10_num <- function(x, d = 2) {
    ifelse(is.finite(x), sprintf(paste0("%.", d, "f"), x), "—")
  }
  
  # ----------------------------------------------------------
  # 1. 單檔 GARCH
  # ----------------------------------------------------------
  
  g10_one <- shiny::reactive({
    s <- input$g10_stock
    shiny::req(!is.null(s), nzchar(s))
    d <- as.data.frame(data())
    x <- d[d$symbol == s & !is.na(d$adjusted) & d$adjusted > 0, , drop = FALSE]
    x <- x[order(x$date), , drop = FALSE]
    shiny::req(nrow(x) > 300)
    garch_analyse_one(x$adjusted, window = as.integer(input$g10_window), horizon = 63)
  })
  
  output$g10_kpi_fvol <- shiny::renderText({
    a <- g10_one(); shiny::req(!is.null(a))
    g10_pct(a$summary$forecast_vol, 2, FALSE)
  })
  
  output$g10_kpi_rvol <- shiny::renderText({
    a <- g10_one(); shiny::req(!is.null(a))
    g10_pct(a$real_vol, 2, FALSE)
  })
  
  output$g10_kpi_ratio <- shiny::renderText({
    a <- g10_one(); shiny::req(!is.null(a))
    g10_num(a$ratio, 3)
  })
  
  output$g10_kpi_regime <- shiny::renderText({
    a <- g10_one(); shiny::req(!is.null(a))
    a$regime
  })
  
  output$g10_param_table <- shiny::renderTable({
    a <- g10_one(); shiny::req(!is.null(a))
    f <- a$fit
    data.frame(
      參數 = c("ω（常數項）", "α（ARCH 衝擊）", "β（GARCH 延續）", "α + β（持續性）", "半衰期（交易日）"),
      估計值 = c(g10_num(f$omega, 4), g10_num(f$alpha, 4), g10_num(f$beta, 4),
              g10_num(f$persistence, 4), g10_num(f$half_life, 1)),
      標準誤 = c(g10_num(f$se_omega, 4), g10_num(f$se_alpha, 4), g10_num(f$se_beta, 4), "—", "—"),
      t值 = c(g10_num(f$t_omega, 2), g10_num(f$t_alpha, 2), g10_num(f$t_beta, 2), "—", "—"),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_vol_path <- shiny::renderPlot({
    a <- g10_one(); shiny::req(!is.null(a))
    f <- a$fit
    v <- f$sigma2
    n <- length(v)
    idx <- max(1, n - 249):n
    gvol <- sqrt(v[idx] * GARCH_TD) / 100
    
    r <- a$returns
    k <- length(r)
    real <- rep(NA_real_, k)
    w <- 21
    for (i in seq(w, k)) real[i] <- sqrt(mean(r[(i - w + 1):i]^2) * GARCH_TD) / 100
    
    df <- data.frame(t = seq_along(idx), garch = gvol, real = real[idx])
    ggplot2::ggplot(df, ggplot2::aes(x = t)) +
      ggplot2::geom_line(ggplot2::aes(y = real), colour = "grey65", linewidth = 0.7) +
      ggplot2::geom_line(ggplot2::aes(y = garch), colour = "#1976d2", linewidth = 0.9) +
      ggplot2::scale_y_continuous(labels = function(z) paste0(round(z * 100), "%")) +
      ggplot2::labs(title = "GARCH 條件波動（藍）vs 21 日實現波動（灰）",
                    x = "最近 250 個交易日", y = "年化波動") +
      c40_theme_minimal() +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })
  
  output$g10_fan <- shiny::renderPlot({
    a <- g10_one(); shiny::req(!is.null(a))
    fv <- garch11_forecast(a$fit, 63)
    df <- data.frame(h = seq_along(fv), vol = sqrt(fv * GARCH_TD) / 100)
    ggplot2::ggplot(df, ggplot2::aes(x = h, y = vol)) +
      ggplot2::geom_line(colour = "#2e7d32", linewidth = 1) +
      ggplot2::geom_hline(yintercept = a$real_vol, linetype = 2, colour = "#e53935") +
      ggplot2::scale_y_continuous(labels = function(z) paste0(round(z * 100), "%")) +
      ggplot2::labs(title = "未來 63 日年化波動預測（紅虛線 = 近一年實現波動）",
                    x = "預測期（交易日）", y = "年化波動") +
      c40_theme_minimal() +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })
  
  output$g10_diag <- shiny::renderTable({
    a <- g10_one(); shiny::req(!is.null(a))
    f <- a$fit
    data.frame(
      項目 = c("樣本數", "對數概似", "AIC", "BIC", "Ljung-Box Q(10)", "Q 檢定 p 值", "收斂", "無條件年化波動", "1 日 VaR 95%", "1 日 CVaR 95%"),
      數值 = c(as.character(f$n), g10_num(f$loglik, 1), g10_num(f$aic, 1), g10_num(f$bic, 1),
             g10_num(f$lb_stat, 2), g10_num(f$lb_p, 4),
             if (isTRUE(f$converged)) "是" else "否",
             g10_pct(f$uncond_vol, 2, FALSE),
             g10_pct(a$summary$var95, 2, FALSE),
             g10_pct(a$summary$cvar95, 2, FALSE)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  # v16 單檔 GARCH：只將既有數值轉為易懂的文字，沒有更動估計與預測
  output$g16_one_summary <- shiny::renderUI({
    a <- g10_one()
    shiny::req(!is.null(a))
    ratio <- a$ratio
    if (!is.finite(ratio)) {
      return(tags$div(
        tags$p(class = "g16-insight-main", "目前無法比較預測與歷史波動"),
        tags$p(class = "g16-insight-sub", "請確認該股票有足夠的資料，以及模型是否完成估計。")
      ))
    }
    gap <- (ratio - 1) * 100
    message <- if (ratio >= 1.10) {
      paste0("預測波動比近一年歷史波動高約 ", sprintf("%.1f", gap), "%")
    } else if (ratio <= 0.90) {
      paste0("預測波動比近一年歷史波動低約 ", sprintf("%.1f", abs(gap)), "%")
    } else {
      paste0("預測波動與近一年歷史波動相近（差異約 ", sprintf("%+.1f", gap), "%）")
    }
    f <- a$fit
    fit_status <- if (isTRUE(f$converged)) {
      "模型估計已收斂。"
    } else {
      "模型估計尚未確認收斂，預測需審慎解讀。"
    }
    test_status <- if (!is.finite(f$lb_p)) {
      "殘差檢定目前沒有可用 p 值。"
    } else if (f$lb_p <= 0.05) {
      "Ljung-Box 殘差檢定顯示可能仍有未捕捉的自相關。"
    } else {
      "Ljung-Box 殘差檢定未發現顯著自相關，但不代表模型一定正確。"
    }
    tags$div(
      tags$p(class = "g16-insight-main", message),
      tags$p(class = "g16-insight-sub", paste0(fit_status, " ", test_status)),
      tags$p(class = "g16-insight-sub", "這裡預測的是波動大小，而不是未來股價漲跌方向。")
    )
  })

  # v17 單檔 GARCH 圖表解讀：完全使用現有 g10_one()、garch11_forecast()
  # 僅生成文字，未重新估計模型、也未更動原本 plotOutput 的資料定義。
  g17_reading_box <- function(title, main, sub, variant = "forecast") {
    tags$div(class = paste("g17-reading", if (identical(variant, "history")) "g17-history" else ""),
      tags$p(class = "g17-reading-title", title),
      tags$p(class = "g17-reading-line", main),
      tags$p(class = "g17-reading-line", sub)
    )
  }

  output$g17_forecast_readout <- shiny::renderUI({
    a <- g10_one(); shiny::req(!is.null(a))
    v <- sqrt(garch11_forecast(a$fit, 63) * GARCH_TD) / 100
    if (length(v) != 63L || any(!is.finite(v)) || any(v < 0)) {
      return(g17_reading_box("圖形解讀", "目前沒有足夠的預測數值可解讀。",
                              "請確認模型是否完成估計。"))
    }
    first <- v[1]; last <- v[length(v)]
    delta_pp <- 100 * (last - first)
    # 小於 0.5 個百分點視為相近，避免對極小變化過度解讀。
    if (abs(delta_pp) < 0.5) {
      trend <- sprintf("綠線從 %.1f%% 到 %.1f%%，63 日內變化不大。", first * 100, last * 100)
    } else {
      direction <- if (delta_pp < 0) "逐漸下降" else "逐漸上升"
      trend <- sprintf("綠線從 %.1f%% %s至 %.1f%%。", first * 100, direction, last * 100)
      early <- abs(v[11] - v[1])
      late <- abs(v[63] - v[53])
      if (is.finite(early) && early > 0 && is.finite(late) && late <= 0.75 * early) {
        trend <- paste0(trend, "後段變化幅度逐步放緩。")
      }
    }
    benchmark <- a$real_vol
    if (!is.finite(benchmark) || benchmark <= 0) {
      against <- "近一年歷史波動基準目前無法比較。"
    } else if (all(v >= benchmark)) {
      against <- "整段預測均高於紅色歷史基準線。"
    } else if (all(v <= benchmark)) {
      against <- "整段預測均低於紅色歷史基準線。"
    } else {
      against <- "預測曲線在這段期間跨越了紅色歷史基準線。"
    }
    g17_reading_box("讀圖重點｜預測曲線", trend,
      paste0(against, "紅虛線不是 GARCH 的長期均衡波動。"))
  })

  output$g17_history_readout <- shiny::renderUI({
    a <- g10_one(); shiny::req(!is.null(a))
    v <- as.numeric(a$fit$sigma2)
    r <- as.numeric(a$returns)
    n <- length(v); k <- length(r); window <- 21L
    if (n < 42L || k < 42L || n != k) {
      return(g17_reading_box("讀圖重點｜歷史對照", "目前歷史資料不足。",
        "需有至少 42 個有效交易日資料。", "history"))
    }
    idx <- seq.int(max(1L, n - 249L), n)
    # 與既有 g10_vol_path 使用同一套 21 日 RMS 年化估計，非標準差。
    actual <- rep(NA_real_, k)
    for (i in seq.int(window, k)) {
      actual[i] <- sqrt(mean(r[(i - window + 1L):i]^2) * GARCH_TD) / 100
    }
    actual <- actual[idx]
    fitted <- sqrt(v[idx] * GARCH_TD) / 100
    valid <- is.finite(actual) & is.finite(fitted) & actual > 0 & fitted > 0
    if (sum(valid) < 42L) {
      return(g17_reading_box("讀圖重點｜歷史對照", "可比較的歷史資料不足。",
        "模型配適與 21 日實現波動的定義不同，須謹慎對照。", "history"))
    }
    a0 <- actual[valid]; f0 <- fitted[valid]
    mid <- stats::median(a0)
    peak <- max(a0)
    high_spike <- is.finite(mid) && mid > 0 && peak >= mid * 1.5
    main <- if (high_spike) {
      sprintf("灰線曾出現較明顯的波動高峰（最高約 %.1f%%）。", peak * 100)
    } else {
      sprintf("灰線的歷史最高波動約 %.1f%%，沒有特別突出的高峰。", peak * 100)
    }
    # 比較兩條線最近 21 日與前 21 日的平均變化，避免單日雜訊。
    d_actual <- mean(tail(a0, 21L)) - mean(tail(a0, 42L)[1:21])
    d_fitted <- mean(tail(f0, 21L)) - mean(tail(f0, 42L)[1:21])
    cutoff <- 0.01  # 1 個百分點
    sub <- if (d_actual >= cutoff && d_fitted >= cutoff) {
      "最近幾週，灰線與藍線都呈上升趨勢。"
    } else if (d_actual <= -cutoff && d_fitted <= -cutoff) {
      "最近幾週，灰線與藍線都呈下降趨勢。"
    } else if (abs(d_actual) < cutoff && abs(d_fitted) < cutoff) {
      "最近幾週，兩條線的平均波動變化都不大。"
    } else {
      "最近幾週，灰線與藍線的變化沒有完全同步。"
    }
    g17_reading_box("讀圖重點｜歷史對照", main,
      paste0(sub, "這是歷史配適對照，不代表未來預測一定準確。"), "history")
  })

  # ----------------------------------------------------------
  # 2. 全成分股 GARCH 表（按鈕觸發 + 快取）
  # ----------------------------------------------------------
  
  # 全體 GARCH 與單檔各自選擇估計視窗；結果附帶「上次實際使用」的設定。
  g21_all_run_meta <- shiny::reactiveVal(NULL)
  g21_window_name <- function(n) {
    switch(as.character(n), `500` = "近 2 年", `1000` = "近 4 年",
           `1500` = "近 6 年", paste0(n, " 個交易日"))
  }

  output$g21_window_label <- shiny::renderText({
    n <- suppressWarnings(as.integer(input$g21_all_window))
    if (length(n) != 1L || !is.finite(n)) return("近 4 年")
    g21_window_name(n)
  })

  output$g21_all_status <- shiny::renderUI({
    meta <- g21_all_run_meta()
    g <- g10_store()
    if (is.null(meta)) {
      return(tags$div(class = "g21-status g21-status-empty",
        "尚未估計：請選擇歷史資料期間，再按「執行全體 GARCH 估計」。"))
    }
    chosen <- suppressWarnings(as.integer(input$g21_all_window))
    was <- g21_window_name(meta$window)
    if (length(chosen) != 1L || !is.finite(chosen) || chosen != meta$window) {
      return(tags$div(class = "g21-status g21-status-pending",
        paste0("你已更改估計期間，但圖表仍是使用「", was,
               "」資料的上一次結果；請重新按估計以套用新設定。")))
    }
    tags$div(class = "g21-status g21-status-ready",
      paste0("目前圖表使用：", was, "（最多 ", format(meta$window, big.mark = ","),
             " 筆日報酬）估計，預測未來 63 個交易日。",
             if (is.null(g)) "本次未取得有效估計結果。" else ""))
  })

  g10_store <- cached_analysis("g10_store", all_window, function() {
    chosen_window <- all_window()
    d <- as.data.frame(data())
    syms <- stock_info$symbol
    withProgress(message = "估計 GARCH(1,1)…", value = 0, {
      tbl <- p10_garch_table(
        d, syms,
        window = chosen_window,
        horizon = 63,
        progress = function(k, n, s) {
          setProgress(k / n, detail = paste0("第 ", k, " / ", n, " 檔：", s))
        }
      )
    })
    tbl
  })
  
  shiny::observeEvent(c55_run_all_count(), {
    g21_all_run_meta(list(window = all_window()))
  })

  # v20：全體預測波動排名，只需要有效預測值；歷史波動不影響股票納入。
  # 共用 v19 的既有快取與輸出 ID，避免影響其他頁面。
  g19_g_valid <- shiny::reactive({
    g <- g10_store()
    shiny::req(!is.null(g), is.data.frame(g))
    valid <- is.finite(g$forecast_vol) & g$forecast_vol > 0
    g[valid, , drop = FALSE]
  })

  g18_stat_box <- function(label, value, sub = "", tone = "neutral") {
    class_name <- paste("g18-stat", paste0("g35-tone-", tone))
    tags$div(class = class_name,
      tags$span(class = "g18-stat-label", label),
      tags$strong(class = "g18-stat-value", value),
      tags$span(class = "g18-stat-sub", sub))
  }

  output$g18_g_summary <- shiny::renderUI({
    g <- g10_store()
    if (is.null(g) || !is.data.frame(g) || !nrow(g)) {
      return(tags$div(class = "g18-placeholder", "按下「執行全體 GARCH 估計」後，這裡會顯示估計結果與波動比較。"))
    }
    x <- g19_g_valid()
    tags$div(class = "g18-stat-grid",
      g18_stat_box("有效預測股票", paste0(nrow(x), " 檔"), paste0("全體估計產生 ", nrow(g), " 筆結果；有效預測值列入排名")),
      g18_stat_box("預測年化波動中位數", if (nrow(x)) sprintf("%.1f%%", 100 * stats::median(x$forecast_vol)) else "—", "所有有效預測股票的中位數，非 0010 組合波動")
    )
  })

  output$g18_g_chart_box <- shiny::renderUI({
    g <- g10_store()
    if (is.null(g) || !is.data.frame(g)) {
      return(tags$div(class = "g18-placeholder", "估計完成後將顯示全部有效股票的預測波動單色排名圖。"))
    }
    x <- g19_g_valid()
    if (!nrow(x)) return(tags$div(class = "g18-placeholder", "目前沒有有效的 GARCH 預測波動數值，請檢查估計結果。"))
    tags$div(class = "g19-all-chart",
      plotOutput("g19_all_vol_bars", height = paste0(max(450L, nrow(x) * 32L), "px")))
  })

  output$g10_all_table <- shiny::renderTable({
    g <- g10_store()
    if (is.null(g)) return(data.frame(提示 = "請先按上方按鈕估計"))
    out <- data.frame(
      股票 = paste0(get_stock_name(g$symbol), "（", g$symbol, "）"),
      `ω` = g10_num(g$omega, 4),
      `α` = g10_num(g$alpha, 4),
      `β` = g10_num(g$beta, 4),
      `α+β` = g10_num(g$persistence, 4),
      半衰期 = g10_num(g$half_life, 1),
      預測波動 = g10_pct(g$forecast_vol, 1, FALSE),
      實現波動 = g10_pct(g$real_vol, 1, FALSE),
      比值 = g10_num(g$ratio, 2),
      狀態 = g$regime,
      check.names = FALSE, stringsAsFactors = FALSE
    )
    out[order(g$ratio), , drop = FALSE]
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$g19_all_vol_bars <- shiny::renderPlot({
    x <- g19_g_valid()
    shiny::req(nrow(x) > 0)
    x <- x[order(x$forecast_vol, decreasing = TRUE), , drop = FALSE]
    labs <- paste0(get_stock_name(x$symbol), "（", x$symbol, "）")
    d <- data.frame(label = factor(labs, levels = rev(labs)),
                    value = as.numeric(x$forecast_vol), stringsAsFactors = FALSE)
    ggplot2::ggplot(d, ggplot2::aes(x = label, y = value)) +
      ggplot2::geom_col(fill = "#62839D", width = .7) +
      ggplot2::coord_flip() +
      ggplot2::scale_y_continuous(labels = function(z) sprintf("%.0f%%", 100 * z),
                                  expand = ggplot2::expansion(mult = c(0, .20))) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", 100 * value)),
                         hjust = -0.12, size = 3.1, colour = "#3e607b") +
      ggplot2::labs(x = NULL, y = "預測年化波動率") +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(axis.text.y = ggplot2::element_text(size = 9),
                     panel.grid.major.y = ggplot2::element_blank())
  })

  # C55：年度報表按實際成交／持有年度分組；讀取 v5_server.R 的 v5_bt()。
  # 日期篩選絕不觸發 v5_backtest_v4 的再次估計。
  g18_bt_yearly <- shiny::reactive({
    r <- v5_bt()
    shiny::req(!is.null(r), is.data.frame(r$quarters), nrow(r$quarters) > 0)
    q <- r$quarters
    y <- format(as.Date(q$成交日), "%Y")
    groups <- split(q, y)
    rows <- lapply(names(groups), function(year) {
      z <- groups[[year]]
      a <- as.numeric(z$淨報酬)
      b <- as.numeric(z$基準0050)
      ok <- is.finite(a) & is.finite(b)
      c0010 <- if (length(a) && all(is.finite(a))) prod(1 + a) - 1 else NA_real_
      c0050 <- if (length(b) && all(is.finite(b))) prod(1 + b) - 1 else NA_real_
      data.frame(
        year = year,
        n = nrow(z),
        ret0010 = c0010,
        ret0050 = c0050,
        gap = c0010 - c0050,
        win = if (any(ok)) sum(a[ok] > b[ok]) else NA_integer_,
        compared = sum(ok),
        cost = sum(as.numeric(z$成本合計), na.rm = TRUE),
        stringsAsFactors = FALSE
      )
    })
    ans <- do.call(rbind, rows)
    ans[order(ans$year), , drop = FALSE]
  })

  shiny::observeEvent(v5_bt(), {
    years <- g18_bt_yearly()$year
    cur <- shiny::isolate(input$g18_bt_year)
    if (is.null(cur) || !cur %in% c("all", years)) cur <- "all"
    shiny::updateSelectInput(session, "g18_bt_year",
      choices = c("全部年度" = "all", stats::setNames(years, paste0(years, " 年"))),
      selected = cur)
  })

  g18_bt_quarters <- shiny::reactive({
    r <- v5_bt()
    shiny::req(!is.null(r), is.data.frame(r$quarters), nrow(r$quarters) > 0)
    q <- r$quarters
    y <- input$g18_bt_year
    if (!is.null(y) && y != "all") q <- q[format(as.Date(q$成交日), "%Y") == y, , drop = FALSE]
    q
  })

  g18_pct <- function(z, digits = 2L) {
    if (length(z) != 1L || !is.finite(z)) return("—")
    sprintf(paste0("%+.", digits, "f%%"), z * 100)
  }
  g19_pp <- function(z) {
    if (length(z) != 1L || !is.finite(z)) return("—")
    sprintf("%+.2f 百分點", z * 100)
  }
  g18_money <- function(z) {
    if (length(z) != 1L || !is.finite(z)) return("—")
    paste0("NT$ ", formatC(round(z), format = "d", big.mark = ","))
  }

  # v35｜季度表格的正負色彩。只接受程式計算的數值，不改動任何收益或回測公式。
  g35_tone <- function(x) {
    if (length(x) != 1L || !is.finite(x) || x == 0) return("neutral")
    if (x > 0) "positive" else "negative"
  }

  g35_color_table <- function(df, numeric_tones = list()) {
    if (!is.data.frame(df)) return(NULL)
    header_cells <- lapply(names(df), function(label) tags$th(scope = "col", label))
    header <- do.call(tags$tr, header_cells)
    body <- lapply(seq_len(nrow(df)), function(i) {
      cells <- lapply(seq_along(df), function(j) {
        key <- names(df)[j]
        colored <- key %in% names(numeric_tones)
        cls <- if (colored) paste("g35-number", paste0("g35-", g35_tone(numeric_tones[[key]][i]))) else NULL
        tags$td(class = cls, as.character(df[[j]][i]))
      })
      do.call(tags$tr, cells)
    })
    tags$table(class = "table table-striped table-bordered table-hover g35-colored-table",
      tags$thead(header), tags$tbody(body))
  }

  output$g18_bt_summary <- shiny::renderUI({
    # eventReactive 尚未執行時會 req()，先檢查按鈕次數才能顯示提示。
    if (c55_run_all_count() < 1L) {
      return(tags$div(class = "g18-placeholder", "按下「執行完整季度回測」後，這裡會顯示所選年份的績效摘要。"))
    }
    r <- v5_bt()
    if (is.null(r)) return(tags$div(class = "g18-placeholder", "本次回測無可用結果。"))
    q <- g18_bt_quarters()
    if (!nrow(q)) return(tags$div(class = "g18-placeholder", "該年度沒有已完成的回測季度。"))
    ra <- as.numeric(q$淨報酬)
    rb <- as.numeric(q$基準0050)
    valid <- is.finite(ra) & is.finite(rb)
    ret_a <- if (all(is.finite(ra))) prod(1 + ra) - 1 else NA_real_
    ret_b <- if (all(is.finite(rb))) prod(1 + rb) - 1 else NA_real_
    w <- sum(ra[valid] > rb[valid])
    n <- sum(valid)
    y <- input$g18_bt_year
    label <- if (is.null(y) || identical(y, "all")) "全部實際持有年度" else paste0(y, " 年持有季度")
    tags$div(
      tags$p(class = "g18-hint", paste0("目前查看：", label, "（", nrow(q), " 季）")),
      tags$div(class = "g18-stat-grid g19-bt-stat-grid",
        g18_stat_box("0010 期間報酬（扣成本）", g18_pct(ret_a), "季度淨報酬複利串接", tone = g35_tone(ret_a)),
        g18_stat_box("0050 同期報酬", g18_pct(ret_b), "相同回測季度比較", tone = g35_tone(ret_b)),
        g18_stat_box("勝過 0050 的季度", if (n) sprintf("%d / %d（%.0f%%）", w, n, 100 * w / n) else "—", "季度勝率，不等於累積報酬"),
        g18_stat_box("累積報酬差距", g19_pp(ret_a - ret_b), "0010 累積報酬 − 0050 累積報酬", tone = g35_tone(ret_a - ret_b)),
        g18_stat_box("累計交易成本", g18_money(sum(as.numeric(q$成本合計), na.rm = TRUE)), "所選季度的模擬交易費用")
      )
    )
  })

  output$g18_bt_year_plot <- shiny::renderPlot({
    y <- g18_bt_yearly()
    shiny::req(nrow(y) > 0)
    df <- rbind(
      data.frame(year = y$year, value = y$ret0010, series = "0010（扣成本）"),
      data.frame(year = y$year, value = y$ret0050, series = "0050"))
    df <- df[is.finite(df$value), , drop = FALSE]
    shiny::req(nrow(df) > 0)
    df$year <- factor(df$year, levels = y$year)
    ggplot2::ggplot(df, ggplot2::aes(x = year, y = value, fill = series)) +
      ggplot2::geom_hline(yintercept = 0, colour = "#a6b2bc", linewidth = 0.4) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = .74), width = .64) +
      ggplot2::scale_fill_manual(values = c("0010（扣成本）" = "#65B5F1", "0050" = "#F0AC58")) +
      ggplot2::scale_y_continuous(labels = function(x) sprintf("%+.0f%%", 100*x)) +
      ggplot2::labs(x = "實際持有年度", y = "該年度成交季度報酬", fill = NULL) +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(legend.position = "bottom", panel.grid.major.x = ggplot2::element_blank())
  })

  output$g18_bt_year_table <- shiny::renderUI({
    y <- g18_bt_yearly()
    df <- data.frame(
      實際持有年度 = y$year,
      回測季數 = y$n,
      `0010淨報酬` = vapply(y$ret0010, g18_pct, character(1)),
      `0050同期報酬` = vapply(y$ret0050, g18_pct, character(1)),
      `累積報酬差距` = vapply(y$gap, g19_pp, character(1)),
      勝過0050 = ifelse(y$compared > 0, paste0(y$win, "/", y$compared), "—"),
      交易成本 = vapply(y$cost, g18_money, character(1)),
      check.names = FALSE, stringsAsFactors = FALSE)
    tones <- list()
    tones[["0010淨報酬"]] <- y$ret0010
    tones[["0050同期報酬"]] <- y$ret0050
    tones[["累積報酬差距"]] <- y$gap
    g35_color_table(df, tones)
  })

  output$g18_bt_quarter_title <- shiny::renderText({
    y <- input$g18_bt_year
    if (is.null(y) || identical(y, "all")) "最近八季績效" else paste0(y, " 年實際持有季度績效")
  })

  output$g18_bt_quarter_table <- shiny::renderUI({
    q <- g18_bt_quarters()
    y <- input$g18_bt_year
    if (is.null(y) || identical(y, "all")) q <- utils::tail(q, 8)
    df <- data.frame(
      評分日 = format(as.Date(q$評分日), "%Y-%m-%d"),
      成交日 = format(as.Date(q$成交日), "%Y-%m-%d"),
      出場日 = format(as.Date(q$出場日), "%Y-%m-%d"),
      `0010淨報酬` = vapply(q$淨報酬, g18_pct, character(1)),
      `0050同期報酬` = vapply(q$基準0050, g18_pct, character(1)),
      超額 = vapply(q$淨報酬 - q$基準0050, g18_pct, character(1)),
      跨年 = ifelse(format(as.Date(q$成交日), "%Y") != format(as.Date(q$出場日), "%Y"), "是", "否"),
      check.names = FALSE, stringsAsFactors = FALSE)
    tones <- list()
    tones[["0010淨報酬"]] <- as.numeric(q$淨報酬)
    tones[["0050同期報酬"]] <- as.numeric(q$基準0050)
    tones[["超額"]] <- as.numeric(q$淨報酬 - q$基準0050)
    g35_color_table(df, tones)
  })

  # ----------------------------------------------------------
  # 3. 0010 組合
  # ----------------------------------------------------------
  
  # 共用的寬表（報酬、價格、EWMA 波動），只建一次
  g10_mats <- shiny::reactive({
    d <- as.data.frame(data())
    d <- d[d$symbol %in% c("0050", stock_info$symbol), , drop = FALSE]
    d <- d[!is.na(d$adjusted) & d$adjusted > 0, , drop = FALSE]
    d <- d[order(d$date), , drop = FALSE]
    
    wide <- as.data.frame(tidyr::pivot_wider(d[, c("date", "symbol", "log_return")],
                                             names_from = symbol, values_from = log_return))
    widep <- as.data.frame(tidyr::pivot_wider(d[, c("date", "symbol", "adjusted")],
                                              names_from = symbol, values_from = adjusted))
    shiny::req(nrow(wide) > 300, nrow(wide) == nrow(widep))
    
    dates <- as.Date(wide$date)
    m <- as.matrix(wide[, -1, drop = FALSE]); rownames(m) <- as.character(dates)
    pm <- as.matrix(widep[, -1, drop = FALSE]); rownames(pm) <- as.character(dates)
    storage.mode(m) <- "double"; storage.mode(pm) <- "double"
    
    list(dates = dates, m = m, pm = pm, vol = p10_vol_matrix(m))
  })
  
  g10_scores <- shiny::reactive({
    mt <- g10_mats()
    vol <- mt$vol
    
    # 若已估計 GARCH，用最新一期的 GARCH 預測波動取代最後一列
    g <- g10_store()
    if (!is.null(g) && nrow(g) > 0) {
      idx <- match(colnames(mt$m), g$symbol)
      fv <- g$forecast_vol[idx]
      ok <- is.finite(fv)
      if (any(ok)) vol[nrow(vol), ok] <- fv[ok]
    }
    
    sc <- p10_matrix_scores(mt$m, vol, preset = input$g10_preset)
    shiny::req(!is.null(sc), nrow(sc) > 0)
    sc <- sc[sc$symbol != "0050", , drop = FALSE]
    sc[order(-sc$p10_score), , drop = FALSE]
  })
  
  g10_pick <- shiny::reactive({
    t <- g10_scores()
    sel <- p10_select(t, 10)
    w <- p10_weights(sel, scheme = input$g10_scheme, cap = input$g10_cap)
    list(sel = sel, w = w)
  })
  
  output$g10_weights <- shiny::renderTable({
    p <- g10_pick()
    sel <- p$sel
    w <- p$w
    cap <- as.numeric(input$g10_capital)
    amt <- as.numeric(w) * cap
    data.frame(
      排名 = seq_len(nrow(sel)),
      股票 = paste0(sel$name, "（", sel$symbol, "）"),
      `0010 分數` = g10_num(sel$p10_score, 1),
      Growth = g10_num(sel$growth_score, 1),
      Risk = g10_num(sel$risk_score, 1),
      Stability = g10_num(sel$stability_score, 1),
      GARCH = g10_num(sel$garch_score, 1),
      預測波動 = g10_pct(sel$forecast_vol, 1, FALSE),
      權重 = paste0(round(as.numeric(w) * 100, 1), "%"),
      金額 = formatC(round(amt), format = "d", big.mark = ","),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_cost <- shiny::renderTable({
    p <- g10_pick()
    cap <- as.numeric(input$g10_capital)
    amt <- as.numeric(p$w) * cap
    
    buy_fee <- sum(pmax(P10_COST$min_fee, amt * P10_COST$fee))
    buy_slip <- sum(amt * P10_COST$slip)
    sell_fee <- sum(pmax(P10_COST$min_fee, amt * P10_COST$fee))
    sell_tax <- sum(amt * P10_COST$tax)
    sell_slip <- sum(amt * P10_COST$slip)
    
    out <- data.frame(
      項目 = c("買進手續費", "買進滑價", "賣出手續費", "證交稅（賣出）", "賣出滑價",
             "建倉成本合計", "假設全數賣出之總成本", "佔投入金額（%）"),
      金額 = c(buy_fee, buy_slip, sell_fee, sell_tax, sell_slip,
             buy_fee + buy_slip,
             buy_fee + buy_slip + sell_fee + sell_tax + sell_slip,
             (buy_fee + buy_slip + sell_fee + sell_tax + sell_slip) / cap * 100),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    out$金額 <- ifelse(out$項目 == "佔投入金額（%）",
                     paste0(sprintf("%.2f", out$金額), "%"),
                     formatC(round(out$金額), format = "d", big.mark = ","))
    out
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_next_date <- shiny::renderUI({
    d <- as.data.frame(data())
    nd <- p10_next_rebalance(max(d$date, na.rm = TRUE))
    div(class = "time-info",
        strong("下一次再平衡日："), format(nd, "%Y-%m-%d"),
        "（每季一次；評分使用當日以前資料，持有 63 個交易日）")
  })
  
  # ----------------------------------------------------------
  # 3-1. 持有追蹤（以上一期季末名單為基準）
  # ----------------------------------------------------------
  
  g10_track_data <- shiny::reactive({
    tryCatch({
      mt <- g10_mats()
      dates <- mt$dates
      m <- mt$m
      pm <- mt$pm
      
      # 最近一個「已結束」的季末：必須排除資料最後一天所屬的本季，
      # 否則買進日 = 今天，每檔報酬永遠是 0，而且會跟現在的名單完全一樣。
      key <- paste0(format(dates, "%Y"), "Q", ceiling(as.integer(format(dates, "%m")) / 3))
      lastq <- sort(as.integer(tapply(seq_along(dates), key, max)))
      idx_all <- sort(as.integer(lastq))
      idx_all <- idx_all[idx_all < nrow(m)]
      if (!length(idx_all)) stop("資料裡找不到已結束的季度")
      
      i <- if (length(lastq) >= 2) lastq[length(lastq) - 1] else lastq[1]
      if (i < 300) stop("最近季末之前的交易日不足 300 天")
      
      sub <- m[1:i, , drop = FALSE]
      vs <- mt$vol[1:i, , drop = FALSE]
      
      sc <- p10_matrix_scores(sub, vs, preset = input$g10_preset)
      if (is.null(sc) || !nrow(sc)) stop("該季無法計算分數（樣本不足）")
      sc <- sc[sc$symbol != "0050", , drop = FALSE]
      sc <- sc[is.finite(sc$p10_score), , drop = FALSE]
      if (nrow(sc) < 3) stop("有效分數不足 3 檔")
      
      sel <- utils::head(sc[order(-sc$p10_score), , drop = FALSE], 10)
      ww <- p10_weights(sel, scheme = input$g10_scheme, cap = input$g10_cap)
      
      buy <- unname(pm[i, sel$symbol]); names(buy) <- sel$symbol
      now <- unname(pm[nrow(pm), sel$symbol]); names(now) <- sel$symbol
      for (k in seq_along(now)) {
        if (!is.finite(now[k])) {
          col <- pm[, sel$symbol[k]]
          jj <- suppressWarnings(max(which(is.finite(col))))
          if (is.finite(jj)) now[k] <- col[jj]
        }
      }
      ret <- now / buy - 1
      
      list(ok = TRUE, date = dates[i], sel = sel, w = ww,
           buy = buy, now = now, ret = ret,
           i = i, nrow_m = nrow(m), n_scored = nrow(sc))
    }, error = function(e) {
      list(ok = FALSE, msg = conditionMessage(e))
    })
  })
  
  g10_cmp <- shiny::reactive({
    t <- g10_track_data()
    if (!isTRUE(t$ok)) return(NULL)
    p <- tryCatch(g10_pick(), error = function(e) NULL)
    if (is.null(p) || is.null(p$w) || !length(p$w)) return(NULL)
    
    prev <- names(t$w)
    cur <- names(p$w)
    
    drift <- t$w * (1 + t$ret[names(t$w)])
    drift[!is.finite(drift)] <- 0
    if (sum(drift) > 0) drift <- drift / sum(drift)
    
    all_sym <- union(prev, cur)
    a <- ifelse(all_sym %in% names(drift), drift[all_sym], 0)
    b <- ifelse(all_sym %in% names(p$w), p$w[all_sym], 0)
    
    list(new = setdiff(cur, prev), hold = intersect(cur, prev), drop = setdiff(prev, cur),
         turnover = sum(abs(b - a), na.rm = TRUE) / 2)
  })
  
  output$g10_n_new <- shiny::renderText({
    c <- g10_cmp(); if (is.null(c)) return("—"); paste0(length(c$new), " 檔")
  })
  
  output$g10_n_hold <- shiny::renderText({
    c <- g10_cmp(); if (is.null(c)) return("—"); paste0(length(c$hold), " 檔")
  })
  
  output$g10_n_drop <- shiny::renderText({
    c <- g10_cmp(); if (is.null(c)) return("—"); paste0(length(c$drop), " 檔")
  })
  
  output$g10_turnover_est <- shiny::renderText({
    c <- g10_cmp(); if (is.null(c)) return("—"); paste0(round(c$turnover * 100, 1), "%")
  })
  
  output$g10_track <- shiny::renderTable({
    t <- g10_track_data()
    if (!isTRUE(t$ok)) return(data.frame(說明 = t$msg, check.names = FALSE))
    
    g <- g10_store()
    fv <- NULL
    if (!is.null(g)) fv <- g$forecast_vol[match(t$sel$symbol, g$symbol)]
    if (is.null(fv) || all(!is.finite(fv))) fv <- t$sel$forecast_vol
    bad <- !is.finite(fv)
    fv[bad] <- t$sel$forecast_vol[bad]
    
    h <- 21
    s <- fv / sqrt(252) * sqrt(h)
    stop_px <- t$buy * (1 - input$g10_k_stop * s)
    take_px <- t$buy * (1 + input$g10_k_take * s)
    
    status <- ifelse(t$now <= stop_px, "已觸停損",
                     ifelse(t$now >= take_px, "已觸停利", "持有中"))
    status[is.na(status)] <- "—"
    
    data.frame(
      股票 = paste0(get_stock_name(t$sel$symbol), "（", t$sel$symbol, "）"),
      權重 = paste0(round(as.numeric(t$w) * 100, 1), "%"),
      買進價 = ifelse(is.finite(t$buy), sprintf("%.2f", t$buy), "—"),
      現價 = ifelse(is.finite(t$now), sprintf("%.2f", t$now), "—"),
      報酬 = g10_pct(t$ret, 2),
      停損價 = ifelse(is.finite(stop_px), sprintf("%.2f", stop_px), "—"),
      停利價 = ifelse(is.finite(take_px), sprintf("%.2f", take_px), "—"),
      狀態 = status,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_track_note <- shiny::renderUI({
    t <- g10_track_data()
    if (!isTRUE(t$ok)) {
      return(div(class = "warning-note",
                 strong("無法計算持有追蹤："), t$msg))
    }
    g <- g10_store()
    src <- if (is.null(g)) "EWMA（尚未估計 GARCH）" else "GARCH（最新一期）"
    div(class = "time-info",
        strong("基準日："), format(t$date, "%Y-%m-%d"),
        "｜波動估計：", src,
        "｜資料截止：", format(max(g10_mats()$dates), "%Y-%m-%d"),
        "｜季末索引 ", t$i, " / ", t$nrow_m, " 日，有效評分 ", t$n_scored, " 檔")
  })
  
  # ----------------------------------------------------------
  # 4. 季度再平衡回測
  # ----------------------------------------------------------
  
  g10_bt <- shiny::eventReactive(c55_run_all_count(), {
    d <- as.data.frame(data())
    d <- d[d$symbol %in% c("0050", stock_info$symbol) & is.finite(d$log_return), , drop = FALSE]
    d <- d[order(d$date), , drop = FALSE]
    
    wide <- as.data.frame(
      tidyr::pivot_wider(d[, c("date", "symbol", "log_return")],
                         names_from = symbol, values_from = log_return)
    )
    shiny::req(ncol(wide) >= 20)
    
    dates <- as.Date(wide$date)
    m <- as.matrix(wide[, -1, drop = FALSE])
    rownames(m) <- as.character(dates)
    storage.mode(m) <- "double"
    
    vol <- p10_vol_matrix(m)
    
    key <- paste0(format(dates, "%Y"), "Q", ceiling(as.integer(format(dates, "%m")) / 3))
    last_idx <- tapply(seq_along(dates), key, max)
    idx <- sort(as.integer(last_idx))
    idx <- idx[idx > 800 & idx < (length(dates) - 63)]
    shiny::req(length(idx) >= 4)
    
    withProgress(message = "季度回測中…", value = 0, {
      p10_backtest(
        m, vol, idx,
        hold = 63, n = 10,
        preset = input$g10_preset,
        scheme = input$g10_scheme,
        cap = input$g10_cap,
        progress = function(k, n, s) {
          setProgress(k / n, detail = paste0("第 ", k, " / ", n, " 季"))
        }
      )
    })
  },ignoreInit=TRUE)
  
  output$g10_bt_stats <- shiny::renderTable({
    r <- g10_bt()
    shiny::req(!is.null(r))
    s <- r$stats
    data.frame(
      指標 = c("回測季數", "累積報酬（扣成本）", "年化報酬", "年化波動", "Sharpe", "最大回撤",
             "季勝率（vs 0050）", "平均換手率", "累計成本", "0050 同期累積報酬"),
      數值 = c(as.character(s$n_periods),
             g10_pct(s$cum_ret), g10_pct(s$ann_ret), g10_pct(s$ann_vol, 2, FALSE),
             g10_num(s$sharpe, 2), g10_pct(s$mdd),
             paste0(round(s$win_vs_bench * 100, 1), "%"),
             paste0(round(s$avg_turnover * 100, 1), "%"),
             g10_pct(s$total_cost, 2, FALSE),
             g10_pct(s$bench_cum)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_bt_curve <- shiny::renderPlot({
    r <- g10_bt()
    shiny::req(!is.null(r))
    q <- r$quarters
    df <- rbind(
      data.frame(date = q$date, value = q$equity, series = "0010（扣成本）"),
      data.frame(date = q$date, value = q$equity_0050, series = "0050")
    )
    ggplot2::ggplot(df, ggplot2::aes(x = date, y = value, colour = series)) +
      ggplot2::geom_line(linewidth = 1, linetype = "solid") +
      ggplot2::labs(title = "季度再平衡淨值曲線", x = NULL, y = "淨值（起始 = 1）", colour = NULL) +
      c40_theme_minimal() +
      ggplot2::theme(legend.position = "bottom",
                     plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"))
  })
  
  output$g10_bt_quarters <- shiny::renderTable({
    r <- g10_bt()
    shiny::req(!is.null(r))
    q <- r$quarters
    data.frame(
      評分日 = format(q$date, "%Y-%m-%d"),
      換手率 = paste0(round(q$turnover * 100, 1), "%"),
      成本 = g10_pct(q$cost_rate, 2, FALSE),
      毛報酬 = g10_pct(q$gross, 2),
      淨報酬 = g10_pct(q$net, 2),
      `0050` = g10_pct(q$bench, 2),
      持股 = q$top,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  # ============================================================
  # v10：0010 組合頁呈現用統計摘要與配置圖（只讀 v4_sel/v4_w）
  # ============================================================
  output$g10_v10_count <- shiny::renderText({
    paste0(nrow(v4_sel()), " 檔")
  })

  g10_v10_display <- shiny::reactive({
    snap <- c55_weight_snapshot()
    s <- snap$sel
    w <- snap$w
    shiny::req(nrow(s) > 0, length(w) > 0)
    x <- data.frame(
      symbol = as.character(s$symbol),
      name = as.character(s$name),
      mom = as.numeric(s$mom_score),
      risk = as.numeric(s$risk_score),
      score = as.numeric(s$p10_smooth),
      weight = as.numeric(w[s$symbol]),
      stringsAsFactors = FALSE
    )
    shiny::req(all(is.finite(x$weight)))
    x
  })

  output$g10_v10_mom <- shiny::renderText({
    d <- g10_v10_display()
    sprintf("%.1f / 100", stats::weighted.mean(d$mom, d$weight, na.rm = TRUE))
  })

  output$g10_v10_risk <- shiny::renderText({
    d <- g10_v10_display()
    sprintf("%.1f / 100", stats::weighted.mean(d$risk, d$weight, na.rm = TRUE))
  })

  output$g10_v10_maxw <- shiny::renderText({
    sprintf("%.1f%%", 100 * max(g10_v10_display()$weight))
  })

  output$g10_v10_simple_table <- shiny::renderTable({
    d <- g10_v10_display()
    data.frame(
      股票 = paste0(d$name, "（", d$symbol, "）"),
      `動能分` = sprintf("%.1f", d$mom),
      `風險分` = sprintf("%.1f", d$risk),
      `綜合分` = sprintf("%.1f", d$score),
      `權重` = sprintf("%.1f%%", d$weight * 100),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  # v11：用真實選股與資金權重產生可直接辨識的持股長條（只改呈現）
  output$g10_v11_weight_bars <- shiny::renderUI({
    d <- tryCatch(g10_v10_display(), error = function(e) NULL)
    if (is.null(d) || !nrow(d)) {
      return(shiny::div(class = "g10-v11-subnote",
        "目前無法取得持股資料。請確認已載入股票資料並完成 0010 選股評分。"))
    }
    d <- d[is.finite(d$weight) & d$weight >= 0, , drop = FALSE]
    if (!nrow(d)) {
      return(shiny::div(class = "g10-v11-subnote", "尚無有效的持股配置權重。"))
    }
    d <- d[order(-d$weight, d$symbol), , drop = FALSE]
    cap <- suppressWarnings(as.numeric(input$g10_cap))
    if (!length(cap) || !is.finite(cap)) cap <- 0.20
    upper <- max(cap, d$weight, 0.10, na.rm = TRUE)
    rows <- lapply(seq_len(nrow(d)), function(i) {
      nm <- as.character(d$name[i])
      if (is.na(nm) || !nzchar(trimws(nm))) nm <- as.character(d$symbol[i])
      label <- paste0(nm, "（", d$symbol[i], "）")
      pct <- sprintf("%.1f%%", 100 * d$weight[i])
      bar_width <- max(0, min(100, 100 * d$weight[i] / upper))
      shiny::div(class = "g10-v11-row",
        shiny::span(class = "g10-v11-name", label),
        shiny::div(class = "g10-v11-track",
          shiny::div(class = "g10-v11-fill", style = sprintf("width:%.2f%%;", bar_width))),
        shiny::strong(class = "g10-v11-value", pct))
    })
    do.call(shiny::tagList, rows)
  })

  output$g10_v10_weight_plot <- shiny::renderPlot({
    d <- g10_v10_display()
    d <- d[is.finite(d$weight) & d$weight >= 0, , drop = FALSE]
    shiny::req(nrow(d) > 0)
    d$label <- paste0(d$name, "（", d$symbol, "）")
    d <- d[order(d$weight), , drop = FALSE]
    d$label <- factor(d$label, levels = unique(d$label))
    ggplot2::ggplot(d, ggplot2::aes(x = label, y = weight)) +
      ggplot2::geom_col(fill = "#5d90c4", width = 0.68) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", weight * 100)),
                         hjust = -0.15, size = 3.5, color = "#3f607b") +
      ggplot2::coord_flip(clip = "off") +
      ggplot2::scale_y_continuous(
        labels = function(v) paste0(round(v * 100), "%"),
        expand = ggplot2::expansion(mult = c(0, 0.22))) +
      ggplot2::labs(x = NULL, y = "資金權重") +
      c40_theme_minimal(base_size = 12) +
      ggplot2::theme(
        panel.grid.major.y = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_text(color = "#45617a", size = 10),
        axis.text.x = ggplot2::element_text(color = "#8295a8"),
        axis.title.x = ggplot2::element_text(color = "#72869a"),
        plot.margin = ggplot2::margin(6, 26, 6, 6))
  })

  # ============================================================
  # v4 覆寫：0010 組合頁改接「動能分 + 風險穩定分」
  # ============================================================
  
  v4_w <- shiny::reactive({
    s <- v4_sel()
    shiny::req(nrow(s) > 0)
    cap <- input$g10_cap
    if (is.null(cap) || !is.finite(cap)) cap <- 0.20
    sch <- input$g10_scheme
    if (is.null(sch)) sch <- "inv_vol"
    v4_weights(s, scheme = sch, cap = cap)
  })
  
  g10_track_v4 <- shiny::reactive({
    d <- as.data.frame(data())
    reb <- v4_reb()
    shiny::req(!is.null(reb), !is.na(reb$date))
    
    t <- v4_score_table(d[d$date <= reb$date, , drop = FALSE])
    shiny::req(!is.null(t), nrow(t) >= 3)
    
    pm <- v4_pm()
    sel <- v4_pick(t, 10)
    sel <- sel[sel$symbol %in% colnames(pm), , drop = FALSE]
    shiny::req(nrow(sel) >= 3)
    
    # v14：與上方本期資金配置共用權重方式及單檔上限。
    # 只同步「配置方法」，不把本期新名單套用到上一季持有追蹤。
    scheme <- input$g10_scheme
    if (is.null(scheme) || !scheme %in% c("inv_vol", "equal", "score")) scheme <- "inv_vol"
    wt_cap <- suppressWarnings(as.numeric(input$g10_cap))
    if (length(wt_cap) != 1L || !is.finite(wt_cap)) wt_cap <- 0.20
    w <- v4_weights(sel, scheme = scheme, cap = wt_cap)
    i <- reb$idx
    buy <- unname(pm[i, sel$symbol]); names(buy) <- sel$symbol
    now <- unname(pm[nrow(pm), sel$symbol]); names(now) <- sel$symbol
    for (k in seq_along(now)) {
      if (!is.finite(now[k])) {
        col <- pm[, sel$symbol[k]]
        idx <- suppressWarnings(max(which(is.finite(col))))
        if (is.finite(idx)) now[k] <- col[idx]
      }
    }
    list(date = reb$date, sel = sel, w = w, buy = buy, now = now,
         ret = now / buy - 1)
  })
  
  # v14：同一上季持股清單，依各種配置方式計算買進持有的單期試算。
  # 調整後股價試算；不扣交易成本、不執行停損、不取代正式季度策略回測。
  g10_v14_money <- function(x, signed = FALSE) {
    if (length(x) != 1L || !is.finite(x)) return("資料不足")
    val <- paste0("NT$ ", formatC(round(abs(x)), format = "d", big.mark = ","))
    if (!signed) return(val)
    paste0(if (x >= 0) "+" else "−", val)
  }

  g10_v14_pct <- function(x, signed = TRUE) {
    if (length(x) != 1L || !is.finite(x)) return("資料不足")
    sprintf(if (signed) "%+.2f%%" else "%.2f%%", x * 100)
  }

  g10_v14_financial <- function(track, weights, capital) {
    capital <- suppressWarnings(as.numeric(capital))
    if (length(capital) != 1L || !is.finite(capital) || capital <= 0) return(NULL)
    symbols <- as.character(track$sel$symbol)
    w <- as.numeric(weights[symbols])
    b <- as.numeric(track$buy[symbols])
    p <- as.numeric(track$now[symbols])
    if (length(w) != length(symbols) || any(!is.finite(w)) ||
        any(w < 0) || sum(w) <= 0 ||
        any(!is.finite(b)) || any(!is.finite(p)) ||
        any(b <= 0) || any(p <= 0)) return(NULL)
    w <- w / sum(w)
    r <- p / b - 1
    initial <- capital * w
    current <- initial * (1 + r)
    total <- sum(current)
    if (!is.finite(total) || total <= 0) return(NULL)
    list(w = w, r = r, initial = initial, current = current,
         profit = current - initial, total = total,
         total_profit = total - capital, total_return = total / capital - 1,
         current_w = current / total, capital = capital)
  }

  g10_v14_track_summary <- shiny::reactive({
    t <- g10_track_v4()
    g10_v14_financial(t, t$w, input$g10_capital)
  })

  output$g10_v14_track_period <- shiny::renderUI({
    t <- g10_track_v4()
    dates <- as.Date(rownames(v4_pm()))
    end <- max(dates, na.rm = TRUE)
    scheme <- switch(input$g10_scheme,
      inv_vol = "波動度反比", equal = "等權重", score = "分數加權", "波動度反比")
    shiny::div(class = "g10-v14-period",
      paste0("試算區間：", as.character(t$date), " ～ ", as.character(end)),
      "｜上季持股 ", nrow(t$sel), " 檔｜目前配置：", scheme,
      "｜單檔上限：", sprintf("%.0f%%", 100 * (if (is.null(input$g10_cap) || !is.finite(input$g10_cap)) 0.20 else input$g10_cap)))
  })

  output$g10_v14_track_return <- shiny::renderUI({
    z <- g10_v14_track_summary()
    if (is.null(z)) return(shiny::span("資料不足"))
    shiny::span(class = if (z$total_return >= 0) "g10-v14-positive" else "g10-v14-negative",
                g10_v14_pct(z$total_return))
  })
  output$g10_v14_track_profit <- shiny::renderUI({
    z <- g10_v14_track_summary()
    if (is.null(z)) return(shiny::span("資料不足"))
    shiny::span(class = if (z$total_profit >= 0) "g10-v14-positive" else "g10-v14-negative",
                g10_v14_money(z$total_profit, signed = TRUE))
  })
  output$g10_v14_track_value <- shiny::renderUI({
    z <- g10_v14_track_summary()
    shiny::span(if (is.null(z)) "資料不足" else g10_v14_money(z$total))
  })

  output$g10_v14_track_compare <- shiny::renderTable({
    t <- g10_track_v4()
    capital <- input$g10_capital
    cap <- suppressWarnings(as.numeric(input$g10_cap))
    if (length(cap) != 1L || !is.finite(cap)) cap <- 0.20
    options <- c(inv_vol = "波動度反比", equal = "等權重", score = "分數加權")
    current <- input$g10_scheme
    rows <- lapply(names(options), function(scheme) {
      weights <- v4_weights(t$sel, scheme = scheme, cap = cap)
      z <- g10_v14_financial(t, weights, capital)
      data.frame(
        配置方式 = paste0(options[[scheme]], if (identical(scheme, current)) "（目前）" else ""),
        最大起始權重 = if (is.null(z)) "—" else g10_v14_pct(max(z$w), signed = FALSE),
        組合累積報酬 = if (is.null(z)) "資料不足" else g10_v14_pct(z$total_return),
        模擬總損益 = if (is.null(z)) "資料不足" else g10_v14_money(z$total_profit, TRUE),
        目前模擬市值 = if (is.null(z)) "資料不足" else g10_v14_money(z$total),
        check.names = FALSE, stringsAsFactors = FALSE)
    })
    do.call(rbind, rows)
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  g10_cmp_v4 <- shiny::reactive({
    tr <- g10_track_v4()
    cur <- v4_sel()
    cw <- v4_w()
    
    prev <- names(tr$w)
    now <- names(cw)
    drift <- tr$w * (1 + tr$ret[names(tr$w)])
    drift[!is.finite(drift)] <- 0
    if (sum(drift) > 0) drift <- drift / sum(drift)
    
    all_sym <- union(prev, now)
    a <- ifelse(all_sym %in% names(drift), drift[all_sym], 0)
    b <- ifelse(all_sym %in% names(cw), cw[all_sym], 0)
    
    list(new = setdiff(now, prev), hold = intersect(now, prev),
         drop = setdiff(prev, now),
         turnover = sum(abs(b - a), na.rm = TRUE) / 2)
  })
  
  output$g10_n_new <- shiny::renderText({
    paste0(length(g10_cmp_v4()$new), " 檔")
  })
  
  output$g10_n_hold <- shiny::renderText({
    paste0(length(g10_cmp_v4()$hold), " 檔")
  })
  
  output$g10_n_drop <- shiny::renderText({
    paste0(length(g10_cmp_v4()$drop), " 檔")
  })
  
  output$g10_turnover_est <- shiny::renderText({
    paste0(round(g10_cmp_v4()$turnover * 100, 1), "%")
  })

  c55_weight_snapshot <- shiny::reactive({
    mode <- input$g10_weight_view
    if(is.null(mode)) mode <- "latest_recommendation"
    live_sel <- v4_sel()
    live_w <- v4_w()
    d <- as.data.frame(data());d$date<-as.Date(d$date)
    market_dates <- sort(unique(d$date[d$symbol=="0050" & is.finite(d$adjusted)&d$adjusted>0]))
    asof <- max(market_dates)
    official <- NULL
    bt <- tryCatch(v5_bt(),error=function(e)NULL)
    if(!is.null(bt) && !is.null(bt$ongoing) && length(bt$ongoing$初始權重)) {
      official <- list(date=as.Date(bt$ongoing$成交日), asof=as.Date(bt$ongoing$截至日期),
        score=bt$ongoing$評分表,weights=bt$ongoing$初始權重,
        label="正式季度回測的當季建倉")
    }
    if(identical(mode,"latest_recommendation")) {
      sel <- live_sel; w <- live_w; view_date <- asof
      label <- "今日最新建議權重（依最近有效收盤重算，不代表已建倉）"
      is_suggestion <- TRUE
    } else if(is.null(official)) {
      sel<-live_sel;w<-stats::setNames(rep(NA_real_,length(live_w)),names(live_w));view_date<-asof
      label<-if(identical(mode,"actual_holdings"))"今日實際持倉（正式季度持倉尚未就緒）" else "季初目標權重（正式季度持倉尚未就緒）"
      is_suggestion<-FALSE
    } else {
      sel <- official$score[match(names(official$weights),official$score$symbol),,drop=FALSE]
      w <- official$weights; view_date <- official$date
      label <- official$label; is_suggestion <- FALSE
    }
    price_at <- function(sym,day,max_gap) {
      z<-d[d$symbol==sym & d$date<=as.Date(day) & is.finite(d$adjusted)&d$adjusted>0,,drop=FALSE]
      if(!nrow(z)) return(NA_real_)
      z <- z[order(z$date),,drop=FALSE]
      age <- findInterval(day, market_dates) - findInterval(tail(z$date,1L), market_dates)
      if (age > max_gap) return(NA_real_)
      tail(z$adjusted,1L)
    }
    target <- actual <- w
    current_date <- asof
    if(!is.null(official)) {
      target <- official$weights
      current_date <- official$asof
      entry_px <- vapply(names(target),price_at,numeric(1),day=official$date,max_gap=0L)
      current_px <- vapply(names(target),price_at,numeric(1),day=current_date,max_gap=2L)
      value <- target*current_px/entry_px
      actual <- if(all(is.finite(value))&&sum(value)>0) value/sum(value) else rep(NA_real_,length(target))
      names(actual)<-names(target)
    }
    chosen_w <- if(is_suggestion) live_w else if(identical(mode,"actual_holdings")) actual else target
    chosen_syms <- names(chosen_w)
    if(is_suggestion) chosen_sel <- live_sel else chosen_sel <- sel
    chosen_sel <- chosen_sel[match(chosen_syms,chosen_sel$symbol),,drop=FALSE]
     list(mode=mode,sel=chosen_sel,w=chosen_w,date=view_date,asof=asof,
      label=label,official=official,target=target,actual=actual,
      current_date=current_date,suggestion=live_w,suggestion_symbols=names(live_w))
  })

  output$g10_weight_view_meta <- shiny::renderUI({
    z<-c55_weight_snapshot()
    if(is.null(z$official)) return(tags$div(class="time-info",
      paste0(z$label,"｜資料截止日 ",z$asof,"。現金部位另列；正式季度持倉尚未就緒時不以建議權重冒充實際持倉。")))
    old<-names(z$target);new<-names(z$suggestion)
    tags$div(class="time-info",
      paste0(z$label,"｜季初建倉 ",z$official$date,"｜正式持倉估值截至 ",z$current_date,"｜建議資料截至 ",z$asof,
       "｜季初目標／當日實際權重差為股價自然漂移；未執行再平衡。",
       "｜最新建議相對正式持倉：保留 ",length(intersect(old,new)),
       " 檔、新增 ",length(setdiff(new,old))," 檔、剔除 ",length(setdiff(old,new))," 檔。"))
  })

  g10_rebalance_compare <- shiny::reactive({
    r<-tryCatch(v5_bt(),error=function(e)NULL)
    if(is.null(r)||is.null(r$ongoing)||is.null(r$quarters)||!nrow(r$quarters))
      return(list(ok=FALSE,message="當季正式持倉尚未完成建立；比較只會從有效的正式成交日起開始。"))
    latest<-r$ongoing
    official_w<-latest$初始權重
    score<-latest$評分表
    if(!length(official_w)||is.null(score))
      return(list(ok=FALSE,message="缺少當季正式持倉權重或歷史評分資料。"))
    prev<-r$quarters[nrow(r$quarters),,drop=FALSE]
    parse_w<-function(x){
      z<-strsplit(as.character(x),";",fixed=TRUE)[[1L]]
      sp<-strsplit(z,"=",fixed=TRUE)
      out<-vapply(sp,function(v)if(length(v)==2L)suppressWarnings(as.numeric(v[2])) else NA_real_,numeric(1))
      names(out)<-vapply(sp,function(v)if(length(v)==2L)v[1] else "",character(1))
      out[is.finite(out)&out>0]
    }
    prev_w<-parse_w(prev$目標權重)
    if(!length(prev_w)) return(list(ok=FALSE,message="無法還原上一季正式目標權重。"))
    prev_entry<-as.Date(prev$成交日);reb_date<-as.Date(latest$成交日)
    d<-as.data.frame(data());d$date<-as.Date(d$date)
    asof<-max(d$date[d$symbol=="0050"&is.finite(d$adjusted)&d$adjusted>0],na.rm=TRUE)
    p_at<-function(sym,day){
      z<-d[d$symbol==sym&d$date<=as.Date(day)&is.finite(d$adjusted)&d$adjusted>0,,drop=FALSE]
      if(!nrow(z))return(NA_real_);z<-z[order(z$date),,drop=FALSE];utils::tail(z$adjusted,1L)
    }
    old_start<-vapply(names(prev_w),p_at,numeric(1),day=prev_entry)
    old_rebal<-vapply(names(prev_w),p_at,numeric(1),day=reb_date)
    old_value<-prev_w*old_rebal/old_start
    old_w<-if(all(is.finite(old_value))&&sum(old_value)>0)old_value/sum(old_value) else NULL
    if(is.null(old_w))return(list(ok=FALSE,message="上一季持股在當季正式成交日有缺價，停止比較，不使用未來價格補值。"))
    old_px<-vapply(names(old_w),p_at,numeric(1),day=asof)
    new_px0<-vapply(names(official_w),p_at,numeric(1),day=reb_date)
    new_px1<-vapply(names(official_w),p_at,numeric(1),day=asof)
    etf0<-p_at("0050",reb_date);etf1<-p_at("0050",asof)
    if(any(!is.finite(old_px)|!is.finite(new_px0)|!is.finite(new_px1))||
       !is.finite(etf0)||!is.finite(etf1))
      return(list(ok=FALSE,message="同一比較期間有缺價；已停止以不完整價格計算績效。"))
    cap<-1000000
    inv<-function(w,ret,cost0){
      ret<-ret[names(w)];gross<-sum(w*ret)
      if(cost0) {
        amt<-cap*w;fee<-sum(pmax(P10_COST$min_fee,amt*P10_COST$fee));slip<-sum(amt*P10_COST$slip)
        cost<-fee+slip
      } else {fee<-slip<-cost<-0}
      list(gross=gross,net=(cap-cost)*(1+gross)/cap-1,cost=cost)
    }
    old<-inv(old_w,old_px/vapply(names(old_w),p_at,numeric(1),day=reb_date)-1,FALSE)
    new<-inv(official_w,new_px1/new_px0-1,TRUE)
    etf_cost<-max(P10_COST$min_fee,cap*P10_COST$fee)+cap*P10_COST$slip
    etf_gross<-etf1/etf0-1;etf_net<-(cap-etf_cost)*(1+etf_gross)/cap-1
    rec_sel<-v4_sel();rec_w<-v4_w()
    allsyms<-unique(c(names(old_w),names(official_w),names(rec_w)))
    weight_table<-data.frame(symbol=allsyms,
      上季實際權重=old_w[allsyms],本季正式目標權重=official_w[allsyms],
      今日最新建議權重=rec_w[allsyms],stringsAsFactors=FALSE)
    for(nm in c("上季實際權重","本季正式目標權重","今日最新建議權重"))
      weight_table[[nm]][!is.finite(weight_table[[nm]])]<-0
    weight_table$股票<-get_stock_name(weight_table$symbol)
    weight_table$異動狀態<-ifelse(weight_table$symbol%in%names(official_w)&weight_table$symbol%in%names(old_w),"保留",
      ifelse(weight_table$symbol%in%names(official_w),"新增",ifelse(weight_table$symbol%in%names(old_w),"剔除","僅最新建議")))
    weight_table<-weight_table[,c("股票","symbol","異動狀態","上季實際權重","本季正式目標權重","今日最新建議權重")]
    for(nm in names(weight_table)[4:6])weight_table[[nm]]<-sprintf("%.1f%%",100*weight_table[[nm]])
    rows<-data.frame(組合=c("上季持股續抱","本季正式 0010","同期 0050"),
      起始日期=as.character(reb_date),截止日期=as.character(asof),
      起始資金="NT$ 1,000,000",
      區間毛報酬=sprintf("%+.2f%%",100*c(old$gross,new$gross,etf_gross)),
      買入成本=formatC(round(c(old$cost,new$cost,etf_cost)),format="d",big.mark=","),
      區間淨報酬=sprintf("%+.2f%%",100*c(old$net,new$net,etf_net)),
      stringsAsFactors=FALSE)
    list(ok=TRUE,message=paste0("三組均自 ",reb_date," 起算至 ",asof,
      "；上季續抱自比較起點起無交易，正式本季組及 0050 計入起始買入手續費與滑價。"),
      summary=rows,weights=weight_table)
  })
  output$g10_rebalance_compare_meta<-shiny::renderUI({
    z<-g10_rebalance_compare();tags$div(class=if(isTRUE(z$ok))"time-info" else "warning-note",z$message)
  })
  output$g10_rebalance_compare_table<-shiny::renderTable({
    z<-g10_rebalance_compare();if(!isTRUE(z$ok))return(data.frame(說明=z$message))
    z$summary
  },striped=TRUE,bordered=TRUE,hover=TRUE)

  c55_oos <- cached_analysis("c55_oos", function() NULL, function() {
    r<-v5_bt();shiny::req(!is.null(r),nrow(r$quarters)>0)
    q<-r$quarters
    q$評分日<-as.Date(q$評分日);q$成交日<-as.Date(q$成交日);q$出場日<-as.Date(q$出場日)
    cut<-as.Date("2022-01-01")
    dev<-q[q$評分日<cut&q$出場日<cut,,drop=FALSE]
    heldout<-q[q$成交日>=cut,,drop=FALSE]
    crossing<-q[q$成交日<cut&q$出場日>=cut,,drop=FALSE]
    metrics<-function(z,label){
      if(!nrow(z))return(data.frame(期間=label,完整季度數=0,累積報酬="資料不足",
        年化報酬="資料不足",波動率="資料不足",最大回撤="資料不足",
        季度勝率="資料不足",平均SpearmanIC="資料不足",相對0050超額="資料不足",
        開始日="—",結束日="—",stringsAsFactors=FALSE))
      day<-r$daily;day$date<-as.Date(day$date)
      start<-min(z$成交日);end<-max(z$出場日)
      first_period <- start == min(q$成交日)
      path<-day[day$date>=start&day$date<=end,,drop=FALSE]
      e10<-if(first_period) c(1,path$equity10) else path$equity10
      lr<-diff(log(e10));years<-as.numeric(end-start)/365.25
      cum10<-prod(1+z$淨報酬)-1;cum50<-prod(1+z$基準0050)-1
      vol<-if(length(lr)>1L)stats::sd(lr)*sqrt(252) else NA_real_
      dd<-min(e10/cummax(e10)-1,na.rm=TRUE)
      ann<-if(years>0&&cum10>-1)(1+cum10)^(1/years)-1 else NA_real_
      data.frame(期間=label,完整季度數=nrow(z),累積報酬=sprintf("%+.2f%%",100*cum10),
        年化報酬=if(is.finite(ann))sprintf("%+.2f%%",100*ann) else "—",
        波動率=if(is.finite(vol))sprintf("%.2f%%",100*vol) else "—",
        最大回撤=sprintf("%.2f%%",100*dd),
        季度勝率=sprintf("%.1f%%",100*mean(z$淨報酬>z$基準0050)),
        平均SpearmanIC=if(any(is.finite(z$IC)))sprintf("%.3f",mean(z$IC,na.rm=TRUE)) else "—",
        相對0050超額=sprintf("%+.2f pp",100*(cum10-cum50)),
        開始日=as.character(start),結束日=as.character(end),stringsAsFactors=FALSE)
    }
    list(table=rbind(metrics(dev,"開發參考期（完整出場早於分界）"),
                     metrics(heldout,"歷史保留測試（2022 起完整持有季）")),
      dev_n=nrow(dev),test_n=nrow(heldout),cross_n=nrow(crossing),cut=cut,
      version=r$version)
  })
  output$c55_oos_meta<-shiny::renderUI({
    if(c55_run_all_count()==0L)
      return(tags$div(class="time-info","尚未執行。結果沿用固定 70／30、季度評分與 GARCH 規則，不會以後段測試結果重選參數。"))
    z<-c55_oos()
    tags$div(class="time-info",paste0("歷史切分日：",z$cut,"｜開發期完整季度 ",z$dev_n,
      "｜保留測試完整季度 ",z$test_n,"｜跨越切分日並排除 ",z$cross_n,
      "｜此歷史測試已被研究者檢視，並非完全獨立樣本外。"))
  })
  output$c55_oos_table<-shiny::renderTable({
    if(c55_run_all_count()==0L)return(NULL)
    c55_oos()$table
  },striped=TRUE,bordered=TRUE,hover=TRUE)
  output$c55_forward_snapshot_status<-shiny::renderUI({
    f<-"data/daily_selection_snapshots.csv"
    if(!file.exists(f))return(tags$div(class="warning-note","目前尚無已保存的每日前瞻選股快照。資料更新成功後才會建立，不以今天的歷史重算冒充過去真實訊號。"))
    z<-utils::read.csv(f,colClasses="character",stringsAsFactors=FALSE,fileEncoding="UTF-8")
    days<-sort(unique(z$data_date));latest<-if(length(days))utils::tail(days,1L) else "—"
    tags$div(class="time-info",paste0("已保存前瞻快照 ",length(days)," 個資料日／",nrow(z),
      " 筆股票紀錄；最新資料日 ",latest,"。快照累積期間尚短，未來 63 日報酬尚未成熟，不發布前瞻勝率。"))
  })
  output$g10_rebalance_weights<-shiny::renderTable({
    z<-g10_rebalance_compare();if(!isTRUE(z$ok))return(data.frame(說明=z$message))
    z$weights
  },striped=TRUE,bordered=TRUE,hover=TRUE)

  output$g10_quarter_turnover_summary <- shiny::renderUI({
    r<-v5_bt();shiny::req(!is.null(r),nrow(r$quarters)>0)
    q<-r$quarters
    tags$div(class="time-info",paste0("正式回測共 ",nrow(q)," 季；首次建倉另列 ",
      sprintf("%.1f%%",sum(q$首次建倉換手率,na.rm=TRUE)*100),"、首次成本 NT$ ",
      formatC(round(sum(q$首次建倉成本,na.rm=TRUE)),format="d",big.mark=","),
      "。累積毛報酬 ",sprintf("%+.2f%%",r$stats$gross_cum*100),
      "；累積淨報酬（含季度及首次建倉成本） ",sprintf("%+.2f%%",r$stats$cum*100),"。"))
  })
  quarter_turnover_rows <- shiny::reactive({
    r<-v5_bt();shiny::req(!is.null(r),nrow(r$quarters)>0)
    q<-utils::tail(r$quarters,12L)
    data.frame(報酬所屬持有季=paste0(format(as.Date(q$成交日),"%Y")," Q",
       (as.integer(format(as.Date(q$成交日),"%m"))-1L)%/%3L+1L),
      再平衡事件季=paste0(format(as.Date(q$出場日),"%Y")," Q",
        (as.integer(format(as.Date(q$出場日),"%m"))-1L)%/%3L+1L),
      再平衡日=as.character(q$出場日),
      評分日=as.character(q$評分日),成交日=as.character(q$成交日),出場日=as.character(q$出場日),
      目標權重單邊換手率=sprintf("%.1f%%",q$目標權重單邊換手率*100),
      成交金額換手率=sprintf("%.1f%%",q$成交金額換手率*100),
      首次建倉換手率=sprintf("%.1f%%",q$首次建倉換手率*100),
      保留股票=q$保留股票,新增股票=q$新增股票,剔除股票=q$剔除股票,
      交易成本=formatC(round(q$成本合計),format="d",big.mark=","),
      毛報酬=sprintf("%+.2f%%",q$毛報酬*100),淨報酬=sprintf("%+.2f%%",q$淨報酬*100),
      check.names=FALSE,stringsAsFactors=FALSE)
  })
  output$g10_quarter_turnover_table <- shiny::renderTable({
    quarter_turnover_rows()
  },striped=TRUE,bordered=TRUE,hover=TRUE)

  output$g10_quarter_turnover_mobile <- shiny::renderUI({
    rows <- quarter_turnover_rows()
    lapply(rev(seq_len(nrow(rows))), function(i) {
      row <- rows[i, , drop = FALSE]
      fields <- setdiff(names(row), "報酬所屬持有季")
      tags$details(class = "quarter-turnover-card",
        tags$summary(tags$strong(row$報酬所屬持有季),
                     tags$span(paste("淨報酬", row$淨報酬))),
        tags$dl(lapply(fields, function(field) {
          value <- row[[field]]
          tags$div(tags$dt(field),
                   tags$dd(if (is.na(value) || !nzchar(value)) "—" else value))
        }))
      )
    })
  })
  
  output$g10_weights <- shiny::renderTable({
    snap <- c55_weight_snapshot()
    s <- snap$sel
    w <- snap$w
    cap <- as.numeric(input$g10_capital)
    amt <- as.numeric(w[s$symbol]) * cap
    displayed <- if(identical(snap$mode,"actual_holdings")) "今日實際持倉權重" else
      if(identical(snap$mode,"quarter_target")) "季初目標權重" else "今日最新建議權重"
    
    out<-data.frame(
      排名 = seq_len(nrow(s)),
      股票 = paste0(s$name, "（", s$symbol, "）"),
      產業 = s$industry,
      `0010 分` = sprintf("%.1f", s$p10_smooth),
      動能分 = sprintf("%.1f", s$mom_score),
      風險穩定分 = sprintf("%.1f", s$risk_score),
      `GARCH 比值` = ifelse(is.finite(s$ratio), sprintf("%.2f", s$ratio), "—"),
      權重類型=displayed,
      權重 = sprintf("%.1f%%", as.numeric(w[s$symbol]) * 100),
      金額 = formatC(round(amt), format = "d", big.mark = ","),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    cash_w<-if(all(is.finite(as.numeric(w))))max(0,1-sum(as.numeric(w))) else NA_real_
    rbind(out,data.frame(排名="—",股票="現金",產業="現金",
      `0010 分`="—",動能分="—",風險穩定分="—",`GARCH 比值`="—",
      權重類型=displayed,權重=if(is.finite(cash_w))sprintf("%.1f%%",cash_w*100) else "資料未就緒",
      金額=if(is.finite(cash_w))formatC(round(cap*cash_w),format="d",big.mark=",") else "—",
      check.names=FALSE,stringsAsFactors=FALSE))
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_cost <- shiny::renderTable({
    w <- v4_w()
    cap <- as.numeric(input$g10_capital)
    amt <- as.numeric(w) * cap
    
    buy_fee  <- sum(pmax(P10_COST$min_fee, amt * P10_COST$fee))
    buy_slip <- sum(amt * P10_COST$slip)
    sell_fee <- sum(pmax(P10_COST$min_fee, amt * P10_COST$fee))
    sell_tax <- sum(amt * P10_COST$tax)
    sell_slip <- sum(amt * P10_COST$slip)
    total <- buy_fee + buy_slip + sell_fee + sell_tax + sell_slip
    
    out <- data.frame(
      項目 = c("買進手續費", "買進滑價", "賣出手續費", "證交稅（賣出）",
             "賣出滑價", "建倉成本合計", "全數賣出之總成本", "佔投入金額（%）"),
      金額 = c(buy_fee, buy_slip, sell_fee, sell_tax, sell_slip,
             buy_fee + buy_slip, total, total / cap * 100),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    out$金額 <- ifelse(out$項目 == "佔投入金額（%）",
                     paste0(sprintf("%.2f", out$金額), "%"),
                     formatC(round(out$金額), format = "d", big.mark = ","))
    out
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$g10_next_date <- shiny::renderUI({
    d <- as.Date(rownames(v4_pm()))
    last <- max(d, na.rm = TRUE)
    y <- as.integer(format(last, "%Y")); mo <- as.integer(format(last, "%m"))
    q <- (mo - 1) %/% 3 + 1
    if (q == 4) { y <- y + 1; mo <- 1 } else { mo <- q * 3 + 1 }
    nd <- as.Date(sprintf("%04d-%02d-01", y, mo))
    while (as.integer(format(nd, "%u")) > 5) nd <- nd + 1
    
    div(class = "time-info",
        strong("下一次再平衡日："), as.character(nd),
        "（每季一次；評分使用當日以前資料，持有 63 個交易日）")
  })
  
  output$g10_track <- shiny::renderTable({
    tr <- g10_track_v4()
    symbols <- as.character(tr$sel$symbol)
    z <- g10_v14_track_summary()
    g <- tryCatch(get("g10_store")(), error = function(e) NULL)
    fv <- NULL
    if (!is.null(g)) fv <- g$forecast_vol[match(symbols, g$symbol)]
    if (is.null(fv) || all(!is.finite(fv))) fv <- tr$sel$vol
    bad <- !is.finite(fv)
    fv[bad] <- tr$sel$vol[bad]

    s <- fv / sqrt(252) * sqrt(21)
    stop_px <- tr$buy * (1 - input$g10_k_stop * s)
    take_px <- tr$buy * (1 + input$g10_k_take * s)
    status <- ifelse(tr$now <= stop_px, "已觸停損",
                     ifelse(tr$now >= take_px, "已觸停利", "持有中"))
    status[is.na(status)] <- "—"

    amt0 <- if (is.null(z)) rep(NA_real_, length(symbols)) else z$initial
    amt1 <- if (is.null(z)) rep(NA_real_, length(symbols)) else z$current
    gains <- if (is.null(z)) rep(NA_real_, length(symbols)) else z$profit
    start_w <- if (is.null(z)) as.numeric(tr$w[symbols]) else z$w
    end_w <- if (is.null(z)) rep(NA_real_, length(symbols)) else z$current_w

    fmt_amt <- function(v) vapply(v, function(x) {
      if (!is.finite(x)) return("—")
      formatC(round(x), format = "d", big.mark = ",")
    }, character(1))
    fmt_change <- function(v) vapply(v, function(x) {
      if (!is.finite(x)) return("—")
      paste0(if (x >= 0) "+" else "−",
             formatC(round(abs(x)), format = "d", big.mark = ","))
    }, character(1))
    fmt_weight <- function(v) ifelse(is.finite(v), sprintf("%.1f%%", 100 * v), "—")

    individual <- data.frame(
      股票 = paste0(tr$sel$name, "（", symbols, "）"),
      起始權重 = fmt_weight(start_w),
      目前權重 = fmt_weight(end_w),
      起始金額 = fmt_amt(amt0),
      目前市值 = fmt_amt(amt1),
      模擬損益 = fmt_change(gains),
      個股報酬 = ifelse(is.finite(tr$ret), sprintf("%+.2f%%", tr$ret * 100), "—"),
      買進價 = ifelse(is.finite(tr$buy), sprintf("%.2f", tr$buy), "—"),
      現價 = ifelse(is.finite(tr$now), sprintf("%.2f", tr$now), "—"),
      停損價 = ifelse(is.finite(stop_px), sprintf("%.2f", stop_px), "—"),
      停利價 = ifelse(is.finite(take_px), sprintf("%.2f", take_px), "—"),
      狀態 = status,
      check.names = FALSE, stringsAsFactors = FALSE
    )

    cap <- suppressWarnings(as.numeric(input$g10_capital))
    total <- data.frame(
      股票 = "組合合計",
      起始權重 = if (is.null(z)) "—" else "100.0%",
      目前權重 = if (is.null(z)) "—" else "100.0%",
      起始金額 = if (is.null(z)) "—" else fmt_amt(cap),
      目前市值 = if (is.null(z)) "—" else fmt_amt(z$total),
      模擬損益 = if (is.null(z)) "—" else fmt_change(z$total_profit),
      個股報酬 = if (is.null(z)) "—" else g10_v14_pct(z$total_return),
      買進價 = "—", 現價 = "—", 停損價 = "—", 停利價 = "—",
      狀態 = "持有模擬合計",
      check.names = FALSE, stringsAsFactors = FALSE
    )
    rbind(individual, total)
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$g10_track_note <- shiny::renderUI({
    z <- g10_v14_track_summary()
    shiny::tagList(
      shiny::div(class = "method-note",
        "組合報酬採起始資金權重加權；期末權重由價格變動自然形成。所有方案使用同一批上季持股、相同季末收盤價與目前價格（調整後股價），不扣交易成本、不執行停損／停利交易，也不會改變正式季度回測。"),
      shiny::div(class = "method-note",
        "停損／停利距離 = k × 預測 21 日波動。優先使用 GARCH 預測值；若尚未估計則改用近一年實現波動。參考價不會因資金權重改變，也不是交易建議。"),
      if (is.null(z)) shiny::div(class = "method-note",
        "部分股票缺少有效的起始或目前價格，或模擬金額無效；本期整體績效暫不計算，以免低估風險或錯誤計入缺失資料。")
    )
  })


  # ============================================================
  # 時間序列檢定（畫面）
  # ============================================================

  v4ts_px <- shiny::reactive({
    s <- input$v4ts_stock
    shiny::req(!is.null(s), nzchar(s))
    d <- as.data.frame(data())
    x <- d[d$symbol == s & !is.na(d$adjusted) & d$adjusted > 0, , drop = FALSE]
    x <- x[order(x$date), , drop = FALSE]
    shiny::req(nrow(x) > 300)
    as.numeric(x$adjusted)
  })

  output$v4ts_n <- shiny::renderText({
    paste0(length(v4ts_px()), " 個交易日")
  })

  v4ts_calc <- shiny::reactive({
    p <- utils::tail(v4ts_px(), 1261)
    lp <- log(p)
    r <- diff(lp)

    grid <- v4_arima_grid(r, 2, 2, 0)
    best <- NULL
    if (!is.null(grid) && nrow(grid)) {
      b <- grid[1, , drop = FALSE]
      fit <- try(stats::arima(r, order = c(b$p, b$d, b$q), method = "ML"), silent = TRUE)
      if (!inherits(fit, "try-error")) {
        res <- as.numeric(fit$residuals)
        best <- list(p = b$p, d = b$d, q = b$q, aic = b$aic, bic = b$bic,
                     lb10 = v4_ljung(res, 10), lb20 = v4_ljung(res, 20),
                     arch = v4_arch_lm(res, 5))
      }
    }
    list(adf_p = v4_adf(lp, 4), adf_r = v4_adf(r, 4),
         grid = grid, best = best, n = length(r))
  })

  output$v4ts_diag <- shiny::renderTable({
    x <- v4ts_calc()
    f <- function(v, d = 3) ifelse(is.finite(v), sprintf(paste0("%.", d, "f"), v), "—")
    adf_txt <- function(a) {
      if (is.null(a)) return("—")
      paste0(f(a$stat), "  →  ",
             if (isTRUE(a$reject5)) "拒絕單根（定態）" else "不拒絕單根（非定態）")
    }

    rows <- c(
      "樣本（交易日）" = as.character(x$n),
      "ADF：log 價格" = adf_txt(x$adf_p),
      "ADF：日對數報酬" = adf_txt(x$adf_r),
      "最佳 ARIMA（AIC）" = if (is.null(x$best)) "—" else paste0("ARIMA(", x$best$p, ",", x$best$d, ",", x$best$q, ")"),
      "AIC / BIC" = if (is.null(x$best)) "—" else paste0(f(x$best$aic, 1), " / ", f(x$best$bic, 1)),
      "Ljung-Box Q(10)" = if (is.null(x$best) || is.null(x$best$lb10)) "—" else paste0(f(x$best$lb10$stat, 2), "（p = ", f(x$best$lb10$p, 4), "）"),
      "Ljung-Box Q(20)" = if (is.null(x$best) || is.null(x$best$lb20)) "—" else paste0(f(x$best$lb20$stat, 2), "（p = ", f(x$best$lb20$p, 4), "）"),
      "ARCH-LM(5)" = if (is.null(x$best) || is.null(x$best$arch)) "—" else paste0("F = ", f(x$best$arch$F, 2), "（p = ", f(x$best$arch$p, 4), "）")
    )
    data.frame(項目 = names(rows), 結果 = unname(rows),
               check.names = FALSE, stringsAsFactors = FALSE)
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$v4ts_grid <- shiny::renderTable({
    g <- v4ts_calc()$grid
    if (is.null(g)) return(data.frame(結果 = "樣本不足"))
    g <- utils::head(g, 6)
    data.frame(
      模型 = paste0("ARIMA(", g$p, ",", g$d, ",", g$q, ")"),
      對數概似 = sprintf("%.2f", g$loglik),
      AIC = sprintf("%.2f", g$aic),
      BIC = sprintf("%.2f", g$bic),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  v4ts_persist <- cached_analysis("v4ts_persist", function() NULL, function() {
    pm <- v4_pm()
    n <- nrow(pm)
    shiny::req(n > 400)
    r <- log(pm[-1, , drop = FALSE] / pm[-n, , drop = FALSE])
    dates <- as.Date(rownames(pm))[-1]
    key <- paste0(format(dates, "%Y"), "Q", ceiling(as.integer(format(dates, "%m")) / 3))
    idx <- sort(as.integer(tapply(seq_along(dates), key, max)))
    idx <- idx[idx > 300]
    withProgress(message = "計算動能持續性…", value = 0.5, {
      v4_persistence(r, idx, 126)
    })
  })

  output$v4ts_persist <- shiny::renderTable({
    x <- v4ts_persist()
    if (is.null(x)) return(data.frame(提示 = "請按上方「計算動能持續性」"))
    data.frame(
      統計量 = c("beta（持續性）", "t 值", "R 平方", "樣本數", "季數"),
      數值 = c(sprintf("%.3f", x$beta), sprintf("%.2f", x$t),
               sprintf("%.3f", x$r2), as.character(x$n), as.character(x$quarters)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  # ============================================================
  # v4 季度回測（取代舊四因子版本）
  # ============================================================

  v4_backtest <- function(df, cost = P10_COST, cap = 0.20, hold = 63, n = 10,
                          scheme = "inv_vol", progress = NULL) {
    d <- as.data.frame(df)
    d <- d[d$symbol %in% c("0050", stock_info$symbol), , drop = FALSE]
    d <- d[!is.na(d$adjusted) & d$adjusted > 0, , drop = FALSE]
    d <- d[order(d$date), , drop = FALSE]

    w <- as.data.frame(tidyr::pivot_wider(d[, c("date", "symbol", "adjusted")],
                                          names_from = symbol, values_from = adjusted))
    dates <- as.Date(w$date)
    pm <- as.matrix(w[, -1, drop = FALSE])
    rownames(pm) <- as.character(dates)
    storage.mode(pm) <- "double"

    key <- paste0(format(dates, "%Y"), "Q", ceiling(as.integer(format(dates, "%m")) / 3))
    idx <- sort(as.integer(tapply(seq_along(dates), key, max)))
    idx <- idx[idx > 300 & idx < (length(dates) - hold)]
    if (length(idx) < 4) return(NULL)

    rec <- list()
    prev_w <- NULL
    prev_ret <- NULL
    eq <- 1
    eq0 <- 1

    for (k in seq_along(idx)) {
      i <- idx[k]
      if (!is.null(progress)) progress(k, length(idx), NA)

      tt <- try(v4_score_table(d[d$date <= dates[i], , drop = FALSE]), silent = TRUE)
      if (inherits(tt, "try-error") || is.null(tt) || nrow(tt) < n) next

      sel <- v4_pick(tt, n)
      if (nrow(sel) < 3) next
      ww <- v4_weights(sel, scheme = scheme, cap = cap)

      j <- min(i + hold, nrow(pm))
      fwd <- exp(colSums(log(pm[(i + 1):j, , drop = FALSE] /
                              pm[i:(j - 1), , drop = FALSE]), na.rm = TRUE)) - 1
      gross <- sum(ww * fwd[names(ww)], na.rm = TRUE)

      if (is.null(prev_w)) {
        turnover <- 1
        cost_rate <- cost$fee + cost$slip
      } else {
        drift <- prev_w * (1 + prev_ret[names(prev_w)])
        drift[!is.finite(drift)] <- 0
        if (sum(drift) > 0) drift <- drift / sum(drift)
        all_sym <- union(names(prev_w), names(ww))
        a <- ifelse(all_sym %in% names(drift), drift[all_sym], 0)
        b <- ifelse(all_sym %in% names(ww), ww[all_sym], 0)
        turnover <- sum(abs(b - a), na.rm = TRUE) / 2
        cost_rate <- turnover * (2 * cost$fee + 2 * cost$slip + cost$tax)
      }

      net <- (1 + gross) * (1 - cost_rate) - 1
      bench <- fwd["0050"]
      if (!is.finite(bench)) bench <- 0

      eq <- eq * (1 + net)
      eq0 <- eq0 * (1 + as.numeric(bench))

      rec[[length(rec) + 1]] <- data.frame(
        date = dates[i], turnover = turnover, cost_rate = cost_rate,
        gross = gross, net = net, bench = as.numeric(bench),
        equity = eq, equity_0050 = eq0,
        top = paste(paste0(sel$symbol, "(", round(as.numeric(ww) * 100, 1), "%)"), collapse = " "),
        stringsAsFactors = FALSE
      )
      prev_w <- ww
      prev_ret <- fwd
    }

    if (!length(rec)) return(NULL)
    q <- do.call(rbind, rec)
    per_year <- 252 / hold
    r <- q$net
    ann_ret <- (prod(1 + r))^(per_year / length(r)) - 1
    ann_vol <- stats::sd(r) * sqrt(per_year)
    dd <- q$equity / cummax(q$equity) - 1

    list(quarters = q, stats = list(
      n_periods = length(r),
      cum_ret = prod(1 + r) - 1,
      ann_ret = ann_ret,
      ann_vol = ann_vol,
      sharpe = if (ann_vol > 0) ann_ret / ann_vol else NA_real_,
      mdd = min(dd, na.rm = TRUE),
      win_vs_bench = mean(q$net > q$bench, na.rm = TRUE),
      avg_turnover = mean(q$turnover, na.rm = TRUE),
      total_cost = sum(q$cost_rate, na.rm = TRUE),
      bench_cum = prod(1 + q$bench) - 1,
      bench_ann = (prod(1 + q$bench))^(per_year / length(q$bench)) - 1
    ))
  }

  g10_bt <- cached_analysis("g10_bt", quarter_settings, function() {
    cap <- input$g10_cap
    if (is.null(cap) || !is.finite(cap)) cap <- 0.20
    sch <- input$g10_scheme
    if (is.null(sch)) sch <- "inv_vol"
    withProgress(message = "季度回測中…", value = 0, {
      v4_backtest(as.data.frame(data()), cost = P10_COST, cap = cap,
                  hold = 63, n = 10, scheme = sch,
                  progress = function(k, nn, s) {
                    setProgress(k / nn, detail = paste0("第 ", k, " / ", nn, " 季"))
                  })
    })
  })

  c55_batch_jobs <- list(
    latest_score = list(run = v4_tbl, settings = function() NULL),
    g10_store = list(run = g10_store, settings = all_window),
    v5_gall = list(run = v5_gall, settings = diag_window),
    v22_all_oos = list(run = v22_all_oos, settings = function() NULL),
    rank_lab_history = list(run = rank_lab_history, settings = function() NULL),
    c55_oos = list(run = c55_oos, settings = function() NULL),
    v4ts_persist = list(run = v4ts_persist, settings = function() NULL),
    c55_simulation = list(run = c55_simulation_default, settings = sim_settings),
    g10_bt = list(run = g10_bt, settings = quarter_settings)
  )

  shiny::observeEvent(analysis_version(), {
    c55_run_all_count(c55_run_all_count() + 1L)
  }, ignoreInit = TRUE)

  # Initial navigation loads only the results requested by visible pages.
  # The cover button still runs the complete list on request.
  shiny::observeEvent(input$c55_run_all, {
    token<-c55_run_all_count()
    if(token<1L)return()
    labels<-c("季度策略回測","全體GARCH估計","全體收斂檢查",
      "單日與63日樣本外比較","選股權重歷史比較","2022時間切分驗證",
      "動能持續性","個人模擬投資","既有季度比較")
    jobs<-list(
      function()v5_bt(),
      function()g10_store(),
      function()v5_gall(),
      function()v22_all_oos(),
      function()rank_lab_history(),
      function()c55_oos(),
      function()v4ts_persist(),
      function()c55_simulation(),
      function()g10_bt()
    )
    failed<-character()
    shiny::withProgress(message="一鍵執行全部分析…",value=0,{
      for(i in seq_along(jobs)){
        c55_run_all_status(paste0("正在執行（",i,"/",length(jobs),"）：",labels[i]))
        tryCatch({
          result <- jobs[[i]]()
          if (is.null(result)) stop("沒有可用結果")
        }, error = function(e) {
          reason <- conditionMessage(e)
          if (!nzchar(reason)) reason <- "資料或設定尚未就緒"
          failed <<- c(failed, paste0(labels[i], "：", reason))
        })
        shiny::incProgress(1/length(jobs),detail=labels[i])
      }
    })
    c55_run_all_status(if(length(failed))
      paste0("已完成 ",length(jobs)-length(failed)," / ",length(jobs)," 項；未完成：",paste(failed,collapse="；")) else
      paste0("全部 ",length(jobs)," 項分析已就緒。變更設定後可再按按鈕套用。"))
  },ignoreInit=TRUE,priority=-100)


  # ==========================================================
  # 11. 結束 Server
  # ==========================================================
  
}


# ============================================================
# 12. 啟動 Shiny
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
