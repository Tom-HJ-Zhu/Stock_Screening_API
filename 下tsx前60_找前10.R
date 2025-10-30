# ==== 0) 依赖包 ====
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(lubridate)
  library(tidyquant)
  library(tibble)
  library(scales)
  library(rvest)
  library(stringr)
})
options(tidyquant.yahoo.download.quiet = TRUE)

# ==== 1) 抓取 TSX60 成分股（优先 Wikipedia，失败则用本地后备列表）====
get_tsx60_symbols <- function(){
  # --- 尝试从 Wikipedia 抓取 ---
  wiki_url <- "https://en.wikipedia.org/wiki/S%26P/TSX_60"
  tickers <- NULL
  try({
    pg <- read_html(wiki_url)
    # 表格里通常有 "Symbol" 或 "Ticker" 列
    tabs <- html_table(pg, header = TRUE, fill = TRUE, convert = FALSE)
    # 找包含 Symbol/Ticker 列的表
    cand <- tabs[ vapply(tabs, function(df) any(tolower(names(df)) %in% c("symbol","ticker")), logical(1)) ]
    if (length(cand) > 0) {
      df <- cand[[1]]
      # 取 Symbol/Ticker 列
      symcol <- names(df)[tolower(names(df)) %in% c("symbol","ticker")][1]
      tickers <- df[[symcol]]
      # 清洗：去空白、去注脚
      tickers <- tickers %>%
        as.character() %>%
        str_trim() %>%
        str_replace_all("\\[.*?\\]", "") %>%   # 去脚注 [1]
        str_replace_all("[^A-Za-z0-9\\.\\-]", "") %>%
        .[nchar(.) > 0]
    }
  }, silent = TRUE)
  
  # --- 标准化为 Yahoo Finance: 加 .TO 后缀 ---
  normalize_to_yahoo <- function(x){
    x <- toupper(x)
    # 处理可能存在的 .TO/.TSX 等；统一成 .TO
    x <- ifelse(grepl("\\.TO$", x), x, paste0(x, ".TO"))
    # 个别带复杂后缀的（例如 .U,.PR.A），TSX60基本不涉及，保留原样
    unique(x)
  }
  
  # --- 如果 Wikipedia 成功（数量足够，多于 55 个），就用它 ---
  if (!is.null(tickers)) {
    yt <- normalize_to_yahoo(tickers)
    yt <- unique(yt)
    if (length(yt) >= 55 && length(yt) <= 70) {
      return(sort(yt))
    }
  }
  
  # --- 后备列表（仅当网络抓取失败时使用；已做常见清洗） ---
  # 注：这份是广覆盖的兜底列表；实际以 Wikipedia 抓取为准
  fallback <- c(
    "RY","TD","BNS","BMO","CM","NA","MFC","SLF","GWO","FFH",
    "ENB","TRP","CNQ","SU","CVE","IMO","TOU","ARX","MEG","TCW",
    "CNR","CP","WCN","BCE","T","QBR.B","RCI.B","SHOP","OTEX","CSU",
    "QSR","ATD","L","MRU","WN","DOL","GIL","BYD","IFC","CAR.UN",
    "BAM","BN","BIP.UN","BEPC","CU","EMA","AQN","FTS","PKI","TFII",
    "CTC.A","DOO","MG","NTR","TECK.B","WFG","WPM","FNV","K","AEM"
  )
  fallback <- normalize_to_yahoo(fallback)
  sort(unique(fallback))
}

tickers <- get_tsx60_symbols()

# 构造映射表（最稳定：Symbol 为去掉 .TO 后缀；Company 先用 Symbol 占位）
yf_symbols <- tibble(
  yf      = tickers,
  Symbol  = sub("\\.TO$", "", tickers),
  Company = Symbol
)

# ==== 2) 选择时间窗口：YTD / 200D / 12M ====
MODE  <- "YTD"  # 可选: "YTD" / "200D" / "12M"
TODAY <- Sys.Date()

START_DATE <- switch(
  MODE,
  YTD    = floor_date(TODAY, "year"),
  `200D` = TODAY - days(300),          # 抓宽一点，后面取200个交易日
  `12M`  = TODAY %m-% months(13),
  stop("MODE must be 'YTD'/'200D'/'12M'")
)
END_DATE <- TODAY

# ==== 3) 抓价（带重试） + 计算涨幅（固定返回列：ticker/ret/n） ====
safe_tq_get <- function(ticker){
  for (i in 1:3) {
    res <- tryCatch(
      tq_get(ticker, get = "stock.prices", from = START_DATE, to = END_DATE),
      error   = function(e) NULL,
      warning = function(w) NULL
    )
    if (is.data.frame(res) && nrow(res) > 0) return(as_tibble(res))
    Sys.sleep(0.6 + runif(1, 0, 0.5))
  }
  tibble()
}

calc_ret <- function(ticker){
  px <- safe_tq_get(ticker)
  fail <- tibble(ticker = ticker, ret = NA_real_, n = 0)
  if (!all(c("date","adjusted") %in% names(px)) || nrow(px) < 5) return(fail)
  
  px <- arrange(px, date)
  n  <- nrow(px)
  
  if (MODE == "YTD") {
    p0 <- px %>% filter(date == min(date)) %>% slice_tail(n = 1) %>% pull(adjusted)
    p1 <- px %>% filter(date == max(date)) %>% slice_tail(n = 1) %>% pull(adjusted)
  } else if (MODE == "200D") {
    if (n < 210) return(fail)
    p0 <- px$adjusted[n - 200]
    p1 <- px$adjusted[n]
  } else { # 12M
    cutoff <- TODAY %m-% months(12)
    px12 <- px %>% filter(date >= cutoff)
    if (nrow(px12) < 5) return(fail)
    p0 <- px12 %>% slice_head(n = 1) %>% pull(adjusted)
    p1 <- px12 %>% slice_tail(n = 1) %>% pull(adjusted)
  }
  
  if (length(p0)==0 || length(p1)==0 || is.na(p0) || is.na(p1)) return(fail)
  tibble(ticker = ticker, ret = p1/p0 - 1, n = n)
}

# 逐只计算，强制统一列名
ret_tbl <- map_dfr(yf_symbols$yf, calc_ret)

# ==== 4) 对齐信息并输出 Top 10（用 match 代替 join） ====
idx <- match(ret_tbl$ticker, yf_symbols$yf)
top10 <- ret_tbl %>%
  mutate(
    Symbol  = yf_symbols$Symbol[idx],
    Company = yf_symbols$Company[idx]
  ) %>%
  filter(!is.na(ret)) %>%
  arrange(desc(ret)) %>%
  transmute(
    Rank   = row_number(),
    Symbol,
    Ticker = ticker,
    Company,
    Return = percent(ret, accuracy = 0.1)
  ) %>%
  slice(1:10)

print(top10, n = 10)

