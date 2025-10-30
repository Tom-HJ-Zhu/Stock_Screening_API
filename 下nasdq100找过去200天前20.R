# ========== 0) 依赖包 ==========
suppressPackageStartupMessages({
  library(rvest)
  library(dplyr)
  library(purrr)
  library(stringr)
  library(tibble)
  library(janitor)
  library(lubridate)
  library(quantmod)
  library(scales)
})
options(timeout = 60)  # 提高网络超时，防止抓取过慢中断

# ========== 1) 抓 Nasdaq-100 成分 ==========
get_ndx_constituents <- function() {
  url  <- "https://en.wikipedia.org/wiki/Nasdaq-100"
  pg   <- read_html(url)
  tbls <- html_table(pg, fill = TRUE)
  
  # 优先选包含 ticker/symbol 的表；若没有，就选列最多的
  pick_idx <- which.max(sapply(seq_along(tbls), function(i) {
    any(grepl("ticker|symbol", names(tbls[[i]]), ignore.case = TRUE))
  }))
  if (length(pick_idx) == 0 || pick_idx == 0) pick_idx <- which.max(sapply(tbls, ncol))
  
  raw <- tbls[[pick_idx]] %>% clean_names()
  
  first_existing <- function(df, candidates) {
    hits <- candidates[candidates %in% names(df)]
    if (length(hits) == 0) return(NA_character_)
    df[[hits[1]]]
  }
  
  tibble(
    symbol  = first_existing(raw, c("ticker","ticker_symbol","symbol","sym","code")) |> as.character(),
    company = first_existing(raw, c("company","name","company_name","security","issuer")) |> as.character()
  ) %>%
    mutate(company = ifelse(is.na(company) | !nzchar(company), symbol, company)) %>%
    filter(!is.na(symbol) & nzchar(symbol))
}

constituents <- get_ndx_constituents()

# ========== 2) 规范成 Yahoo 代码（美股：一般无需交易所后缀；把 . 换成 -） ==========
normalize_yf_us <- function(sym){
  if (is.na(sym) || !nzchar(trimws(sym))) return(NA_character_)
  s <- toupper(str_trim(sym))
  s <- str_replace_all(s, "\\s+", "")   # 去空格
  s <- str_replace_all(s, "\\.", "-")   # BRK.B -> BRK-B（通用规则）
  s
}

yf_tbl <- constituents %>%
  transmute(
    Symbol  = symbol,
    Company = company,
    yf      = map_chr(symbol, normalize_yf_us)
  ) %>%
  distinct(yf, .keep_all = TRUE)

tickers <- yf_tbl$yf

# ========== 3) 定义区间：过去 200 个交易日 ==========
TODAY <- Sys.Date()
START <- TODAY - days(300)   # 抓宽一点，后续用索引取 200 个交易日
END   <- TODAY

# ========== 4) 抓价 + 计算 200D 涨幅（quantmod + 重试 + 节流） ==========
get_ohlc <- function(tk){
  for (i in 1:3) {
    x <- suppressWarnings(
      try(
        quantmod::getSymbols(tk, src = "yahoo", from = START, to = END, auto.assign = FALSE),
        silent = TRUE
      )
    )
    if (inherits(x, "xts") && NROW(x) > 0) return(x)
    Sys.sleep(1.0 + runif(1, 0, 0.7))   # 节流，降低限流概率
  }
  NULL
}

calc_ret_200d <- function(tk){
  x <- get_ohlc(tk)
  if (is.null(x)) return(tibble(ticker = tk, ret = NA_real_, n = 0))
  adj <- quantmod::Ad(x)
  n <- NROW(adj)
  if (n < 201) return(tibble(ticker = tk, ret = NA_real_, n = n))  # 关键阈值：201
  p0 <- as.numeric(adj[n - 200])
  p1 <- as.numeric(adj[n])
  if (is.na(p0) || is.na(p1)) return(tibble(ticker = tk, ret = NA_real_, n = n))
  tibble(ticker = tk, ret = p1 / p0 - 1, n = n)
}

ret_tbl <- purrr::map_dfr(tickers, calc_ret_200d)

# ========== 5) 组装 & 输出 Top 20（用 match 对齐，避免 join 列缺失问题） ==========
idx <- match(ret_tbl$ticker, yf_tbl$yf)

top20 <- ret_tbl %>%
  mutate(
    Symbol  = yf_tbl$Symbol[idx],
    Company = yf_tbl$Company[idx]
  ) %>%
  filter(!is.na(ret)) %>%
  arrange(desc(ret)) %>%
  transmute(
    Rank = row_number(),
    Symbol,
    Ticker = ticker,
    Company,
    `200D Return` = percent(ret, accuracy = 0.1)
  ) %>%
  slice(1:20)

print(top20, n = 20)

# ========== 6)（可选）若为空，快速给出失败样例以便排查 ==========
if (nrow(top20) == 0) {
  message("\n未得到前20结果；展示若干抓价失败样例（可能为网络/限流/代码映射问题）：")
  failed <- ret_tbl %>%
    filter(is.na(ret)) %>%
    mutate(
      Symbol  = yf_tbl$Symbol[match(ticker, yf_tbl$yf)],
      Company = yf_tbl$Company[match(ticker, yf_tbl$yf)]
    ) %>%
    select(Symbol, ticker, Company, n)
  print(head(failed, 20))
}

