# 安装一次即可：
# install.packages(c("rvest","dplyr","stringr","purrr","tidyquant","readr","lubridate"))

library(rvest)
library(dplyr)
library(stringr)
library(purrr)
library(tidyquant)
library(readr)
library(lubridate)

# -------- 1) 抓取纳斯达克100成分股（稳健版） --------
get_ndx_components <- function(url = "https://en.wikipedia.org/wiki/NASDAQ-100") {
  pg <- read_html(url)
  # 仅取 wikitable，避免取到导航表(navbox)
  wts <- html_elements(pg, "table.wikitable")
  if (length(wts) == 0) stop("未找到 wikitable。")
  
  # 解析所有表为数据框
  tabs <- map(wts, ~ html_table(.x, fill = TRUE))
  
  # 选择最可能的“成分股表”：列名包含 Ticker/Symbol/Company
  pick_idx <- NULL
  for (i in seq_along(tabs)) {
    nm <- names(tabs[[i]])
    nm_norm <- tolower(str_trim(nm))
    if (any(nm_norm %in% c("ticker","symbol")) || any(str_detect(nm_norm, "ticker|symbol"))) {
      pick_idx <- i; break
    }
  }
  if (is.null(pick_idx)) {
    # 兜底：选列数较多且行数>80的表
    cand <- which(map_lgl(tabs, ~ nrow(.x) >= 80))
    pick_idx <- if (length(cand)) cand[1] else which.max(map_int(tabs, ncol))
  }
  
  comp <- tabs[[pick_idx]]
  # 标准化列名
  nm <- tolower(str_trim(names(comp)))
  # 找到 代码列 和 公司列（尽力匹配）
  sym_col <- which(nm %in% c("ticker","symbol") | str_detect(nm, "ticker|symbol|code|代码"))[1]
  cmp_col <- which(nm %in% c("company","security","name") | str_detect(nm, "company|security|name|公司"))[1]
  
  if (is.na(sym_col)) stop("没找到代码列（Ticker/Symbol）。请检查页面结构。")
  
  out <- comp %>%
    transmute(
      Symbol  = comp[[sym_col]] %>% as.character() %>% str_trim() %>% str_replace("\\.", "-"),
      Company = if (!is.na(cmp_col)) comp[[cmp_col]] %>% as.character() else NA_character_
    ) %>%
    filter(Symbol != "", !is.na(Symbol)) %>%
    distinct(Symbol, .keep_all = TRUE)
  
  out
}

ndx_tbl <- get_ndx_components()
message(sprintf("抓到 %d 只成分股，例如：%s ...",
                nrow(ndx_tbl), paste(head(ndx_tbl$Symbol, 10), collapse = ", ")))

# -------- 2) 批量下载 ~300 自然日，覆盖约 220 个交易日 --------
start_date <- Sys.Date() - 300
end_date   <- Sys.Date()

prices_raw <- tq_get(ndx_tbl$Symbol, from = start_date, to = end_date)

if (nrow(prices_raw) == 0) stop("下载失败：无历史数据。")

# -------- 3) 计算“200 个交易日”涨幅（使用 Adjusted 更稳妥） --------
# 每只股票按交易日排序；用 adjusted / lag(adjusted, 200) - 1，取最近一行
returns_200d <- prices_raw %>%
  arrange(symbol, date) %>%
  group_by(symbol) %>%
  mutate(ret_200d = adjusted / dplyr::lag(adjusted, 200) - 1) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(symbol, date, ret_200d) %>%
  mutate(ret_200d_pct = round(ret_200d * 100, 2)) %>%
  arrange(desc(ret_200d_pct))

# -------- 4) 导出 CSV --------
dir.create("ndx_exports", showWarnings = FALSE)
write_csv(prices_raw,  file.path("ndx_exports", "nasdaq100_prices_recent.csv"))
write_csv(returns_200d, file.path("ndx_exports", "nasdaq100_top_returns_200d.csv"))

# -------- 5) 预览前 20 --------
top20 <- returns_200d %>% filter(!is.na(ret_200d)) %>% slice_max(order_by = ret_200d_pct, n = 20)
print(top20, n = 20)

# 可选：简单柱状图
# library(ggplot2)
# ggplot(top20, aes(x = reorder(symbol, ret_200d_pct), y = ret_200d_pct)) +
#   geom_col() + coord_flip() +
#   labs(title = "Nasdaq-100：过去200个交易日涨幅Top 20", x = "代码", y = "涨幅(%)")

