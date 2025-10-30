# 如果没装过请先装：
# install.packages(c("tidyquant","dplyr","readr","lubridate"))

library(tidyquant)
library(dplyr)
library(readr)
library(lubridate)

# -------- 有了 ndx_tbl（包含列 Symbol）后，直接跑 --------
start_date <- Sys.Date() - 300   # 取 300 天自然日，通常足够覆盖 200 个交易日
end_date   <- Sys.Date()

# 1) 批量下载日线（OHLCV + adjusted）
prices_raw <- tq_get(ndx_tbl$Symbol, from = start_date, to = end_date)

# 去重（以防个别代码出现重复日期行）
prices_raw <- prices_raw %>% distinct(symbol, date, .keep_all = TRUE)

# 2) 为每只股票保留“最近 200 个交易日”的记录
prices_200d <- prices_raw %>%
  arrange(symbol, date) %>%
  group_by(symbol) %>%
  slice_tail(n = 200) %>%
  ungroup()

# 3) 看看每只股票拿到了多少条（应为 200；不足 200 的需要把 start_date 再往前推）
coverage <- prices_200d %>%
  count(symbol, name = "rows") %>%
  arrange(rows, symbol)

print(head(prices_200d))
print(coverage %>% arrange(rows) %>% head(15))  # 最少的15只，检查是否不足200

# 4) 导出文件
dir.create("ndx_exports", showWarnings = FALSE)
write_csv(prices_200d, file.path("ndx_exports", "nasdaq100_prices_last_200_trading_days.csv"))
write_csv(coverage,   file.path("ndx_exports", "nasdaq100_200d_coverage_check.csv"))

message("✅ 已导出：ndx_exports/nasdaq100_prices_last_200_trading_days.csv")
message("✅ 已导出：ndx_exports/nasdaq100_200d_coverage_check.csv")
