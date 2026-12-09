library(data.table)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# ==========================================
# 1. 設定 10 個目標捷運站
# ==========================================
target_yb <- c(
  "捷運大安森林公園站", "捷運大安站", "捷運忠孝新生站", "捷運忠孝復興站",
  "捷運忠孝敦化站", "捷運國父紀念館站", "捷運市政府站",
  "捷運信義安和站", "捷運[台臺]北101/世貿站", "捷運象山站"
)
yb_pattern <- paste(target_yb, collapse = "|")

target_mrt <- c(
  "忠孝新生", "忠孝復興", "忠孝敦化", "國父紀念館", "市政府",
  "大安森林公園", "大安", "信義安和", "台北101/世貿", "象山"
)
# 篩選北捷時同時相容「台」與「臺」
target_mrt_raw <- c(target_mrt, "臺北101/世貿")

# ==========================================
# 2. 清洗天氣資料 (Open-Meteo, GMT+8)
# ==========================================
weather_clean <- fread(
  "data_raw/open-meteo-25.06N121.52E6m (2).csv",
  skip = 3,
  colClasses = list(character = "time")
) %>%
  rename(
    temp_c    = `temperature_2m (°C)`,
    rh_pct    = `relative_humidity_2m (%)`,
    precip_mm = `precipitation (mm)`,
    wind_kmh  = `wind_speed_10m (km/h)`
  ) %>%
  mutate(
    date = as.Date(substr(time, 1, 10)),
    hour = as.integer(substr(time, 12, 13))
  ) %>%
  select(date, hour, temp_c, rh_pct, precip_mm, wind_kmh)

cat("天氣資料日期範圍：", as.character(min(weather_clean$date)), "～", as.character(max(weather_clean$date)), "\n")

# ==========================================
# 3. 批次清洗 4 個月 YouBike 租借紀錄 (只讀 4 欄，速度快且省記憶體)
# ==========================================
yb_files <- c(
  "data_raw/YouBike2.0票證刷卡資料_202606.csv",
  "data_raw/YouBike2.0票證刷卡資料_202607.csv",
  "data_raw/202608.csv",
  "data_raw/202609.csv"
)

clean_one_yb <- function(file_path) {
  message("正在處理 YouBike：", basename(file_path))
  dt <- fread(
    file_path,
    select = c("rent_time", "rent_station", "return_time", "return_station"),
    colClasses = "character",
    encoding = "UTF-8"
  )
  
  # 每小時借出量
  rent_dt <- dt[grepl(yb_pattern, rent_station), .(rent_time, rent_station)]
  rent_dt[, `:=`(
    station = str_extract(rent_station, yb_pattern) %>%
      str_replace_all("臺", "台") %>%
      str_remove("^捷運") %>%
      str_remove("站$"),
    date = as.Date(substr(rent_time, 1, 10)),
    hour = as.integer(substr(rent_time, 12, 13))
  )]
  rent_hourly <- rent_dt[, .(rent_count = .N), by = .(station, date, hour)]
  
  # 每小時歸還量
  ret_dt <- dt[grepl(yb_pattern, return_station), .(return_time, return_station)]
  ret_dt[, `:=`(
    station = str_extract(return_station, yb_pattern) %>%
      str_replace_all("臺", "台") %>%
      str_remove("^捷運") %>%
      str_remove("站$"),
    date = as.Date(substr(return_time, 1, 10)),
    hour = as.integer(substr(return_time, 12, 13))
  )]
  ret_hourly <- ret_dt[, .(return_count = .N), by = .(station, date, hour)]
  
  res <- full_join(as_tibble(rent_hourly), as_tibble(ret_hourly), by = c("station", "date", "hour"))
  rm(dt, rent_dt, ret_dt, rent_hourly, ret_hourly); gc() # 釋放記憶體
  return(res)
}

yb_all <- bind_rows(lapply(yb_files, clean_one_yb)) %>%
  filter(date >= as.Date("2026-06-01"), date <= as.Date("2026-09-30")) %>%
  group_by(station, date, hour) %>%
  summarise(
    rent_count   = sum(rent_count, na.rm = TRUE),
    return_count = sum(return_count, na.rm = TRUE),
    .groups = "drop"
  )

# ==========================================
# 4. 批次清洗 4 個月北捷分時進出站人次
# ==========================================
mrt_files <- c(
  "data_raw/臺北捷運每日分時各站OD流量統計資料_202606.csv",
  "data_raw/臺北捷運每日分時各站OD流量統計資料_202607.csv",
  "data_raw/臺北捷運每日分時各站OD流量統計資料_202608.csv",
  "data_raw/臺北捷運每日分時各站OD流量統計資料_202609.csv"
)

clean_one_mrt <- function(file_path) {
  message("正在處理北捷 OD：", basename(file_path))
  dt <- fread(file_path, encoding = "UTF-8")
  
  exit_dt  <- dt[出站 %in% target_mrt_raw, .(mrt_exit  = sum(人次, na.rm = TRUE)), by = .(日期, 時段, station = 出站)]
  entry_dt <- dt[進站 %in% target_mrt_raw, .(mrt_entry = sum(人次, na.rm = TRUE)), by = .(日期, 時段, station = 進站)]
  
  res <- full_join(as_tibble(exit_dt), as_tibble(entry_dt), by = c("日期", "時段", "station")) %>%
    mutate(
      station = str_replace_all(station, "臺", "台"),
      date    = as.Date(as.character(日期)),
      hour    = as.integer(時段)
    ) %>%
    select(station, date, hour, mrt_entry, mrt_exit)
  
  rm(dt, exit_dt, entry_dt); gc() # 釋放記憶體
  return(res)
}

mrt_all <- bind_rows(lapply(mrt_files, clean_one_mrt)) %>%
  group_by(station, date, hour) %>%
  summarise(
    mrt_entry = sum(mrt_entry, na.rm = TRUE),
    mrt_exit  = sum(mrt_exit, na.rm = TRUE),
    .groups = "drop"
  )

# ==========================================
# 5. 建立完整時間網格並合併三份資料 + 建立滯後項 (Lag)
# ==========================================
full_grid <- expand_grid(
  station = target_mrt,
  date    = seq(as.Date("2026-06-01"), as.Date("2026-09-30"), by = "1 day"),
  hour    = 0:23
)

final_df <- full_grid %>%
  left_join(yb_all, by = c("station", "date", "hour")) %>%
  left_join(mrt_all, by = c("station", "date", "hour")) %>%
  left_join(weather_clean, by = c("date", "hour")) %>%
  mutate(
    across(c(rent_count, return_count, mrt_entry, mrt_exit), ~ replace_na(as.integer(.x), 0L)),
    net_demand = return_count - rent_count,  # 負數=缺車(需補車), 正數=滿位(需清車)
    datetime   = sprintf("%s %02d:00:00", date, hour),
    month      = month(date),
    weekday    = wday(date, week_start = 1), # 1=週一, 7=週日
    is_weekend = as.integer(weekday >= 6)
  ) %>%
  arrange(station, date, hour) %>%
  group_by(station) %>%
  mutate(
    net_lag_1h = lag(net_demand, 1),
    net_lag_2h = lag(net_demand, 2),
    net_lag_3h = lag(net_demand, 3)
  ) %>%
  ungroup() %>%
  select(
    station, datetime, date, month, hour, weekday, is_weekend,
    rent_count, return_count, net_demand,
    net_lag_1h, net_lag_2h, net_lag_3h,
    mrt_entry, mrt_exit,
    temp_c, rh_pct, precip_mm, wind_kmh
  )

# ==========================================
# 6. 輸出乾淨檔 & 品質檢查
# ==========================================
dir.create("data_clean", showWarnings = FALSE)
fwrite(final_df, "data_clean/youbike_mrt_weather_202606_09.csv")

cat("\n========== 清洗完成檢查 ==========\n")
cat("總筆數（應為 29,280）：", nrow(final_df), "\n\n")
cat("各欄位遺失值數量（除 lag 前幾小時外，天氣應為 0）：\n")
print(colSums(is.na(final_df)))
cat("\n各站點總計摘要（確認 10 站都有抓到資料）：\n")
print(
  final_df %>%
    group_by(station) %>%
    summarise(
      total_rent = sum(rent_count),
      total_return = sum(return_count),
      total_mrt_exit = sum(mrt_exit)
    ),
  n = 10
)
