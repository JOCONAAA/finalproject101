library(data.table)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# ==========================================
# 1. 設定 10 個目標捷運站與假日清單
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
target_mrt_raw <- c(target_mrt, "臺北101/世貿")

holidays_2026 <- as.Date(c("2026-06-19", "2026-09-25", "2026-09-28"))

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

# ==========================================
# 3. 批次清洗 4 個月 YouBike（保留完整單一站名 + 檢查 return 空值）
# ==========================================
yb_files <- c(
  "data_raw/YouBike2.0票證刷卡資料_202606.csv",
  "data_raw/YouBike2.0票證刷卡資料_202607.csv",
  "data_raw/202608.csv",
  "data_raw/202609.csv"
)

na_audit_list <- list()

clean_one_yb <- function(file_path) {
  message("正在處理 YouBike：", basename(file_path))
  dt <- fread(
    file_path,
    select = c("rent_time", "rent_station", "return_time", "return_station"),
    colClasses = "character",
    encoding = "UTF-8"
  )
  
  # 檢查 raw data 的 return_station、return_time 空值
  na_audit_list[[basename(file_path)]] <<- tibble(
    file              = basename(file_path),
    total_rows        = nrow(dt),
    na_return_station = sum(is.na(dt$return_station) | trimws(dt$return_station) == ""),
    na_return_time    = sum(is.na(dt$return_time)    | trimws(dt$return_time) == "")
  )
  
  # 每站每小時借出量（保留完整站名）
  rent_dt <- dt[
    !is.na(rent_time) & trimws(rent_time) != "" & grepl(yb_pattern, rent_station),
    .(rent_time, rent_station)
  ]
  rent_dt[, `:=`(
    yb_station = str_replace_all(rent_station, "臺", "台"),
    date       = as.Date(substr(rent_time, 1, 10)),
    hour       = as.integer(substr(rent_time, 12, 13))
  )]
  rent_hourly <- rent_dt[, .(rent_count = .N), by = .(yb_station, date, hour)]
  
  # 每站每小時歸還量（保留完整站名）
  ret_dt <- dt[
    !is.na(return_time) & trimws(return_time) != "" & grepl(yb_pattern, return_station),
    .(return_time, return_station)
  ]
  ret_dt[, `:=`(
    yb_station = str_replace_all(return_station, "臺", "台"),
    date       = as.Date(substr(return_time, 1, 10)),
    hour       = as.integer(substr(return_time, 12, 13))
  )]
  ret_hourly <- ret_dt[, .(return_count = .N), by = .(yb_station, date, hour)]
  
  res <- full_join(as_tibble(rent_hourly), as_tibble(ret_hourly), by = c("yb_station", "date", "hour"))
  rm(dt, rent_dt, ret_dt, rent_hourly, ret_hourly); gc()
  return(res)
}

yb_all <- bind_rows(lapply(yb_files, clean_one_yb)) %>%
  filter(date >= as.Date("2026-06-01"), date <= as.Date("2026-09-30")) %>%
  group_by(yb_station, date, hour) %>%
  summarise(
    rent_count   = sum(rent_count, na.rm = TRUE),
    return_count = sum(return_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    mrt_station = str_extract(yb_station, yb_pattern) %>%
      str_replace_all("臺", "台") %>%
      str_remove("^捷運") %>%
      str_remove("站$")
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
  
  exit_dt  <- dt[出站 %in% target_mrt_raw, .(mrt_exit  = sum(人次, na.rm = TRUE)), by = .(日期, 時段, mrt_station = 出站)]
  entry_dt <- dt[進站 %in% target_mrt_raw, .(mrt_entry = sum(人次, na.rm = TRUE)), by = .(日期, 時段, mrt_station = 進站)]
  
  res <- full_join(as_tibble(exit_dt), as_tibble(entry_dt), by = c("日期", "時段", "mrt_station")) %>%
    mutate(
      mrt_station = str_replace_all(mrt_station, "臺", "台"),
      date        = as.Date(as.character(日期)),
      hour        = as.integer(時段)
    ) %>%
    select(mrt_station, date, hour, mrt_entry, mrt_exit)
  
  rm(dt, exit_dt, entry_dt); gc()
  return(res)
}

mrt_all <- bind_rows(lapply(mrt_files, clean_one_mrt)) %>%
  group_by(mrt_station, date, hour) %>%
  summarise(
    mrt_entry = sum(mrt_entry, na.rm = TRUE),
    mrt_exit  = sum(mrt_exit, na.rm = TRUE),
    .groups = "drop"
  )

# ==========================================
# 5. 依各站「首次出現日期」展開完整網格（中途設站不提前補 0）
# ==========================================
station_meta <- yb_all %>%
  group_by(yb_station, mrt_station) %>%
  summarise(first_date = min(date), .groups = "drop")

full_grid <- station_meta %>%
  rowwise() %>%
  mutate(date = list(seq(first_date, as.Date("2026-09-30"), by = "1 day"))) %>%
  ungroup() %>%
  unnest(date) %>%
  mutate(hour = list(0:23)) %>%
  unnest(hour)

# ==========================================
# 6. 合併資料、建立防洩漏 Lag 特徵、排除巴威颱風停駛時段
# ==========================================
final_df <- full_grid %>%
  left_join(yb_all, by = c("yb_station", "mrt_station", "date", "hour")) %>%
  left_join(mrt_all, by = c("mrt_station", "date", "hour")) %>%
  left_join(weather_clean, by = c("date", "hour")) %>%
  mutate(
    across(c(rent_count, return_count, mrt_entry, mrt_exit), ~ replace_na(as.integer(.x), 0L)),
    net_demand = return_count - rent_count,
    datetime   = sprintf("%s %02d:00:00", date, hour),
    month      = month(date),
    weekday    = wday(date, week_start = 1),
    is_weekend = as.integer(weekday >= 6),
    is_holiday = as.integer(weekday >= 6 | date %in% holidays_2026), # 含端午、中秋、教師節
    # 颱風停駛：2026/7/10 07:00 ~ 7/12 06:00（共 48 小時全線停駛）
    is_typhoon = (datetime >= "2026-07-10 07:00:00" & datetime < "2026-07-12 07:00:00"),
    # 算 lag 前先把颱風停駛時段的淨需求設為 NA，避免復駛後錯抓 48 小時前或停駛 0 值
    net_for_lag = if_else(is_typhoon, NA_integer_, net_demand)
  ) %>%
  arrange(yb_station, date, hour) %>%
  group_by(yb_station) %>%
  mutate(
    net_lag_1h       = lag(net_for_lag, 1),
    net_lag_2h       = lag(net_for_lag, 2),
    mrt_entry_lag_1h = lag(mrt_entry, 1),
    mrt_exit_lag_1h  = lag(mrt_exit, 1)
  ) %>%
  ungroup() %>%
  filter(!is_typhoon) %>%
  select(
    yb_station, mrt_station, datetime, date, month, hour, weekday, is_weekend, is_holiday,
    rent_count, return_count, net_demand,
    net_lag_1h, net_lag_2h,
    mrt_entry_lag_1h, mrt_exit_lag_1h,
    mrt_entry, mrt_exit,
    temp_c, rh_pct, precip_mm, wind_kmh
  )

# ==========================================
# 7. 輸出新檔
# ==========================================
dir.create("data_clean", showWarnings = FALSE)
fwrite(final_df, "data_clean/youbike_stations_202606_09.csv")

cat("\n=== 1. Raw Data return_station / return_time 空值檢查 ===\n")
print(bind_rows(na_audit_list))

cat("\n=== 2. 站點總數與中途設站檢查（非 2026-06-01 起算者） ===\n")
cat("共抓出單一 YouBike 站點數：", nrow(station_meta), "\n")
late_stations <- station_meta %>% filter(first_date > as.Date("2026-06-01"))
if (nrow(late_stations) == 0) {
  cat("所有站點皆於 2026-06-01 即已存在，無中途新設站。\n")
} else {
  print(late_stations, n = 50)
}

cat("\n=== 3. 輸出檔總筆數與遺失值檢查 ===\n")
cat("總筆數：", nrow(final_df), "\n")
print(colSums(is.na(final_df)))

