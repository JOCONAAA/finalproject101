library(tidyverse)


# ----------------------------------------------------------
# 第 1 步：讀資料（組員清好的每站每小時資料，34 站）
# ----------------------------------------------------------
df <- read_csv("data_clean/youbike_stations_202606_09.csv")


# ----------------------------------------------------------
# 第 2 步：算前 1、2 小時的借車量和還車量（lag）
# ----------------------------------------------------------
df <- df %>%
  arrange(yb_station, datetime) %>%
  group_by(yb_station) %>%
  mutate(
    rent_lag_1h   = lag(rent_count, 1),
    rent_lag_2h   = lag(rent_count, 2),
    return_lag_1h = lag(return_count, 1),
    return_lag_2h = lag(return_count, 2)
  )

# 颱風那段（7/10 7點 ~ 7/12 6點）被刪掉了，
# 所以 7/12 7點、8點 的「前 1、2 小時」會接到颱風前的資料，這兩個小時也刪掉
df <- df %>%
  filter(!(date == ymd("2026-07-12") & hour %in% c(7, 8)))

# lag 是空值的列（每站最前面幾個小時）也刪掉，讓所有模型用同一批資料比較
df <- df %>%
  filter(!is.na(rent_lag_2h), !is.na(return_lag_2h),
         !is.na(mrt_entry_lag_1h), !is.na(mrt_exit_lag_1h))


# ----------------------------------------------------------
# 第 3 步：照時間切資料
#   train      ：6/1–8/17   拿來訓練
#   validation ：8/18–8/31  拿來比哪個模型、哪組變數比較好
#   test       ：9/1–9/30   先不碰，最後才用（在 03 檔）
# ----------------------------------------------------------
train <- df %>% filter(date <  ymd("2026-08-18"))
val   <- df %>% filter(date >= ymd("2026-08-18"), date < ymd("2026-09-01"))


# ----------------------------------------------------------
# 第 4 步：把每組變數的公式直接寫出來
#
#   G1 時間：幾點、是不是上班日（is_holiday = 1 是週末或國定假日）、哪一站
#   G2 +天氣：氣溫、濕度、雨量、風速
#   G3 +捷運：所屬捷運站前 1 小時的進出站人次
#   G4 +lag ：這站前 1、2 小時的借車量（或還車量）
#   G5 不加捷運：時間 + 天氣 + lag
#      第一次比的時候 G2 → G3 看起來捷運沒幫助，
#      所以多跑這組，確認有 lag 的時候把捷運拿掉會不會變差
#
#   線性迴歸：所有站共用同一條每日曲線
#   交互作用：factor(hour) * yb_station，讓每站有自己的每日曲線
#   Poisson ：公式跟交互作用一樣，只是換成 Poisson（借還量是次數）
# ----------------------------------------------------------

# ---- 借車量 ----
rent_linear <- list(
  "G1 時間"  = rent_count ~ factor(hour) + is_holiday + yb_station,
  "G2 +天氣" = rent_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh,
  "G3 +捷運" = rent_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h,
  "G4 +lag"  = rent_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h +
                 rent_lag_1h + rent_lag_2h,
  "G5 -捷運" = rent_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 rent_lag_1h + rent_lag_2h
)

rent_interaction <- list(
  "G1 時間"  = rent_count ~ factor(hour) * yb_station + factor(hour) * is_holiday,
  "G2 +天氣" = rent_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh,
  "G3 +捷運" = rent_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h,
  "G4 +lag"  = rent_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h +
                 rent_lag_1h + rent_lag_2h,
  "G5 -捷運" = rent_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 rent_lag_1h + rent_lag_2h
)

# ---- 還車量 ----
return_linear <- list(
  "G1 時間"  = return_count ~ factor(hour) + is_holiday + yb_station,
  "G2 +天氣" = return_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh,
  "G3 +捷運" = return_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h,
  "G4 +lag"  = return_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h +
                 return_lag_1h + return_lag_2h,
  "G5 -捷運" = return_count ~ factor(hour) + is_holiday + yb_station +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 return_lag_1h + return_lag_2h
)

return_interaction <- list(
  "G1 時間"  = return_count ~ factor(hour) * yb_station + factor(hour) * is_holiday,
  "G2 +天氣" = return_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh,
  "G3 +捷運" = return_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h,
  "G4 +lag"  = return_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 mrt_entry_lag_1h + mrt_exit_lag_1h +
                 return_lag_1h + return_lag_2h,
  "G5 -捷運" = return_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                 temp_c + rh_pct + precip_mm + wind_kmh +
                 return_lag_1h + return_lag_2h
)


# ----------------------------------------------------------
# 第 5 步：算誤差的方法（Ch3 lab Extension 的寫法）
#   RMSE：平均差幾台，差很多的那幾次會被放大
#   MAE ：平均差幾台，每次都一樣看待
# ----------------------------------------------------------
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
mae  <- function(y, yhat) mean(abs(y - yhat))


# ----------------------------------------------------------
# 第 6 步：每個模型都用 train 訓練，再看在 validation 上差多少（for 迴圈，照 Ch5 lab）
#   Poisson 比較慢，全部跑完大約 30–40 分鐘
# ----------------------------------------------------------
results <- data.frame()

# 借車量：線性迴歸
for (g in names(rent_linear)) {
  fit  <- lm(rent_linear[[g]], data = train)
  pred <- predict(fit, newdata = val)
  results <- rbind(results, data.frame(target = "借車量", model = "線性迴歸", group = g,
                                       train_RMSE = round(rmse(train$rent_count, predict(fit, newdata = train)), 2),
                                       val_RMSE   = round(rmse(val$rent_count, pred), 2),
                                       val_MAE    = round(mae(val$rent_count, pred), 2)))
}

# 借車量：交互作用
for (g in names(rent_interaction)) {
  fit  <- lm(rent_interaction[[g]], data = train)
  pred <- predict(fit, newdata = val)
  results <- rbind(results, data.frame(target = "借車量", model = "交互作用", group = g,
                                       train_RMSE = round(rmse(train$rent_count, predict(fit, newdata = train)), 2),
                                       val_RMSE   = round(rmse(val$rent_count, pred), 2),
                                       val_MAE    = round(mae(val$rent_count, pred), 2)))
}

# 借車量：Poisson（type = "response" 才會是台數）
for (g in names(rent_interaction)) {
  fit  <- glm(rent_interaction[[g]], data = train, family = poisson)
  pred <- predict(fit, newdata = val, type = "response")
  results <- rbind(results, data.frame(target = "借車量", model = "Poisson", group = g,
                                       train_RMSE = round(rmse(train$rent_count, predict(fit, newdata = train, type = "response")), 2),
                                       val_RMSE   = round(rmse(val$rent_count, pred), 2),
                                       val_MAE    = round(mae(val$rent_count, pred), 2)))
}

# 還車量：線性迴歸
for (g in names(return_linear)) {
  fit  <- lm(return_linear[[g]], data = train)
  pred <- predict(fit, newdata = val)
  results <- rbind(results, data.frame(target = "還車量", model = "線性迴歸", group = g,
                                       train_RMSE = round(rmse(train$return_count, predict(fit, newdata = train)), 2),
                                       val_RMSE   = round(rmse(val$return_count, pred), 2),
                                       val_MAE    = round(mae(val$return_count, pred), 2)))
}

# 還車量：交互作用
for (g in names(return_interaction)) {
  fit  <- lm(return_interaction[[g]], data = train)
  pred <- predict(fit, newdata = val)
  results <- rbind(results, data.frame(target = "還車量", model = "交互作用", group = g,
                                       train_RMSE = round(rmse(train$return_count, predict(fit, newdata = train)), 2),
                                       val_RMSE   = round(rmse(val$return_count, pred), 2),
                                       val_MAE    = round(mae(val$return_count, pred), 2)))
}

# 還車量：Poisson
for (g in names(return_interaction)) {
  fit  <- glm(return_interaction[[g]], data = train, family = poisson)
  pred <- predict(fit, newdata = val, type = "response")
  results <- rbind(results, data.frame(target = "還車量", model = "Poisson", group = g,
                                       train_RMSE = round(rmse(train$return_count, predict(fit, newdata = train, type = "response")), 2),
                                       val_RMSE   = round(rmse(val$return_count, pred), 2),
                                       val_MAE    = round(mae(val$return_count, pred), 2)))
}


# ----------------------------------------------------------
# 第 7 步：看結果
# ----------------------------------------------------------
# 對照組：什麼都不預測，每次都猜 train 的平均，validation 會差多少
print(round(rmse(val$rent_count,   mean(train$rent_count)), 2))     # 借車量
print(round(rmse(val$return_count, mean(train$return_count)), 2))   # 還車量

print(results)

# 存起來，之後做簡報會用到
write_csv(results, "outputs/validation_results.csv")
