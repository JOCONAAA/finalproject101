# ==========================================================
# 03_final_test.R  最終模型
# Poisson 迴歸 + 時間 + 天氣 + 前 1、2 小時的使用量（不含捷運）
# ==========================================================

library(tidyverse)


# ----------------------------------------------------------
# 第 1 步：讀資料、算前 1、2 小時的借車量和還車量（跟 02 一樣）
# ----------------------------------------------------------
df <- read_csv("data_clean/youbike_stations_202606_09.csv")

df <- df %>%
  arrange(yb_station, datetime) %>%
  group_by(yb_station) %>%
  mutate(
    rent_lag_1h   = lag(rent_count, 1),
    rent_lag_2h   = lag(rent_count, 2),
    return_lag_1h = lag(return_count, 1),
    return_lag_2h = lag(return_count, 2)
  )

# 颱風後的 7/12 7點、8點 會接到颱風前的資料，刪掉
df <- df %>%
  filter(!(date == ymd("2026-07-12") & hour %in% c(7, 8)))

# lag 是空值的列刪掉（跟 02 用同一批資料）
df <- df %>%
  filter(!is.na(rent_lag_2h), !is.na(return_lag_2h),
         !is.na(mrt_entry_lag_1h), !is.na(mrt_exit_lag_1h))


# ----------------------------------------------------------
# 第 2 步：切資料
#   train：6/1–8/31
#   test ：9/1–9/30
# ----------------------------------------------------------
train <- df %>% filter(date <  ymd("2026-09-01"))
test  <- df %>% filter(date >= ymd("2026-09-01"))


# ----------------------------------------------------------
# 第 3 步：訓練最終模型，預測 test
# ----------------------------------------------------------
fit_rent <- glm(rent_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                  temp_c + rh_pct + precip_mm + wind_kmh +
                  rent_lag_1h + rent_lag_2h,
                data = train, family = poisson)

fit_return <- glm(return_count ~ factor(hour) * yb_station + factor(hour) * is_holiday +
                    temp_c + rh_pct + precip_mm + wind_kmh +
                    return_lag_1h + return_lag_2h,
                  data = train, family = poisson)

test$pred_rent   <- predict(fit_rent,   newdata = test, type = "response")
test$pred_return <- predict(fit_return, newdata = test, type = "response")


# ----------------------------------------------------------
# 第 4 步：最終結果
#   R² 照 Ch3 講義：1 - RSS/TSS，TSS 用 9 月自己的平均
# ----------------------------------------------------------
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
mae  <- function(y, yhat) mean(abs(y - yhat))

final <- data.frame(
  target        = c("借車量", "還車量"),
  baseline_RMSE = c(rmse(test$rent_count,   mean(train$rent_count)),
                    rmse(test$return_count, mean(train$return_count))),
  test_RMSE     = c(rmse(test$rent_count,   test$pred_rent),
                    rmse(test$return_count, test$pred_return)),
  test_MAE      = c(mae(test$rent_count,    test$pred_rent),
                    mae(test$return_count,  test$pred_return))
)
# R² = 1 - RSS/TSS（Ch3 教的）
# RSS：模型預測的誤差平方加總；TSS：跟 9 月平均比的誤差平方加總
rss_rent   <- sum((test$rent_count - test$pred_rent)^2)
tss_rent   <- sum((test$rent_count - mean(test$rent_count))^2)
rss_return <- sum((test$return_count - test$pred_return)^2)
tss_return <- sum((test$return_count - mean(test$return_count))^2)
final$R2 <- c(1 - rss_rent / tss_rent, 1 - rss_return / tss_return)

print(final)
write_csv(final, "outputs/test_results.csv")


# ----------------------------------------------------------
# 第 5 步：畫圖：預測 vs 實際
# ----------------------------------------------------------
# 挑 9 月借車量最多的站：捷運信義安和站(4號出口)，看 9/7–9/13 這一週
plot_data <- test %>%
  filter(yb_station == "捷運信義安和站(4號出口)",
         date >= ymd("2026-09-07"), date <= ymd("2026-09-13"))

# 紅線是實際，藍線是預測
# 借車量
p_rent <- ggplot(plot_data, aes(x = datetime)) +
  geom_line(aes(y = rent_count), color = "red") +
  geom_line(aes(y = pred_rent),  color = "blue") +
  labs(title = "Rentals: actual (red) vs predicted (blue), Sep 7-13",
       x = NULL, y = "Bikes per hour")
print(p_rent)
ggsave("outputs/test_rent.png", p_rent, width = 10, height = 4)

# 還車量
p_return <- ggplot(plot_data, aes(x = datetime)) +
  geom_line(aes(y = return_count), color = "red") +
  geom_line(aes(y = pred_return),  color = "blue") +
  labs(title = "Returns: actual (red) vs predicted (blue), Sep 7-13",
       x = NULL, y = "Bikes per hour")
print(p_return)
ggsave("outputs/test_return.png", p_return, width = 10, height = 4)
