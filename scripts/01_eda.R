library(tidyverse)

# 1. Read data & ensure outputs folder exists
df <- read_csv("data_clean/youbike_stations_202606_09.csv")
dir.create("outputs", showWarnings = FALSE)

# ==========================================================
# Plot 1: Hourly Average Rentals vs. Returns (Weekday vs. Holiday)
# ==========================================================
p1_data <- df %>%
  mutate(day_type = ifelse(is_holiday == 1, "Holiday / Weekend", "Weekday")) %>%
  mutate(day_type = factor(day_type, levels = c("Weekday", "Holiday / Weekend"))) %>%
  group_by(day_type, hour) %>%
  summarise(
    avg_rent   = mean(rent_count),
    avg_return = mean(return_count),
    .groups = "drop"
  )

p1 <- ggplot(p1_data, aes(x = hour)) +
  geom_line(aes(y = avg_rent,   color = "Rentals"), linewidth = 1) +
  geom_line(aes(y = avg_return, color = "Returns"), linewidth = 1, linetype = "dashed") +
  facet_wrap(~ day_type) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_color_manual(values = c("Rentals" = "#E63946", "Returns" = "#457B9D")) +
  labs(
    title = "Hourly Average Rentals vs. Returns: Weekday vs. Holiday",
    x = "Hour of Day",
    y = "Average Bikes per Hour",
    color = NULL
  ) +
  theme_minimal()

print(p1)
ggsave("outputs/eda_1_hour_holiday.png", p1, width = 9, height = 4, bg = "white")

# ==========================================================
# Plot 2: Average Hourly Rentals by Exit (Same MRT Station)
# ==========================================================
p2_data <- df %>%
  filter(mrt_station %in% c("信義安和", "象山", "大安")) %>%
  mutate(
    mrt_en = case_when(
      mrt_station == "信義安和" ~ "Xinyi Anhe",
      mrt_station == "象山"     ~ "Xiangshan",
      mrt_station == "大安"     ~ "Daan"
    ),
    exit_num   = str_extract(yb_station, "\\d+"),
    station_en = paste0(mrt_en, " (Exit ", exit_num, ")")
  ) %>%
  group_by(mrt_en, station_en) %>%
  summarise(avg_rent = mean(rent_count), .groups = "drop")

p2 <- ggplot(p2_data, aes(x = reorder(station_en, avg_rent), y = avg_rent, fill = mrt_en)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Average Hourly Rentals by Exit (Same MRT Station)",
    x = NULL,
    y = "Average Rentals per Hour",
    fill = "MRT Station"
  ) +
  theme_minimal()

print(p2)
ggsave("outputs/eda_2_station_diff.png", p2, width = 8, height = 4.5, bg = "white")

# ==========================================================
# Plot 3: Hourly Average Rentals (No Rain vs. Rain)
# ==========================================================
p3_data <- df %>%
  mutate(weather = ifelse(precip_mm > 0, "Rain", "No Rain")) %>%
  group_by(weather, hour) %>%
  summarise(avg_rent = mean(rent_count), .groups = "drop")

p3 <- ggplot(p3_data, aes(x = hour, y = avg_rent, color = weather)) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_color_manual(values = c("No Rain" = "#F4A261", "Rain" = "#2A9D8F")) +
  labs(
    title = "Hourly Average Rentals: No Rain vs. Rain",
    x = "Hour of Day",
    y = "Average Rentals per Hour",
    color = NULL
  ) +
  theme_minimal()

print(p3)
ggsave("outputs/eda_3_rain_effect.png", p3, width = 8, height = 4, bg = "white")