library(dplyr)
library(ggplot2)
library(lubridate)
library(readr)
library(scales)

# ── LOAD RAW DATA ───────────────────────────────────────────
raw_pm25 <- read_csv(
  "C:/Users/tatev/Desktop/Yerevan Air/R/15.06.26/Figure 3/final_pm25_readings_2023_2026.csv"
)

# Daily averages from raw observations
daily_pm25 <- raw_pm25 %>%
  mutate(
    timestamp = ymd_hms(timestamp),
    Date = as.Date(timestamp)
  ) %>%
  group_by(Date) %>%
  summarise(
    Daily_Mean = mean(pm25, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Date)

# ── LOAD WEEKLY DATA ───────────────────────────────────────
weekly_pm25 <- read_csv(
  "C:/Users/tatev/Desktop/Yerevan Air/R/15.06.26/Figure 3/pm25_weekly_average.csv"
) %>%
  mutate(
    week_start = as.Date(week_start)
  )

# Find coordinates for the direct label (placing it at the last valid data point)
label_data <- weekly_pm25 %>% 
  filter(!is.na(pm25_weekly_mean) & !is.na(week_start)) %>% 
  filter(week_start == max(week_start))

# ── PLOT ───────────────────────────────────────────────────
if(!is.null(dev.list())) dev.off()

gradient_trend_plot <- ggplot() +
  
  # 1. Background Daily Profile (Mapped to the Gradient Color Bar)
  geom_line(
    data = daily_pm25,
    aes(x = Date, y = Daily_Mean, color = Daily_Mean, group = 1),
    linewidth = 0.5,
    alpha = 0.75
  ) +
  
  # 2. Foreground Weekly Moving Trend (Solid Black Anchor Line)
  geom_line(
    data = weekly_pm25,
    aes(x = week_start, y = pm25_weekly_mean, group = 1),
    color = "#111111", # Sharp, crisp off-black
    linewidth = 1.3
  ) +
  
  # 3. Direct Label for the Weekly Line
  geom_text(
    data = label_data,
    aes(x = week_start, y = pm25_weekly_mean, label = "Weekly Trend"),
    hjust = -0.1,         # Push text slightly to the right of the line end
    vjust = 0.5,
    fontface = "bold",
    size = 3.2,
    color = "#111111"
  ) +
  
  scale_color_gradientn(
    colors = c("#7B9CB5", "#E88A5D", "#A61C1C"),
    name = expression(bold(Daily~~PM[2.5]~~(mu*g/m^3)))
  ) +
  
  scale_x_date(
    breaks = as.Date(c("2023-01-01", "2024-01-01", "2025-01-01", "2026-01-01")),
    labels = c("2023", "2024", "2025", "2026"),
    limits = c(as.Date("2023-01-01"), max(daily_pm25$Date, na.rm = TRUE) + days(45)),
    expand = c(0.01, 0.01)
  ) +
  scale_y_continuous(
    limits = c(0, max(daily_pm25$Daily_Mean, na.rm = TRUE) * 1.05),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "#EAEAEA", linewidth = 0.5),
    panel.grid.major.y = element_blank(),
    
    axis.line.x = element_line(color = "#222222", linewidth = 0.6),
    axis.ticks.x = element_line(color = "#222222", linewidth = 0.6),
    
    axis.text.x = element_text(face = "bold", color = "#333333"),
    axis.text.y = element_text(color = "#444444"),
    axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
    
    legend.position = "bottom",
    legend.key.width = unit(1.8, "cm"),
    legend.title = element_text(size = 9.5),
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(color = "#555555", size = 9.5, margin = margin(b = 15))
  ) +
  
  labs(
    title = "Ambient PM2.5 Concentrations in Yerevan",
    x = "Year",
    y = expression(bold(PM[2.5]~~Concentration~~(mu*g/m^3)))
  )

print(gradient_trend_plot)