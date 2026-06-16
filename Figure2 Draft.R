library(dplyr)
library(ggplot2)
library(lubridate)
library(stringr)

# 1. Read and clean data ───────────────────────────────────────────────────────
sensors <- read.csv("C:/Users/tatev/Desktop/Yerevan Air/R/15.06.26/Figure 2/sensors (1).csv")

sensors$first <- as.POSIXct(sensors$first_measurement_time)
sensors$last  <- as.POSIXct(sensors$last_measurement_time)

allowed_providers <- c(
  "purple_air",
  "yerevan_gis",
  "clarity"
)

sensors <- sensors %>%
  filter(provider %in% allowed_providers)

sensors_time_clean <- sensors %>%
  mutate(
    provider_clean = case_when(
      provider == "clarity"     ~ "Residential Clarity Sensors",
      provider == "yerevan_gis" ~ "Municipality Construction Clarity Sensors",
      provider == "purple_air"  ~ "PurpleAir",
      TRUE ~ stringr::str_to_title(gsub("[_-]", " ", provider))
    )
  ) %>%
  filter(!is.na(first) & !is.na(last))

# 2. Create daily sequence ────
days <- seq(
  min(sensors_time_clean$first, na.rm = TRUE),
  max(sensors_time_clean$last, na.rm = TRUE),
  by = "day"
)

unique_providers <- unique(sensors_time_clean$provider_clean)

# 3. Compute active sensors per day per provider ──────────────────────────────
df_list <- lapply(unique_providers, function(p) {
  sub_sensors <- sensors_time_clean[sensors_time_clean$provider_clean == p, ]
  
  active_count <- sapply(days, function(d) {
    sum(sub_sensors$first <= d & sub_sensors$last >= d, na.rm = TRUE)
  })
  
  data.frame(date = days, provider = p, active_sensors = active_count)
})

df_time <- do.call(rbind, df_list)

# 4. Reorder providers (largest contribution at bottom of stack) ──────────────
provider_order <- df_time %>%
  group_by(provider) %>%
  summarise(max_active = max(active_sensors, na.rm = TRUE)) %>%
  arrange(desc(max_active)) %>%
  pull(provider)

df_time$provider <- factor(df_time$provider, levels = provider_order)

# 5. Filter timeline (from 2023 onward) ───────────────────────────────────────
df_time <- df_time %>%
  filter(date >= as.POSIXct("2023-01-01"))

stacked_total_plot <- ggplot(df_time, aes(x = date, y = active_sensors, fill = provider)) +
  
  geom_area(position = "stack", alpha = 0.88, color = NA) +
  
  scale_x_datetime(
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = c(0.01, 0.01)
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  scale_fill_manual(
    name = "Monitoring Network",
    values = c(
      "Municipality Construction Clarity Sensors" = "#03045E",
      "Residential Clarity Sensors"               = "#D81B60",  
      "PurpleAir"                                 = "#6A0DAD"   
    )
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#ECECEC", linewidth = 0.4),
    
    plot.title    = element_text(face = "bold", size = 12, color = "#111111", margin = margin(b = 6)),
    axis.title.x  = element_text(face = "bold", size = 9, color = "#222222", margin = margin(t = 8)),
    axis.title.y  = element_text(face = "bold", size = 9, color = "#222222", margin = margin(r = 8)),
    axis.text     = element_text(size = 8.5, color = "#444444"),
    
    legend.position = "right",
    legend.title    = element_text(face = "bold", size = 9),
    legend.text     = element_text(size = 8.5),
    legend.spacing.y = unit(0.15, "cm")
  ) +
  
  labs(
    title = "Temporal Coverage of the Yerevan Air Quality Sensor Network",
    x = "Timeline",
    y = "Total Active Monitoring Units"
  )

print(stacked_total_plot)

# 7. SAVE FILE ────────────────────────────────────────────────────────────────
ggsave(
  filename = "C:/Users/tatev/Desktop/Yerevan Air/R/15.06.26/Figure 2/Yerevan_Total_Network_Stacked_2022.png",
  plot = stacked_total_plot,
  width = 11,
  height = 6,
  dpi = 800
)