# ============================================================================
# TERRAIN AIR SENSOR MAP — Yerevan
# ============================================================================

library(dplyr)
library(sf)
library(ggplot2)
library(maptiles)
library(tidyterra)
library(ggspatial)
library(cowplot)
library(scales)

options(HTTPUserAgent = "Mozilla/5.0")
options(timeout = 120)

trim_xmin <- 44.43  
trim_xmax <- 44.59  
trim_ymin <- 40.13  
trim_ymax <- 40.24  

# ── 1. DATA ────────────────────────────────────────────────
sensors <- read.csv("C:/Users/tatev/Desktop/Yerevan Air/files/sensors.csv")

sensors_all <- sensors %>%
  filter(provider %in% c("clarity", "purple_air", "yerevan_gis")) %>%
  
  filter(longitude >= trim_xmin, longitude <= trim_xmax,
         latitude  >= trim_ymin, latitude  <= trim_ymax) %>%
  
  mutate(
    install_time = as.POSIXct(first_measurement_time, format = "%Y-%m-%d %H:%M:%S"),
    install_time_num = as.numeric(install_time),
    type = case_when(
      provider == "clarity"     ~ "Residential Clarity Sensors",
      provider == "purple_air"  ~ "PurpleAir",
      provider == "yerevan_gis" ~ "Municipality Construction Clarity Sensors"
    ),
    type = factor(type, levels = c("Residential Clarity Sensors", 
                                   "Municipality Construction Clarity Sensors", 
                                   "PurpleAir")),
    district_en = case_when(
      district_slug == "ajapnyak"         ~ "Ajapnyak",
      district_slug == "arabkir"          ~ "Arabkir",
      district_slug == "avan"             ~ "Avan",
      district_slug == "kentron"          ~ "Kentron",
      district_slug == "davtashen"        ~ "Davtashen",
      district_slug == "erebuni"          ~ "Erebuni",
      district_slug == "malatia-sebastia" ~ "Malatia-Sebastia",
      district_slug == "nor-nork"         ~ "Nor Nork",
      district_slug == "nork-marash"      ~ "Nork-Marash",
      district_slug == "nubarashen"       ~ "Nubarashen",
      district_slug == "shengavit"        ~ "Shengavit",
      district_slug == "kanaker-zeytun"   ~ "Kanaker-Zeytun",
      TRUE ~ tools::toTitleCase(gsub("-", " ", district_slug))
    )
  ) %>%
  filter(install_time >= as.POSIXct("2023-01-01"))

# ── 2. SF + CLIP ───────────────────────────────────────────
sensors_sf <- st_as_sf(sensors_all, coords = c("longitude","latitude"), crs = 4326)

bbox_vals <- c(xmin=trim_xmin, xmax=trim_xmax, ymin=trim_ymin, ymax=trim_ymax)
yerevan_bbox <- st_as_sfc(st_bbox(bbox_vals, crs = 4326))
sensors_sf <- st_intersection(sensors_sf, yerevan_bbox)

# ── 3. TILES ───────────────────────────────────────────────
tiles <- get_tiles(yerevan_bbox, provider = "OpenTopoMap", zoom = 12, crop = TRUE)

# ── 4. MAIN MAP ────────────────────────────────────────────
p_main <- ggplot() +
  geom_spatraster_rgb(data = tiles, alpha = 0.88) +
  geom_sf(
    data = sensors_sf,
    aes(fill = install_time_num, shape = type),
    color = "#111111", stroke = 0.8, size = 2.1, alpha = 0.95
  ) +
  scale_shape_manual(
    name = "Monitoring Network",
    values = c("Residential Clarity Sensors" = 23,
               "Municipality Construction Clarity Sensors" = 21,
               "PurpleAir" = 24)
  ) +
  
  # ── NEW 5-STOP NO-GREEN EARTH MINERAL GRADIENT ───────────────────────────
  scale_fill_gradientn(
    name = "First Active Measurement by Year",
    colors = c(
      "#03045E",  
      "#6A0DAD",  
      "#D81B60",  
      "#F4A261",  
      "#FFEA00"   
    ),
    limits = c(as.numeric(as.POSIXct("2023-01-01")), as.numeric(as.POSIXct("2026-01-01"))),
    oob = scales::squish,
    breaks = as.numeric(as.POSIXct(c("2023-01-01","2024-01-01","2025-01-01","2026-01-01"))),
    labels = c("2023","2024","2025","2026"),
    guide = guide_colorbar(direction = "horizontal", title.position = "top",
                           barwidth = unit(6, "cm"), barheight = unit(0.4, "cm"), order = 1)
  ) +
  
  annotation_scale(location = "br", width_hint = 0.25, text_size = 7, pad_x = unit(0.4, "in")) +
  annotation_north_arrow(
    location = "br", pad_x = unit(0.4, "in"), pad_y = unit(0.4, "in"),
    height = unit(0.8, "cm"), width = unit(0.8, "cm"),
    style = north_arrow_orienteering(fill = c("grey10","white"), text_col = "grey10", text_size = 6)
  ) +
  scale_x_continuous(
    name = "Longitude",
    breaks = seq(trim_xmin + 0.02, trim_xmax - 0.02, length.out = 4),
    labels = label_dollar(prefix = "", suffix = "°E")
  ) +
  scale_y_continuous(
    name = "Latitude",
    breaks = seq(trim_ymin + 0.01, trim_ymax - 0.01, length.out = 4),
    labels = label_dollar(prefix = "", suffix = "°N")
  ) +
  coord_sf(
    xlim = c(trim_xmin, trim_xmax),
    ylim = c(trim_ymin, trim_ymax),
    expand = FALSE
  ) +
  labs(title = "Spatiotemporal Expansion of the Air Quality Sensor Network in Yerevan, Armenia") +
  theme_minimal(base_size = 10) +
  theme(
    panel.grid.major = element_line(color = alpha("grey20", 0.12), linewidth = 0.4, linetype = "dashed"),
    panel.grid.minor = element_blank(),
    axis.text   = element_text(size = 7.5, color = "#444444"),
    axis.title  = element_text(size = 8.5, color = "#222222", face = "bold"),
    axis.ticks  = element_line(color = "#888888", linewidth = 0.3),
    plot.title  = element_text(face = "bold", size = 11),
    legend.position = "right",
    legend.box = "vertical",
    legend.box.just = "top",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9)
  )

# ── 5. INSETS ───────────────────────────────────────────────
world_maps <- sf::st_as_sf(maps::map("world", plot = FALSE, fill = TRUE))
armenia_sf <- world_maps %>% filter(ID == "Armenia")
yerevan_point <- st_sfc(st_point(c(44.5152, 40.1792)), crs = 4326)
yerevan_shadow_sf <- st_convex_hull(st_union(sensors_sf))

p_inset_world <- ggplot() +
  geom_sf(data = world_maps, fill = "#ECECEC", color = "#FFFFFF", size = 0.1) +
  geom_sf(data = armenia_sf, fill = "#1E8449", color = NA) +
  coord_sf(xlim = c(28, 62), ylim = c(30, 50), expand = FALSE) +
  theme_void()

p_inset_regional <- ggplot() +
  geom_sf(data = world_maps, fill = "#E5E8E8", color = "#FFFFFF", size = 0.1) +
  geom_sf(data = armenia_sf, fill = "#F9F9F9", color = "#7F8C8D", linewidth = 0.3) +
  geom_sf(data = yerevan_shadow_sf, fill = "#1E8449", alpha = 0.25, color = NA) +
  geom_sf(data = yerevan_point, color = "#1E8449", size = 2.2, shape = 16) +
  coord_sf(xlim = c(36, 52), ylim = c(36, 44), expand = FALSE) +
  theme_void()

# ── 6. COMBINE ──────────────────────────────────────────────
final_plot <- ggdraw() +
  draw_plot(p_main) +
  draw_plot(p_inset_world,    x = 0.61, y = 0.1, width = 0.17, height = 0.17) +
  draw_plot(p_inset_regional, x = 0.79, y = 0.1, width = 0.17, height = 0.17)

# ── 7. SAVE ──────────────────────────────────────────────────
ggsave(
  filename = "C:/Users/tatev/Desktop/Yerevan Air/sensor_map_publication_ready.png",
  plot = final_plot,
  width = 9,
  height = 7,
  dpi = 600
)

print(final_plot)