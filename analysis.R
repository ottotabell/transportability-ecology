source("utils.R")
source("read_data.R")

###############
# Scatterplot #
###############

scatter <- ggplot(portland, 
                  aes(x = nlcd_2021_ttc_overwater_., y = do_mgl, color = watershed)) +
  geom_point(alpha = 0.6, shape = 21, size = 2, stroke = 1) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.75) +
  labs(x = "Tree Canopy Cover (%)",
       y = "Dissolved Oxygen (mg/L)",
       color = "Watershed") +
  scale_color_manual(
    values = c(
      "Clackamas" = "#666666",
      "Columbia Slough" = "cyan4",
      "Fanno Creek" = "red",
      "Johnson Creek" = "darkgreen",
      "Kellogg Creek" = "purple",
      "Lake Oswego" = "yellow",
      "Tryon Creek" = "cyan",
      "Tulatin" = "brown",
      "Willamette" = "orange"
    )
  ) +
  facet_wrap(~ capital_season) +  # This adds 4 separate panels, one for each season
  theme_minimal()

ggsave(
  "../pictures/scatter.pdf",
  scatter,
  width  = 6.5,  # 6.5in ≈ LaTeX textwidth
  height = 5,
  units  = "in"
)

#################
# Density plots #
#################

# --- fanno ---
p1 <- ggplot(fanno, aes(x = prism_elev_m)) +
  geom_density(fill = "steelblue", alpha = 0.6) +
  theme_minimal() +
  labs(x = "Elevation (m)", y = "Density")

p2 <- ggplot(fanno, aes(x = prism_atemp_max_C)) +
  geom_density(fill = "steelblue", alpha = 0.6) +
  theme_minimal() +
  labs(x = "Max Air Temp (°C)", y = "Density")

p3 <- ggplot(fanno, aes(x = prism_ppt_mm)) +
  geom_density(fill = "steelblue", alpha = 0.6) +
  theme_minimal() +
  labs(x = "Precipitation (mm)", y = "Density")

# --- rest ---
p4 <- ggplot(rest, aes(x = prism_elev_m)) +
  geom_density(fill = "firebrick", alpha = 0.6) +
  scale_x_continuous(limits = c(0, NA),
                     breaks = seq(0, 800, by = 200),
                     expand = expansion(mult = c(0, 0.05))) +
  theme_minimal() +
  labs(x = "Elevation (m)", y = "Density")

p5 <- ggplot(rest, aes(x = prism_atemp_max_C)) +
  geom_density(fill = "firebrick", alpha = 0.6) +
  theme_minimal() +
  labs(x = "Max Air Temp (°C)", y = "Density")

p6 <- ggplot(rest, aes(x = prism_ppt_mm)) +
  geom_density(fill = "firebrick", alpha = 0.6) +
  scale_x_continuous(limits = c(1000, NA),
                     breaks = seq(1000, 1750, by = 250),
                     expand = expansion(mult = c(0, 0.05))) +
  theme_minimal() +
  labs(x = "Precipitation (mm)", y = "Density")

ggsave(
  "../pictures/fanno_elev.pdf",
  p1,
  width  = 3.3,  # 6.5in ≈ LaTeX textwidth
  height = 2.5,
  units  = "in"
)
ggsave(
  "../pictures/fanno_temp.pdf",
  p2,
  width  = 3.3,  # 6.5in ≈ LaTeX textwidth
  height = 2.5,
  units  = "in"
)
ggsave(
  "../pictures/fanno_precipitation.pdf",
  p3,
  width  = 3.3,  # 6.5in ≈ LaTeX textwidth
  height = 2.5,
  units  = "in"
)
ggsave(
  "../pictures/rest_elev.pdf",
  p4,
  width  = 3.3,  # 6.5in ≈ LaTeX textwidth
  height = 2.5,
  units  = "in"
)
ggsave(
  "../pictures/rest_temp.pdf",
  p5,
  width  = 3.3,  # 6.5in ≈ LaTeX textwidth
  height = 2.5,
  units  = "in"
)
ggsave(
  "../pictures/rest_precipitation.pdf",
  p6,
  width  = 3.3,  # 6.5in ≈ LaTeX textwidth
  height = 2.5,
  units  = "in"
)

################################
# Sites plotted geographically #
################################

mapdata <- portland %>%
  group_by(curbid) %>%
  slice(1) %>%   # first row per ID
  ungroup()

# Creating the map of Fig. 6

mapdata <- mapdata %>% select(curbid, watershed, Latitude, Longitude)

library(sf)
library(ggspatial)   # north arrow, scale bar, basemap tiles
library(ggrepel)      # non-overlapping site labels

## ------------------------------------------------------------
## 1. Convert your data frame to a spatial (sf) object
## ------------------------------------------------------------
sites_sf <- mapdata %>%
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)

p_basemap <- ggplot() +
  annotation_map_tile(type = "osm", zoomin = 0) +  # or "osm", "stamenterrain"
  geom_sf(data = sites_sf, aes(fill = watershed), size = 3, shape = 21) +
  coord_sf(crs = 4326) +
  annotation_scale(location = "bl") +
  scale_fill_manual(
    values = c(
      "Clackamas" = "#666666",
      "Columbia Slough" = "cyan4",
      "Fanno Creek" = "red",
      "Johnson Creek" = "darkgreen",
      "Kellogg Creek" = "purple",
      "Lake Oswego" = "yellow",
      "Tryon Creek" = "cyan",
      "Tulatin" = "brown",
      "Willamette" = "orange"
    )
  ) +
  annotation_north_arrow(location = "tl", height = unit(1, "cm"),
                         width = unit(1, "cm")) +
  theme_minimal()


library(patchwork)
library(spData)
data(us_states)                      # loads `us_states` sf object (lower 48 only)
us_states_sf <- us_states            # already an sf object, CRS ~ NAD83
oregon <- us_states_sf[us_states_sf$NAME == "Oregon", ]

# Make sure everything is in the same CRS as your site points before combining
us_states_sf <- st_transform(us_states_sf, st_crs(sites_sf))
oregon        <- st_transform(oregon, st_crs(sites_sf))

# Small bounding box around your sampling area, to draw as a marker on the inset
study_area_bbox <- st_as_sfc(st_bbox(sites_sf))

p_inset <- ggplot() +
  geom_sf(data = oregon, fill = "grey93", color = "black", linewidth = 0.3) +
  geom_sf(data = study_area_bbox, fill = NA, color = "red", linewidth = 0.8) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "grey40"))

p_inset <- p_inset +
  annotate("text", x = st_bbox(oregon)$xmax - 1.5, y = st_bbox(oregon)$ymax - 2.5,
           label = "Oregon, US", size = 2.5, fontface = "bold", hjust = 1)

# Combine: place inset in bottom-right corner of the main map
# left/bottom/right/top are fractions of the full plot area (0-1)
p_combined <- p_basemap +
  inset_element(p_inset, left = 0.68, bottom = 0.02, right = 0.99, top = 0.32)

print(p_combined)

ggsave(
  "../pictures/map.pdf",
  p_combined,
  width  = 6.5,  # 6.5in ≈ LaTeX textwidth
  height = 6.5,
  units  = "in"
)


##########################
# Fitting and predicting #
##########################

set.seed(260113)

fanno_canopy <- c(45, 50, 55, 60)


fanno_fd_source_sp <- boot_frontdoor(2500, canopy = fanno_canopy, season = "spring",
                                 portland %>% filter(watershed != "Fanno Creek"))
fanno_fd_source_su <- boot_frontdoor(2500, canopy = fanno_canopy, season = "summer",
                                  portland %>% filter(watershed != "Fanno Creek"))
fanno_fd_source_f <- boot_frontdoor(2500, canopy = fanno_canopy, season = "fall",
                                  portland %>% filter(watershed != "Fanno Creek"))
fanno_fd_source_w <- boot_frontdoor(2500, canopy = fanno_canopy, season = "winter",
                                  portland %>% filter(watershed != "Fanno Creek"))
fanno_fd_trans_sp <- boot_frontdoor(2500, canopy = fanno_canopy, season = "spring",
                                portland %>% filter(watershed != "Fanno Creek"), 
                                portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_trans_su <- boot_frontdoor(2500, canopy = fanno_canopy, season = "summer",
                                 portland %>% filter(watershed != "Fanno Creek"), 
                                 portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_trans_f <- boot_frontdoor(2500, canopy = fanno_canopy, season = "fall",
                                 portland %>% filter(watershed != "Fanno Creek"), 
                                 portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_trans_w <- boot_frontdoor(2500, canopy = fanno_canopy, season = "winter",
                                 portland %>% filter(watershed != "Fanno Creek"), 
                                 portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_target_sp <- boot_frontdoor(2500, canopy = fanno_canopy, season = "spring",
                                 portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_target_su <- boot_frontdoor(2500, canopy = fanno_canopy, season = "summer",
                                  portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_target_f <- boot_frontdoor(2500, canopy = fanno_canopy, season = "fall",
                                  portland %>% filter(watershed == "Fanno Creek"))
fanno_fd_target_w <- boot_frontdoor(2500, canopy = fanno_canopy, season = "winter",
                                  portland %>% filter(watershed == "Fanno Creek"))

fanno_all <- plot_bootstrap_comparison_seasonal(
  list(
    as.data.frame(fanno_fd_source_sp), as.data.frame(fanno_fd_trans_sp), as.data.frame(fanno_fd_target_sp),
    as.data.frame(fanno_fd_source_su), as.data.frame(fanno_fd_trans_su), as.data.frame(fanno_fd_target_su),
    as.data.frame(fanno_fd_source_f),  as.data.frame(fanno_fd_trans_f),  as.data.frame(fanno_fd_target_f),
    as.data.frame(fanno_fd_source_w),  as.data.frame(fanno_fd_trans_w),  as.data.frame(fanno_fd_target_w)
  ),
  fanno_canopy
)

ggsave(
  "../pictures/fanno_seasons.pdf",
  fanno_all,
  width  = 6.5,  # 6.5in ≈ LaTeX textwidth
  height = 1.15 * 6.5,
  units  = "in"
)

############
# Johnson Creek
############

johnson_canopy <- c(45, 50, 55, 60)


johnson_fd_source_sp <- boot_frontdoor(2500, canopy = johnson_canopy, season = "spring",
                                     portland %>% filter(watershed != "Johnson Creek"))
johnson_fd_source_su <- boot_frontdoor(2500, canopy = johnson_canopy, season = "summer",
                                     portland %>% filter(watershed != "Johnson Creek"))
johnson_fd_source_f <- boot_frontdoor(2500, canopy = johnson_canopy, season = "fall",
                                    portland %>% filter(watershed != "Johnson Creek"))
johnson_fd_source_w <- boot_frontdoor(2500, canopy = johnson_canopy, season = "winter",
                                    portland %>% filter(watershed != "Johnson Creek"))
johnson_fd_trans_sp <- boot_frontdoor(2500, canopy = johnson_canopy, season = "spring",
                                    portland %>% filter(watershed != "Johnson Creek"), 
                                    portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_trans_su <- boot_frontdoor(2500, canopy = johnson_canopy, season = "summer",
                                    portland %>% filter(watershed != "Johnson Creek"), 
                                    portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_trans_f <- boot_frontdoor(2500, canopy = johnson_canopy, season = "fall",
                                   portland %>% filter(watershed != "Johnson Creek"), 
                                   portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_trans_w <- boot_frontdoor(2500, canopy = johnson_canopy, season = "winter",
                                   portland %>% filter(watershed != "Johnson Creek"), 
                                   portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_target_sp <- boot_frontdoor(2500, canopy = johnson_canopy, season = "spring",
                                     portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_target_su <- boot_frontdoor(2500, canopy = johnson_canopy, season = "summer",
                                     portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_target_f <- boot_frontdoor(2500, canopy = johnson_canopy, season = "fall",
                                    portland %>% filter(watershed == "Johnson Creek"))
johnson_fd_target_w <- boot_frontdoor(2500, canopy = johnson_canopy, season = "winter",
                                    portland %>% filter(watershed == "Johnson Creek"))


johnson_all <- plot_bootstrap_comparison_seasonal(
  list(
    as.data.frame(johnson_fd_source_sp), as.data.frame(johnson_fd_trans_sp), as.data.frame(johnson_fd_target_sp),
    as.data.frame(johnson_fd_source_su), as.data.frame(johnson_fd_trans_su), as.data.frame(johnson_fd_target_su),
    as.data.frame(johnson_fd_source_f),  as.data.frame(johnson_fd_trans_f),  as.data.frame(johnson_fd_target_f),
    as.data.frame(johnson_fd_source_w),  as.data.frame(johnson_fd_trans_w),  as.data.frame(johnson_fd_target_w)
  ),
  johnson_canopy
)

ggsave(
  "../pictures/johnson_seasons.pdf",
  johnson_all,
  width  = 6.5,  # 6.5in ≈ LaTeX textwidth
  height = 1.15 * 6.5,
  units  = "in"
)

############
# Kellogg Creek
############

kellogg_canopy <- c(35, 40, 45, 50)

kellogg_fd_source_sp <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "spring",
                                       portland %>% filter(watershed != "Kellogg Creek"))
kellogg_fd_source_su <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "summer",
                                       portland %>% filter(watershed != "Kellogg Creek"))
kellogg_fd_source_f <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "fall",
                                      portland %>% filter(watershed != "Kellogg Creek"))
kellogg_fd_source_w <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "winter",
                                      portland %>% filter(watershed != "Kellogg Creek"))
kellogg_fd_trans_sp <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "spring",
                                      portland %>% filter(watershed != "Kellogg Creek"), 
                                      portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_trans_su <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "summer",
                                      portland %>% filter(watershed != "Kellogg Creek"), 
                                      portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_trans_f <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "fall",
                                     portland %>% filter(watershed != "Kellogg Creek"), 
                                     portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_trans_w <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "winter",
                                     portland %>% filter(watershed != "Kellogg Creek"), 
                                     portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_target_sp <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "spring",
                                       portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_target_su <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "summer",
                                       portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_target_f <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "fall",
                                      portland %>% filter(watershed == "Kellogg Creek"))
kellogg_fd_target_w <- boot_frontdoor(2500, canopy = kellogg_canopy, season = "winter",
                                      portland %>% filter(watershed == "Kellogg Creek"))

kellogg_all <- plot_bootstrap_comparison_seasonal(
  list(
    as.data.frame(kellogg_fd_source_sp), as.data.frame(kellogg_fd_trans_sp), as.data.frame(kellogg_fd_target_sp),
    as.data.frame(kellogg_fd_source_su), as.data.frame(kellogg_fd_trans_su), as.data.frame(kellogg_fd_target_su),
    as.data.frame(kellogg_fd_source_f),  as.data.frame(kellogg_fd_trans_f),  as.data.frame(kellogg_fd_target_f),
    as.data.frame(kellogg_fd_source_w),  as.data.frame(kellogg_fd_trans_w),  as.data.frame(kellogg_fd_target_w)
  ),
  kellogg_canopy
)

ggsave(
  "../pictures/kellogg_seasons.pdf",
  kellogg_all,
  width  = 6.5,  # 6.5in ≈ LaTeX textwidth
  height = 1.15 * 6.5,
  units  = "in"
)
