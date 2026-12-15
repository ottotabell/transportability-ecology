library(MASS)
library(dplyr)
library(ggplot2)

source("utils.R")
source("read_data.R")

sites <- portland %>% select(watershed, curbid, prism_elev_m, prism_atemp_max_C, prism_ppt_mm,
                             season)
sites <- sites %>% mutate(elevation = prism_elev_m, site_id = curbid,
                          precipitation = prism_ppt_mm, temperature = prism_atemp_max_C)

set.seed(260113)

# Generate site-level data
generate_data <- function(fixed_value = -1, fixed_season = "") {
  
  
  # Standardize environmental variables for modeling
  sites$elevation_std <- scale(sites$elevation)[,1]
  sites$precip_std <- scale(sites$precipitation)[,1] 
  sites$temp_std <- scale(sites$temperature)[,1]
  
  # Calculate land use probabilities based on environmental variables
  # First, get unique site characteristics (one row per site_id)
  site_characteristics <- sites %>%
    select(site_id, elevation_std, precip_std, temp_std) %>%
    distinct(site_id, .keep_all = TRUE) %>%
    rowwise() %>%
    mutate(
      # Base probabilities that will be adjusted by environmental conditions
      prob_forest = exp(0.3 * elevation_std + 0.2 * precip_std - 0.1 * temp_std),
      prob_agriculture = exp(-0.4 * elevation_std + 0.1 * precip_std + 0.2 * temp_std),
      prob_urban = exp(-0.2 * elevation_std - 0.1 * precip_std + 0.3 * temp_std),
      prob_other = exp(0),  # Baseline probability
      
      # Normalize probabilities to sum to 1
      total_prob = prob_forest + prob_agriculture + prob_urban + prob_other,
      prob_forest = prob_forest / total_prob,
      prob_agriculture = prob_agriculture / total_prob,
      prob_urban = prob_urban / total_prob,
      prob_other = prob_other / total_prob,
      
      # Sample land use based on these probabilities (once per site)
      land_use = sample(c("forest", "agriculture", "urban", "other"), 
                        size = 1, 
                        prob = c(prob_forest, prob_agriculture, prob_urban, prob_other))
    ) %>%
    ungroup() %>%
    select(site_id, land_use)
  
  # Join the land use back to all observations for each site
  sites <- sites %>%
    left_join(site_characteristics, by = "site_id")
  
  # Now calculate canopy cover based on land use and environmental variables
  sites <- sites %>%
    group_by(site_id) %>%
    mutate(
      canopy_cover = case_when(
        land_use == "forest" ~ pmax(45, pmin(75,
                                             65 + 0.3 * precip_std + 0.2 * temp_std - 0.1 * elevation_std + rnorm(1, 0, 4))),
        land_use == "agriculture" ~ pmax(45, pmin(75,
                                                  50 + 0.2 * precip_std + 0.1 * temp_std - 0.1 * elevation_std + rnorm(1, 0, 4))),
        land_use == "urban" ~ pmax(45, pmin(75,
                                            55 + 0.1 * precip_std - 0.1 * elevation_std + rnorm(1, 0, 4))),
        TRUE ~ pmax(45, pmin(75,
                             58 + 0.25 * precip_std + 0.15 * temp_std - 0.1 * elevation_std + rnorm(1, 0, 4)))
      )
    ) %>%
    ungroup()
  
  # If we set a (positive) fixed value, we overwrite the sampled canopy cover
  # values but instead use the fixed canopy cover from now on.
  if (fixed_value >= 0) sites$canopy_cover = fixed_value
  if (fixed_season != "") sites$season = fixed_season
  sites <- sites %>% mutate(
    seasonal_baseline = case_when(
      season == "spring" ~ 12,
      season == "summer" ~ 15, 
      season == "fall" ~ 11,
      season == "winter" ~ 9
    ),
    water_temp = seasonal_baseline + 
      0.5 * (temperature - 11.5) +                          # Air temp effect (centered)
      -0.003 * (elevation - 500) +                          # Elevation cooling (centered)  
      -0.0008 * (precipitation - 1000) +                    # Precipitation cooling (centered)
      -0.04 * (canopy_cover - 60) + # Canopy shading (centered)
      rnorm(nrow(sites), 0, 1.0),
    
    dissolved_oxygen = 9.5 +                                # Baseline O2 concentration
      -0.3 * (water_temp - 12) +                           # Temperature effect (strong negative)
      0.002 * (elevation - 500) +                          # Elevation effect (positive)
      0.0005 * (precipitation - 1000) +                    # Precipitation effect (slight positive)
      -0.1 * (temperature - 11.5) +                        # Air temp effect (negative)
      case_when(                                            # Land use effects
        land_use == "urban" ~ -1.2,                        # Urban pollution/runoff
        land_use == "agriculture" ~ -0.6,                  # Agricultural runoff
        land_use == "forest" ~ 0.8,                        # Forest increases O2
        TRUE ~ 0
      ) +
      rnorm(nrow(sites), 0, 0.4)
  )
  
  return(sites)
}

full_data <- generate_data()
#fixed_data <- generate_data(fixed_value = 55)

# Quick function for simulating oxygen values with fixed canopy cover
sim_true_value <- function(fixed_value = 55, fixed_season) {
  fixed_data <- generate_data(fixed_value = fixed_value, fixed_season)
  return(mean(fixed_data[fixed_data$watershed == "Fanno Creek", ]$dissolved_oxygen))
}

# mean(replicate(2000, sim_true_value(55, "spring"))) # 6.473436
# mean(replicate(2000, sim_true_value(55, "summer"))) # 5.58005
# mean(replicate(2000, sim_true_value(55, "fall"))) # 6.7764
# mean(replicate(2000, sim_true_value(55, "winter"))) # 7.378609
#6.318168 Fanno average

# Function for estimating the causal effect with two-door formula

frontdoor_effect <- function(canopy, season, data_fit, data_pred = NULL) {
  if (is.null(data_pred)) data_pred <- data_fit
  p <- numeric(length(canopy))
  
  data_matrix <- data_pred
  
  samples <- data.frame(data_matrix)
  samples$season <- season
  
  m1 <- lm(water_temp ~ canopy_cover + precipitation + temperature + elevation + season, data = data_fit)
  
  m2 <- lm(canopy_cover ~ precipitation + temperature + elevation, data = data_fit)
  
  m3 <- lm(dissolved_oxygen ~ water_temp + canopy_cover + precipitation + temperature + elevation, data = data_fit)
  
  for (i in 1:length(p)) {
    samples$water_temp <- predict(m1, samples %>% mutate(canopy_cover = canopy[i]))
    samples$canopy_cover <- predict(m2, samples)
    p[i] <- predict(m3, samples) |> mean()
  }
  
  return(p)
}

# Splitting the data into target and source populations.
d0 <- full_data[full_data$watershed != "Fanno Creek", ]
d1 <- full_data[full_data$watershed == "Fanno Creek", ]

x1_fix <- 55

# Single simulation run
run_single_simulation <- function(sim_id, x1_fix = 55) {
  
  full_data <- generate_data()
  
  # Split data (watershed 2 as target, others as source)
  d0 <- full_data[full_data$watershed != "Fanno Creek", ]
  d1 <- full_data[full_data$watershed == "Fanno Creek", ]  # Target population
  
  source_spring <- frontdoor_effect(x1_fix, "spring", d0)
  source_summer <- frontdoor_effect(x1_fix, "summer", d0)
  source_fall   <- frontdoor_effect(x1_fix, "fall",   d0)
  source_winter <- frontdoor_effect(x1_fix, "winter", d0)
  
  trans_spring  <- frontdoor_effect(x1_fix, "spring", d0, d1)
  trans_summer  <- frontdoor_effect(x1_fix, "summer", d0, d1)
  trans_fall    <- frontdoor_effect(x1_fix, "fall",   d0, d1)
  trans_winter  <- frontdoor_effect(x1_fix, "winter", d0, d1)
  
  target_spring <- frontdoor_effect(x1_fix, "spring", d1)
  target_summer <- frontdoor_effect(x1_fix, "summer", d1)
  target_fall   <- frontdoor_effect(x1_fix, "fall",   d1)
  target_winter <- frontdoor_effect(x1_fix, "winter", d1)
  
  # Return results
  d <- data.frame(
    sim_id = sim_id,
    source_spring = source_spring, trans_spring = trans_spring, target_spring = target_spring,
    source_summer = source_summer, trans_summer = trans_summer, target_summer = target_summer,
    source_fall   = source_fall,   trans_fall   = trans_fall,   target_fall   = target_fall,
    source_winter = source_winter, trans_winter = trans_winter, target_winter = target_winter
  )
  return(d)
}

n_sims <- 2500 
results_list <- lapply(1:n_sims, function(i) {
  if (i %% 100 == 0) cat("Simulation", i, "of", n_sims, "\n")
  run_single_simulation(i)
})

# Combine results
results_df <- do.call(rbind, results_list)



# Reshape data for plotting: split the "source_spring" style column names
# into season + method, matching the style used in plot_bootstrap_comparison_seasonal()
results_long <- results_df %>%
  select(-sim_id) %>%
  tidyr::pivot_longer(everything(), names_to = "col", values_to = "estimate") %>%
  tidyr::separate(col, into = c("method", "season"), sep = "_") %>%
  mutate(
    method = factor(method,
                    levels = c("source", "trans", "target"),
                    labels = method_labels),
    season = factor(season,
                    levels = c("spring", "summer", "fall", "winter"),
                    labels = c("Spring", "Summer", "Fall", "Winter")),
    # Single canopy level, so that the x-axis matches Figs. 4, 9 and 10
    canopy = factor("55%")
  )

# True values by season, for per-facet reference lines
true_values <- data.frame(
  season = factor(c("Spring", "Summer", "Fall", "Winter"),
                  levels = c("Spring", "Summer", "Fall", "Winter")),
  true_val = c(6.47, 5.58, 6.78, 7.38)
)

method_letters <- paste0(letters[seq_along(method_labels)], ")")

p1 <- ggplot(results_long, aes(x = method, y = estimate, fill = method)) +
  geom_boxplot(outlier.shape = NA, width = 0.7) +
  geom_hline(data = true_values, aes(yintercept = true_val),
             linetype = "dashed", color = "red", linewidth = 1) +
  scale_fill_manual(values = method_colors, breaks = method_labels) +
  scale_x_discrete(limits = method_labels, labels = method_letters) +
  facet_wrap(~ season, nrow = 2) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 9),
    strip.background = element_rect(fill = "gray90"),
    axis.text.x = element_text(size = 11),
    axis.ticks.x = element_blank(),
    axis.title = element_text(size = 13),
    panel.spacing = unit(0.4, "lines")
  ) +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  labs(
    x = NULL,
    y = "Estimated Dissolved Oxygen (mg/L)"
  )

ggsave(
  "../pictures/simulation55_new.pdf",
  p1,
  width  = 6.5,  # 6.5in ≈ LaTeX textwidth
  height = 6.5 * 1.15,
  units  = "in"
)
