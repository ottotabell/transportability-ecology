library(MASS)
library(tidyverse)

# Labels for the methods
method_labels <- c("Source-only",
                   "Transported",
                   "Target-only")

method_colors <- setNames(c("#F8766D", "#00BA38", "#619CFF"), method_labels)

# Function for estimating the causal effect with two-door formula

frontdoor_effect <- function(canopy, season, data_fit, data_pred = NULL) {
  if (is.null(data_pred)) data_pred <- data_fit
  p <- numeric(length(canopy))
  samples <- data_pred
  samples$season <- season
  m1 <- glm(temp_c ~ nlcd_2021_ttc_overwater_. + prism_elev_m + 
              prism_atemp_max_C + prism_ppt_mm + season, data = data_fit)
  
  m2 <- glm(nlcd_2021_ttc_overwater_. ~ prism_elev_m + prism_atemp_max_C + prism_ppt_mm, data = data_fit)
  
  m3 <- glm(do_mgl ~ temp_c + nlcd_2021_ttc_overwater_. + prism_elev_m + 
              prism_atemp_max_C + prism_ppt_mm, data = data_fit)
  
  for (i in 1:length(p)) {
    samples$temp_c <- predict(m1, samples %>% mutate(nlcd_2021_ttc_overwater_. = canopy[i]))
    samples$nlcd_2021_ttc_overwater_. <- predict(m2, samples)
    p[i] <- predict(m3, samples) |> mean()
  }
  
  return(p)
}

# Bootstrapping with front-door

boot_frontdoor <- function(B, canopy, season, data_fit, data_pred = NULL) {
  boot <- matrix(nrow = B, ncol = length(canopy))
  for (i in 1:B) {
    # Progress update every 100 iterations
    if (i %% 100 == 0) {
      cat("Bootstrap iteration:", i, "of", B, as.character(Sys.time()), "\n")
    }
    boot_fit <- data_fit[sample(1:nrow(data_fit), nrow(data_fit), replace = TRUE), ]
    boot_pred <- NULL
    if (!is.null(data_pred)) boot_pred <- data_pred[sample(1:nrow(data_pred), nrow(data_pred), replace = TRUE), ]
    boot[i, ] <- frontdoor_effect(canopy, season, boot_fit, boot_pred)
  }
  return(boot)
}

plot_bootstrap_comparison_seasonal <- function(df_list, canopy_values,
                                               season_labels = c("Spring", "Summer", "Fall", "Winter")) {
  # Validate inputs
  if (length(df_list) != 12) {
    stop("df_list must contain exactly 12 data frames (4 seasons x 3 bootstrap types, in order: source, transported, target, per season)")
  }
  if (length(canopy_values) != 4) {
    stop("canopy_values must be a vector of length 4")
  }
  if (length(season_labels) != 4) {
    stop("season_labels must be a vector of length 4")
  }
  
  bootstrap_labels <- method_labels
  
  # Assign season + bootstrap labels based on position in df_list
  # Expects order: season1(source,trans,target), season2(...), season3(...), season4(...)
  for (i in seq_along(df_list)) {
    season_idx <- ceiling(i / 3)
    boot_idx   <- ((i - 1) %% 3) + 1
    df_list[[i]]$season    <- season_labels[season_idx]
    df_list[[i]]$bootstrap <- bootstrap_labels[boot_idx]
  }
  
  all_boots <- bind_rows(df_list) %>%
    mutate(
      bootstrap = factor(bootstrap, levels = bootstrap_labels),
      season    = factor(season, levels = season_labels)
    )
  
  # Reshape to long format
  long_boots <- all_boots %>%
    pivot_longer(cols = -c(bootstrap, season), names_to = "x", values_to = "estimate")
  
  # Map the raw column names (V1..V4) to actual canopy cover percentages,
  # and set the factor order so the x-axis reads left-to-right correctly
  canopy_lookup <- setNames(paste0(canopy_values, "%"), paste0("V", 1:4))
  long_boots <- long_boots %>%
    mutate(canopy = factor(canopy_lookup[x], levels = paste0(canopy_values, "%")))
  
  # Whisker-based y-limits (unchanged; still pooled across all panels
  # so every facet shares one y-axis and boxes stay comparable)
  whisker_limits <- long_boots %>%
    group_by(season, bootstrap, canopy) %>%
    summarise(
      q1 = quantile(estimate, 0.25, na.rm = TRUE),
      q3 = quantile(estimate, 0.75, na.rm = TRUE),
      iqr = q3 - q1,
      lower_whisker = max(min(estimate, na.rm = TRUE), q1 - 1.5 * iqr),
      upper_whisker = min(max(estimate, na.rm = TRUE), q3 + 1.5 * iqr),
      .groups = "drop"
    )
  
  y_min <- min(whisker_limits$lower_whisker, na.rm = TRUE)
  y_max <- max(whisker_limits$upper_whisker, na.rm = TRUE)
  y_range <- y_max - y_min
  y_min <- y_min - 0.02 * y_range
  y_max <- y_max + 0.02 * y_range
  
  ggplot(long_boots, aes(x = canopy, y = estimate, fill = bootstrap)) +
    geom_boxplot(outlier.shape = NA, position = position_dodge(width = 0.8), width = 0.7) +
    scale_fill_manual(values = method_colors, breaks = method_labels) +
    coord_cartesian(ylim = c(y_min, y_max)) +
    facet_wrap(~ season, nrow = 2) +
    theme_bw() +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      strip.background = element_rect(fill = "gray90"),
      axis.text.x = element_text(size = 8, angle = 45, hjust = 1),
      axis.title = element_text(size = 13),
      panel.spacing = unit(0.4, "lines")
    ) +
    labs(
      x = "Canopy cover",
      y = "Estimated Dissolved Oxygen (mg/L)"
    )
}
