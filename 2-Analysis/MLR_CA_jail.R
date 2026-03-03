library(here)
library(data.table)
library(ggplot2)
library(modelsummary)

# Load and split data ----
health_distance <- read.csv(here("1-Data-Management", "1-Dataset", "AR_CA(with more ubranicity catagories).csv"))
setDT(health_distance)

# Convert meters to 10-kilometer units 
health_distance[, NEAR_DIST_10km := NEAR_DIST / 10000]

# Split by state
AR_dt <- health_distance[StateAbbr == "AR"]
CA_dt <- health_distance[StateAbbr == "CA"]

# Define outcomes and labels
outcomes <- c("GHLTH_CrudePrev", "SLEEP_CrudePrev", "CASTHMA_CrudePrev")
labels <- c("health", "sleep", "asthma")
titles <- c("Fair/Poor Health Prevalence (%)", 
            "Sleep Less Than 7 Hours Prevalence (%)",
            "Athsma Prevalence (%)")

# Formula for all models
formula_base <- "~ NEAR_DIST_10km + ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + RUCA7"

# Loop through outcomes ----
models_AR <- list()
models_CA <- list()

for(i in seq_along(outcomes)) {
  outcome <- outcomes[i]
  label <- labels[i]
  title <- titles[i]
  
  # Build formula
  form <- as.formula(paste(outcome, formula_base))
  
  # Run regressions
  models_AR[[label]] <- lm(form, data = AR_dt)
  models_CA[[label]] <- lm(form, data = CA_dt)
  
  # Scatterplots - overall
  p_ar <- ggplot(AR_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]])) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", color = "red") +
    geom_smooth(method = "loess", color = "blue") +
    labs(title = paste("Arkansas: Distance to Jail vs", label),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal() + 
    scale_x_log10()
  ggsave(here("3-Figures", paste0("AR_", label, "_distance_scatter.png")), 
         p_ar, width = 8, height = 6, dpi = 300)
  
  p_ca <- ggplot(CA_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]])) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", color = "red") +
    geom_smooth(method = "loess", color = "blue") +
    labs(title = paste("California: Distance to Jail vs", label),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal() +
    scale_x_log10()
  ggsave(here("3-Figures", paste0("CA_", label, "_distance_scatter.png")), 
         p_ca, width = 8, height = 6, dpi = 300)
  
  # By urbanicity
  p_ar_urb <- ggplot(AR_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]], color = .data[["RUCA7"]])) +
    geom_point(alpha = 0.4) +
    geom_smooth(method = "lm", se = TRUE) +
    labs(title = paste("Arkansas: Distance to Jail vs", label, "by Urbanicity"),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal() +
    facet_wrap(~RUCA7, scales = "free")
  ggsave(here("3-Figures", paste0("AR_", label, "_distance_urbanicity.png")), 
         p_ar_urb, width = 12, height = 6, dpi = 300)
  
  p_ca_urb <- ggplot(CA_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]], color = .data[["RUCA7"]])) +
    geom_point(alpha = 0.4) +
    geom_smooth(method = "lm", se = TRUE) +
    labs(title = paste("California: Distance to Jail vs", label, "by Urbanicity"),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal() +
    facet_wrap(~RUCA7, scales = "free")
  ggsave(here("3-Figures", paste0("CA_", label, "_distance_urbanicity.png")), 
         p_ca_urb, width = 12, height = 6, dpi = 300)
}

# Save regression tables ----
# Arkansas models
modelsummary(models_AR,
             title = "Arkansas: Distance to Jail and Health Outcomes",
             stars = TRUE,
             fmt = 3,
             coef_rename = c(
               "NEAR_DIST_10km" = "Distance to Jail (per 10 km)",
               "ACCESS2_CrudePrev" = "Limited Healthcare Access",
               "pct_black" = "% Black",
               "unemployment_rate" = "Unemployment Rate",
               "median_hh_income" = "Median Household Income",
               "RUCA7(2) other urban" = "Other Urban",
               "RUCA7(3) large rural core" = "Large Rural Core",
               "RUCA7(4) other large rural" = "Other Large Rural",
               "RUCA7(5) small rural core" = "Small Rural Core",
               "RUCA7(6) other small rural" = "Other Small Rural",
               "RUCA7(7) isolated rural" = "Isolated Rural"
             ),
             notes = "Note: Distance coefficient represents the change in outcome per 10 km increase in distance to nearest jail.",
             output = here("4-Tables", "AR_regression_results.docx"))

# California models
modelsummary(models_CA,
             title = "California: Distance to Jail and Health Outcomes",
             stars = TRUE,
             fmt = 3,
             coef_rename = c(
               "NEAR_DIST_10km" = "Distance to Jail (per 10 km)",
               "ACCESS2_CrudePrev" = "Limited Healthcare Access",
               "pct_black" = "% Black",
               "unemployment_rate" = "Unemployment Rate",
               "median_hh_income" = "Median Household Income",
               "RUCA7(2) other urban" = "Other Urban",
               "RUCA7(3) large rural core" = "Large Rural Core",
               "RUCA7(4) other large rural" = "Other Large Rural",
               "RUCA7(5) small rural core" = "Small Rural Core",
               "RUCA7(6) other small rural" = "Other Small Rural",
               "RUCA7(7) isolated rural" = "Isolated Rural"
             ),
             notes = "Note: Distance coefficient represents the change in outcome per 10 km increase in distance to nearest jail.",
             output = here("4-Tables", "CA_regression_results.docx"))
