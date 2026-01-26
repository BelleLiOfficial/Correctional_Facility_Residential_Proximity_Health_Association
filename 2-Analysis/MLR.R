library(readxl)
library(here)
library(data.table)
library(ggplot2)
library(modelsummary)

# Load and split data ----
health_distance <- read_excel(here("1-Data-Management", "AR_CA_albert.xlsx"), sheet = 1)
setDT(health_distance)

# Convert meters to 10-kilometer units 
health_distance[, NEAR_DIST_10km := NEAR_DIST / 10000]

# Split by state
AR_dt <- health_distance[StateAbbr == "AR"]
CA_dt <- health_distance[StateAbbr == "CA"]

# Check the new distribution
cat("Arkansas distance in 10km units:\n")
summary(AR_dt$NEAR_DIST_10km)
cat("\nCalifornia distance in 10km units:\n")
summary(CA_dt$NEAR_DIST_10km)

# Create output directories
dir.create(here("3-Figures"), showWarnings = FALSE)
dir.create(here("4-Tables"), showWarnings = FALSE)

# Define outcomes and labels
outcomes <- c("GHLTH_CrudePrev", "SLEEP_CrudePrev", "CANCER_CrudePrev", "DEPRESSION_CrudePrev")
labels <- c("health", "sleep", "cancer", "depression")
titles <- c("Fair/Poor Health Prevalence (%)", 
            "Sleep Less Than 7 Hours Prevalence (%)",
            "Cancer Prevalence (%)", 
            "Depression Prevalence (%)")

# Formula for all models - using 10km units
formula_base <- "~ NEAR_DIST_10km + ACCESS2_CrudePrev + pct_black + pct_hispanic + unemployment_rate + pct_bachelors + median_hh_income + URBANICITY"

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
    theme_minimal()
  ggsave(here("3-Figures", paste0("AR_", label, "_distance_scatter.png")), 
         p_ar, width = 8, height = 6, dpi = 300)
  
  p_ca <- ggplot(CA_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]])) +
    geom_point(alpha = 0.3) +
    geom_smooth(method = "lm", color = "red") +
    geom_smooth(method = "loess", color = "blue") +
    labs(title = paste("California: Distance to Jail vs", label),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal()
  ggsave(here("3-Figures", paste0("CA_", label, "_distance_scatter.png")), 
         p_ca, width = 8, height = 6, dpi = 300)
  
  # By urbanicity
  p_ar_urb <- ggplot(AR_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]], color = .data[["URBANICITY"]])) +
    geom_point(alpha = 0.4) +
    geom_smooth(method = "lm", se = TRUE) +
    labs(title = paste("Arkansas: Distance to Jail vs", label, "by Urbanicity"),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal() +
    facet_wrap(~URBANICITY, scales = "free")
  ggsave(here("3-Figures", paste0("AR_", label, "_distance_urbanicity.png")), 
         p_ar_urb, width = 12, height = 6, dpi = 300)
  
  p_ca_urb <- ggplot(CA_dt, aes(x = NEAR_DIST_10km, y = .data[[outcome]], color = .data[["URBANICITY"]])) +
    geom_point(alpha = 0.4) +
    geom_smooth(method = "lm", se = TRUE) +
    labs(title = paste("California: Distance to Jail vs", label, "by Urbanicity"),
         x = "Distance to Nearest Jail (10 km)", y = title) +
    theme_minimal() +
    facet_wrap(~URBANICITY, scales = "free")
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
               "pct_hispanic" = "% Hispanic",
               "unemployment_rate" = "Unemployment Rate",
               "pct_bachelors" = "% Bachelor's Degree",
               "median_hh_income" = "Median Household Income",
               "URBANICITY(2) Mixed(25-75% urban" = "Mixed Urban (25-75%)",
               "URBANICITY(3) Urban(>=75% urban)" = "Urban (≥75%)"
             ),
             notes = "Note: Distance coefficient represents the change in outcome per 10 km increase in distance to nearest jail.",
             output = here("4-Tables", "AR_regression_results.html"))

modelsummary(models_AR,
             title = "Arkansas: Distance to Jail and Health Outcomes",
             stars = TRUE,
             fmt = 3,
             coef_rename = c(
               "NEAR_DIST_10km" = "Distance to Jail (per 10 km)",
               "ACCESS2_CrudePrev" = "Limited Healthcare Access",
               "pct_black" = "% Black",
               "pct_hispanic" = "% Hispanic",
               "unemployment_rate" = "Unemployment Rate",
               "pct_bachelors" = "% Bachelor's Degree",
               "median_hh_income" = "Median Household Income",
               "URBANICITY(2) Mixed(25-75% urban" = "Mixed Urban (25-75%)",
               "URBANICITY(3) Urban(>=75% urban)" = "Urban (≥75%)"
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
               "pct_hispanic" = "% Hispanic",
               "unemployment_rate" = "Unemployment Rate",
               "pct_bachelors" = "% Bachelor's Degree",
               "median_hh_income" = "Median Household Income",
               "URBANICITY(2) Mixed(25-75% urban" = "Mixed Urban (25-75%)",
               "URBANICITY(3) Urban(>=75% urban)" = "Urban (≥75%)"
             ),
             notes = "Note: Distance coefficient represents the change in outcome per 10 km increase in distance to nearest jail.",
             output = here("4-Tables", "CA_regression_results.html"))

modelsummary(models_CA,
             title = "California: Distance to Jail and Health Outcomes",
             stars = TRUE,
             fmt = 3,
             coef_rename = c(
               "NEAR_DIST_10km" = "Distance to Jail (per 10 km)",
               "ACCESS2_CrudePrev" = "Limited Healthcare Access",
               "pct_black" = "% Black",
               "pct_hispanic" = "% Hispanic",
               "unemployment_rate" = "Unemployment Rate",
               "pct_bachelors" = "% Bachelor's Degree",
               "median_hh_income" = "Median Household Income",
               "URBANICITY(2) Mixed(25-75% urban" = "Mixed Urban (25-75%)",
               "URBANICITY(3) Urban(>=75% urban)" = "Urban (≥75%)"
             ),
             notes = "Note: Distance coefficient represents the change in outcome per 10 km increase in distance to nearest jail.",
             output = here("4-Tables", "CA_regression_results.docx"))

# Print summaries to console
cat("\n=== ARKANSAS MODELS ===\n")
lapply(models_AR, summary)

cat("\n=== CALIFORNIA MODELS ===\n")
lapply(models_CA, summary)