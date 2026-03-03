library(readr)
library(here)
library(data.table)
library(ggplot2)
library(modelsummary)

# Load data ----
CA_health_prison <- read_csv("1-Data-Management/1-Dataset/CA_health_prison_buffer_onemile_covariates.csv")
setDT(CA_health_prison)

# Collapse urbanicity categories into just urban/rural
CA_health_prison[ , urban_binary:= ifelse(RUCA4 == "(1) urban", "urban", "rural") ]

# Convert the unit of income to 10k dollars
CA_health_prison[ , median_hh_income:= median_hh_income/10000 ]

# Generate descriptive data 
cat("The total number of urban tracts is", CA_health_prison[urban_binary == "urban", .N], "\n",
    "The number of urban tracts near prisons is", CA_health_prison[urban_binary == "urban" & near_prison == 1, .N],
    sprintf("(%.1f%%)\n", 100 * CA_health_prison[urban_binary == "urban" & near_prison == 1, .N] / CA_health_prison[urban_binary == "urban", .N]),
    "The total number of rural tracts is", CA_health_prison[urban_binary == "rural", .N], "\n",
    "The number of rural tracts near prisons is", CA_health_prison[urban_binary == "rural" & near_prison == 1, .N],
    sprintf("(%.1f%%)\n", 100 * CA_health_prison[urban_binary == "rural" & near_prison == 1, .N] / CA_health_prison[urban_binary == "rural", .N]))

# Define outcomes and labels
outcomes <- c("GHLTH_CrudePrev")
labels <- c("Health")
titles <- c("Fair/Poor Health Prevalence (%)")

# Formula for all models
formula_base <- "~ near_prison + ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + urban_binary"

# Loop through outcomes ----
models_CA <- list()
for(i in seq_along(outcomes)) {
  outcome <- outcomes[i]
  label <- labels[i]
  title <- titles[i]
  
  # Build formula
  form <- as.formula(paste(outcome, formula_base))
  
  # Run regressions
  models_CA[[label]] <- lm(form, data = CA_health_prison)
  
  # Boxplot - overall
  p_ca <- ggplot(CA_health_prison, aes(x = factor(near_prison), y = .data[[outcome]])) +
    geom_boxplot(fill = "lightblue", alpha = 0.6) +
    labs(title = paste("California: Prison Proximity vs", label),
         x = "Within 1 Mile of Prison", 
         y = title) +
    scale_x_discrete(labels = c("No", "Yes")) +
    theme_minimal()
  ggsave(here("3-Figures", paste0("CA_", label, "_distance_boxplot.png")), 
         p_ca, width = 8, height = 6, dpi = 300)
  
  # Boxplot by urbanicity
  p_ca_urb <- ggplot(CA_health_prison, aes(x = factor(near_prison), y = .data[[outcome]], fill = factor(near_prison))) +
    geom_boxplot(alpha = 0.6) +
    labs(title = paste("California: Prison Proximity vs", label, "by Urbanicity"),
         x = "Within 1 Mile of Prison", 
         y = title,
         fill = "Near Prison") +
    scale_x_discrete(labels = c("No", "Yes")) +
    scale_fill_manual(values = c("lightblue", "coral"), labels = c("No", "Yes")) +
    theme_minimal() +
    facet_wrap(~urban_binary)
  ggsave(here("3-Figures", paste0("CA_", label, "_urbanicity_boxplot.png")), 
         p_ca_urb, width = 12, height = 6, dpi = 300)
}

# Save regression tables ----
# California models
modelsummary(models_CA,
             title = "California: Distance to Prison and Poor/Fair Health Outcomes",
             stars = TRUE,
             fmt = 3,
             coef_rename = c(
               "near_prison" = "Within 1 Mile to the Nearest Prison",
               "ACCESS2_CrudePrev" = "Limited Healthcare Access",
               "pct_black" = "% Black",
               "unemployment_rate" = "Unemployment Rate",
               "median_hh_income" = "Median Household Income (10k)",
               "urban_binaryurban" = "Urban"
             ),
             output = here("4-Tables", "CA_regression_results_buffer.docx"))

summary(lm(GHLTH_CrudePrev ~ near_prison + ACCESS2_CrudePrev, data = CA_health_prison))


