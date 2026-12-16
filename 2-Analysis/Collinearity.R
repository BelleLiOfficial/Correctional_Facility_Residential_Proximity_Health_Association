library(readxl)
library(here)
library(data.table)
#install.packages("car")
library(car)  # For VIF
#install.packages("corrplot")
library(corrplot)  # For correlation visualization

# Load and prepare data ----
#  ---- Data Merging and Cleaning ----
CA_CF_final <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_CF_MLR_ready.csv"))

# Set Q5 as reference level 
CA_CF_final[, quintile := factor(quintile, levels = c("Q5", "Q4", "Q3", "Q2", "Q1"))]

# Set metro_core as reference level 
CA_CF_final$urban_diy <- factor(CA_CF_final$urban_diy, 
                                levels = c("metro_core", "metro_commuting", "micro", "rural"))


# Log transform Cleanup Sites score
CA_CF_final[, cleanup_sites_log := log10(cleanup_sites+ 1)]

# Define predictor variables
predictors <- c("ACCESS2_CrudePrev", "pct_black", "unemployment_rate", "median_hh_income",
                "POP_DENSITY", "HPSA", "cleanup_sites_log", "incarceration_rate",
                "NEAR_DIST", "ozone_100", "pm2.5", "dieselpm", "asthma_ed_visit", "traffic",
                "housing_problem_percentage", "bad_house_percentage", "percent_old_house", "low_income_housing_tax_credit_qualified")

# 1. Correlation matrices ----

cat("\n=== CALIFORNIA: Correlation Matrix ===\n")
ca_cor <- cor(CA_CF_final[, ..predictors], use = "complete.obs")
print(round(ca_cor, 3))

# 2. Visualize correlations ----
plot_ca_cor <- function() {
  corrplot(ca_cor, method = "color", type = "upper",
           order = "hclust", diag = FALSE,
           addCoef.col = "black", number.cex = 0.55,
           tl.col = "black", tl.cex = 0.7, tl.srt = 45,
           title = "California: Correlation Matrix",
           mar = c(0,0,2,0))
}

plot_ca_cor()   # shows on screen

png(here("3-Figures", "CA_correlation_matrix.png"), width = 1400, height = 1400, res = 150)
plot_ca_cor()
dev.off()