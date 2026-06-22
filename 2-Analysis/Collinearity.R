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
                "NEAR_DIST", "ozone_100", "pm2.5", "dieselpm", "asthma_ed_visi")

# 1. Correlation matrices ----

cat("\n=== CALIFORNIA: Correlation Matrix ===\n")
ca_cor <- cor(CA_CF_final[, ..predictors], use = "complete.obs")
print(round(ca_cor, 3))

# 2. Visualize correlations ----
png(here("3-Figures", "CA_correlation_matrix.png"), width = 1000, height = 1000, res = 130)
corrplot(ca_cor, method = "color", type = "upper", 
         addCoef.col = "black", number.cex = 0.7,
         tl.col = "black", tl.srt = 45,
         title = "California: Correlation Matrix",
         mar = c(0,1,2,0))
dev.off()

# 3. VIF (Variance Inflation Factors) ----
# Run models and check VIF


# 4. AIC (Akaike's An Information Criterion) ----
# Run models and check AIC

