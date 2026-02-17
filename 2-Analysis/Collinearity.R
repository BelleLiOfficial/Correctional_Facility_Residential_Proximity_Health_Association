library(readxl)
library(here)
library(data.table)
#install.packages("car")
library(car)  # For VIF
#install.packages("corrplot")
library(corrplot)  # For correlation visualization

# Load and prepare data ----
health_distance <- read_excel(here("1-Data-Management", "AR_CA_albert.xlsx"), sheet = 1)
setDT(health_distance)

# Convert meters to miles
health_distance[, NEAR_DIST_mile := NEAR_DIST * 0.000621371]

AR_dt <- health_distance[StateAbbr == "AR"]
CA_dt <- health_distance[StateAbbr == "CA"]

# Define predictor variables
predictors <- c("NEAR_DIST_mile", "ACCESS2_CrudePrev", "pct_black", "pct_hispanic", 
                "unemployment_rate", "pct_bachelors", "median_hh_income")

# 1. Correlation matrices ----
cat("\n=== ARKANSAS: Correlation Matrix ===\n")
ar_cor <- cor(AR_dt[, ..predictors], use = "complete.obs")
print(round(ar_cor, 3))

cat("\n=== CALIFORNIA: Correlation Matrix ===\n")
ca_cor <- cor(CA_dt[, ..predictors], use = "complete.obs")
print(round(ca_cor, 3))

# 2. Visualize correlations ----
png(here("3-Figures", "AR_correlation_matrix.png"), width = 800, height = 800, res = 120)
corrplot(ar_cor, method = "color", type = "upper", 
         addCoef.col = "black", number.cex = 0.7,
         tl.col = "black", tl.srt = 45,
         title = "Arkansas: Correlation Matrix",
         mar = c(0,0,2,0))
dev.off()

png(here("3-Figures", "CA_correlation_matrix.png"), width = 800, height = 800, res = 120)
corrplot(ca_cor, method = "color", type = "upper", 
         addCoef.col = "black", number.cex = 0.7,
         tl.col = "black", tl.srt = 45,
         title = "California: Correlation Matrix",
         mar = c(0,0,2,0))
dev.off()

# 3. VIF (Variance Inflation Factors) ----
# Run models and check VIF
outcomes <- c("GHLTH_CrudePrev", "SLEEP_CrudePrev", "CANCER_CrudePrev", "DEPRESSION_CrudePrev")

for(outcome in outcomes) {
  form <- as.formula(paste(outcome, "~ NEAR_DIST_10km + pct_black + pct_hispanic + unemployment_rate + pct_bachelors + median_hh_income + URBANICITY"))
  models_AR <- lm(form, data = AR_dt)
  
  cat("\n\n=== ARKANSAS: VIF Analysis ===\n")
  cat(paste0("\n", outcome, ":\n"))
  vif_values <- vif(models_AR)
  print(round(vif_values, 2))
  
  # Flag high VIF (>5 is concerning, >10 is serious)
  if(any(vif_values > 5)) {
    cat("WARNING: High VIF detected (>5)!\n")
  }
}

for(outcome in outcomes) {
  form <- as.formula(paste(outcome, "~ NEAR_DIST_10km + pct_black + pct_hispanic + unemployment_rate + pct_bachelors + median_hh_income + URBANICITY"))
  models_CA <- lm(form, data = CA_dt)
  
  cat("\n\n=== CALIFORNIA: VIF Analysis ===\n")
  cat(paste0("\n", outcome, ":\n"))
  vif_values <- vif(models_CA)
  print(round(vif_values, 2))
  
  if(any(vif_values > 5)) {
    cat("WARNING: High VIF detected (>5)!\n")
  }
}

# 4. AIC (Akaike's An Information Criterion) ----
# Run models and check AIC
outcomes <- c("GHLTH_CrudePrev", "SLEEP_CrudePrev", "CANCER_CrudePrev", "DEPRESSION_CrudePrev")

for(outcome in outcomes) {
  form <- as.formula(paste(outcome, "~ NEAR_DIST_10km + ACCESS2_CrudePrev + pct_black + pct_hispanic + URBANICITY"))
  models_AR <- lm(form, data = AR_dt)
  
  cat("\n\n=== ARKANSAS: AIC Analysis ===\n")
  cat(paste0("\n", outcome, ":\n"))
  print(AIC(models_AR, k = 8))
}

for(outcome in outcomes) {
  form <- as.formula(paste(outcome, "~ NEAR_DIST_10km + ACCESS2_CrudePrev + pct_black + pct_hispanic + URBANICITY"))
  models_CA <- lm(form, data = CA_dt)
  
  cat("\n\n=== CALIFORNIA: VIF Analysis ===\n")
  cat(paste0("\n", outcome, ":\n"))
  print(AIC(models_CA, k = 8))
}

