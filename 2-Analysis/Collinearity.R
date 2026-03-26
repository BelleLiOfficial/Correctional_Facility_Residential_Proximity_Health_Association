library(readxl)
library(here)
library(data.table)
#install.packages("car")
library(car)  # For VIF
#install.packages("corrplot")
library(corrplot)  # For correlation visualization

# Load and prepare data ----
#  ---- Data Merging and Cleaning ----
# Read and convert all to data.table
asthma_enviro         <- as.data.table(read_csv("1-Data-Management/1-Dataset/asthma_enviro.csv"))
CA_HPSA_primary_care  <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_HPSA_primary_care.csv"))
CA_tract_nearCF       <- as.data.table(read_csv("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_tracts_near_jail+prison.csv"))
CA_SES                <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_SES.csv"))
PLACES                <- as.data.table(read_csv("1-Data-Management/1-Dataset/PLACES__Census_Tract_Data_(GIS_Friendly_Format),_2021_release_20260121.csv"))
CA_incar_rate         <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_incarceration_rate_tract.csv"))
CA_ED_distance        <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_ED_distance.csv"))

# Get the percentage uninsured data from PLACES
PLACES <- PLACES[, .(TractFIPS, ACCESS2_CrudePrev)]
setnames(PLACES, old = "TractFIPS", new = "GEOID")

# Merge (left join)
CA_CF_combine <- Reduce(function(x, y) merge(x, y, by.x = "GEOID", by.y = "GEOID", all.x = TRUE),
                        list(CA_tract_nearCF, asthma_enviro, CA_HPSA_primary_care, CA_SES, PLACES, CA_incar_rate, CA_ED_distance))

# Remove the tracts that have more than half of the census population institutionalized
institution_tract <- CA_CF_combine[total_pop_crosswalked_2010/total_pop < 0.5]
institution_tract[, .(total_pop, total_pop_crosswalked_2010)]
CA_CF_final <- CA_CF_combine[!GEOID %in% institution_tract$GEOID]

# Replace NA with 0 in primary_care_HPSA
CA_CF_final[is.na(primary_care_HPSA), primary_care_HPSA := 0]

# Convert the unit of income to 10k dollars
CA_CF_final[  , median_hh_income := median_hh_income / 10000]

# Collapse RUCA categories into 4 urbanicity groups
CA_CF_final[, urban_diy := fcase(
  grepl("^\\(01\\)", RUCA_PRIMARY_2010), "metro_core",
  grepl("^\\(02\\)|^\\(03\\)", RUCA_PRIMARY_2010), "metro_commuting",
  grepl("^\\(04\\)|^\\(05\\)|^\\(06\\)", RUCA_PRIMARY_2010), "micro",
  default = "rural"
)]

# Ozone: rescale to per 0.01 unit (multiply by 100)
CA_CF_final[, ozone_100 := ozone * 100]


# Define predictor variables
predictors <- c("ACCESS2_CrudePrev", "pct_black", "pct_hispanic", "unemployment_rate", 
                "median_hh_income", "primary_care_HPSA", "ozone_100", "pm2.5", "dieselpm", 
                "incarceration_rate", "NEAR_DIST")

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

