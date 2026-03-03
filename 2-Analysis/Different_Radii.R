library(readr)
library(data.table)

# Data Cleaning----
# Read and convert all to data.table
asthma_enviro                <- as.data.table(read_csv("1-Data-Management/1-Dataset/asthma_enviro.csv"))
CA_HPSA_primary_care         <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_HPSA_primary_care.csv"))
CA_health_jail_buffer        <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_health_jail_buffer_covariates.csv"))
CA_health_prison_buffer      <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_health_prison_buffer_covariates.csv"))

setnames(CA_health_jail_buffer, "near_jail_quater", "near_jail_quarter") 

# Merge (left join)
CA_jail_final <- Reduce(function(x, y) merge(x, y, by.x = "TractFIPS", by.y = "GEOID", all.x = TRUE),
                        list(CA_health_jail_buffer, asthma_enviro, CA_HPSA_primary_care))

CA_prison_final <- Reduce(function(x, y) merge(x, y, by.x = "TractFIPS", by.y = "GEOID", all.x = TRUE),
                          list(CA_health_prison_buffer, asthma_enviro, CA_HPSA_primary_care))

# Replace NA with 0 in primary_care_HPSA
CA_jail_final[is.na(primary_care_HPSA), primary_care_HPSA := 0]
CA_prison_final[is.na(primary_care_HPSA), primary_care_HPSA := 0]

# Frequency table for primary_care_HPSA
CA_jail_final[, .N, by = primary_care_HPSA][order(primary_care_HPSA)]

# Convert the unit of income to 10k dollars
CA_jail_final[  , median_hh_income := median_hh_income / 10000]
CA_prison_final[, median_hh_income := median_hh_income / 10000]

# Collapse RUCA categories into 4 urbanicity groups
CA_jail_final[, urban_diy := fcase(
  grepl("^\\(01\\)", RUCA_PRIMARY_2010), "metro_core",
  grepl("^\\(02\\)|^\\(03\\)", RUCA_PRIMARY_2010), "metro_commuting",
  grepl("^\\(04\\)|^\\(05\\)|^\\(06\\)", RUCA_PRIMARY_2010), "micro",
  default = "rural"
)]

CA_prison_final[, urban_diy := fcase(
  grepl("^\\(01\\)", RUCA_PRIMARY_2010), "metro_core",
  grepl("^\\(02\\)|^\\(03\\)", RUCA_PRIMARY_2010), "metro_commuting",
  grepl("^\\(04\\)|^\\(05\\)|^\\(06\\)", RUCA_PRIMARY_2010), "micro",
  default = "rural"
)]

# Ozone: rescale to per 0.01 unit (multiply by 100)
CA_jail_final[,   ozone_100 := ozone * 100]
CA_prison_final[, ozone_100 := ozone * 100]


# Table Generating------
library(modelsummary)
library(fixest)

# Set metro_core as reference level
CA_jail_final[, urban_diy := factor(urban_diy, levels = c("metro_core", "metro_commuting", "micro", "rural"))]
CA_prison_final[, urban_diy := factor(urban_diy, levels = c("metro_core", "metro_commuting", "micro", "rural"))]

# Define outcomes and radii
outcomes <- c("asthma_ed_visit")
outcome_labels <- c(
asthma_ed_visit = "Asthma ED Visits"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income +
urban_diy + primary_care_HPSA + ozone_100 + pm2.5"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL TABLES ────────────────────────────────────────────────────────────────
library(modelsummary)
library(flextable)

jail_radii <- c("near_jail_quarter", "near_jail_half", "near_jail_one", "near_jail_two" , "near_jail_five")
jail_radius_labels <- c(
near_jail_quarter = "Within 0.25 Miles",
near_jail_half   = "Within 0.5 Miles",
near_jail_one    = "Within 1 Mile" ,
near_jail_two    = "Within 2 Mile" ,
near_jail_five   = "Within 5 Mile" 
)

for (radius in jail_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_jail_final)
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = fmt_normal,
    stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
    coef_map  = c(
      "near_jail_quarter"   = "Near Jail (0.25 mi)",
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "near_jail_five"      = "Near Jail (5 mi)",
      "ACCESS2_CrudePrev"  = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "primary_care_HPSA"  = "Primary Care HPSA Score",
      "ozone_100"       = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Jail and Health Outcomes —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_", radius, ".docx")
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# Descriptive data -----
# Create comprehensive summary with percentages
summary_table <- data.table(
  Facility = c("Jail (0.25 mi)", "Jail (0.5 mi)", "Jail (1 mi)", "Jail (2 mi)", "Jail (5 mi)",
               "Prison (1 mi)", "Prison (2 mi)", "Prison (5 mi)"),
  N_Tracts_Near = c(
    CA_jail_final[near_jail_quarter == 1, .N],
    CA_jail_final[near_jail_half == 1, .N],
    CA_jail_final[near_jail_one == 1, .N],
    CA_jail_final[near_jail_two == 1, .N],
    CA_jail_final[near_jail_five == 1, .N],
    CA_prison_final[near_prison_one == 1, .N],
    CA_prison_final[near_prison_two == 1, .N],
    CA_prison_final[near_prison_five == 1, .N]
  ),
  N_Tracts_Total = c(
    CA_jail_final[, .N],
    CA_jail_final[, .N],
    CA_jail_final[, .N],
    CA_jail_final[, .N],
    CA_jail_final[, .N],
    CA_prison_final[, .N],
    CA_prison_final[, .N],
    CA_prison_final[, .N]
  ),
  Population_Near = c(
    CA_jail_final[near_jail_quarter == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[near_jail_half == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[near_jail_one == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[near_jail_two == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[near_jail_five == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_prison_final[near_prison_one == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_prison_final[near_prison_two == 1, sum(TotalPopulation, na.rm = TRUE)],
    CA_prison_final[near_prison_five == 1, sum(TotalPopulation, na.rm = TRUE)]
  ),
  Population_Total = c(
    CA_jail_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_jail_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_prison_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_prison_final[, sum(TotalPopulation, na.rm = TRUE)],
    CA_prison_final[, sum(TotalPopulation, na.rm = TRUE)]
  )
)

# Calculate percentages
summary_table[, `:=`(
  Pct_Tracts = round((N_Tracts_Near / N_Tracts_Total) * 100, 2),
  Pct_Population = round((Population_Near / Population_Total) * 100, 2)
)]

print(summary_table)



