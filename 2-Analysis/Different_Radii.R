library(readr)
library(readxl)
library(data.table)

# Data Cleaning----
# Read and convert all to data.table
asthma_enviro         <- as.data.table(read_csv("1-Data-Management/1-Dataset/asthma_enviro.csv"))
CA_HPSA_primary_care  <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_HPSA_primary_care.csv"))
CA_tract_nearCF       <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_tracts_near_jail+prison.csv"))
CA_SES                <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_SES_covariate.csv"))
PLACES                <- as.data.table(read_csv("1-Data-Management/1-Dataset/PLACES__Census_Tract_Data_(GIS_Friendly_Format),_2021_release_20260121.csv"))

# Get the percentage uninsured data from PLACES
PLACES <- PLACES[, .(TractFIPS, ACCESS2_CrudePrev)]
setnames(PLACES, old = "TractFIPS", new = "GEOID")

# Merge (left join)
CA_CF_final <- Reduce(function(x, y) merge(x, y, by.x = "GEOID10", by.y = "GEOID", all.x = TRUE),
                        list(CA_tract_nearCF, asthma_enviro, CA_HPSA_primary_care, CA_SES, PLACES))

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
CA_CF_final[,   ozone_100 := ozone * 100]

Uninsur <- CA_CF_final[, .(ACCESS2_CrudePrev, pct_uninsured)]
fwrite(Uninsur, "Uninsur_comparison_table.csv")

# Clean the jail tract data and merge it to the CA_CF_final
CA_jail_tract <- read_excel("1-Data-Management/1-Dataset/Jail_tract_SpatialJoin_TableToExcel.xlsx")
setDT(CA_jail_tract)

# Extract GEOID10 values as a vector
jail_geoids <- CA_jail_tract[, GEOID10]

# Create binary indicator for prison tracts in CA_CF_final
CA_CF_final[, jail_tract := ifelse(GEOID10 %in% jail_geoids, 1, 0)]

# Clean the prison tract data and merge it to the CA_CF_final
CA_prison_tract <- read_excel("1-Data-Management/1-Dataset/CA_prison_tract_SpatialJoin_TableToExcel.xlsx")
setDT(CA_prison_tract)

# Extract GEOID10 values as a vector
prison_geoids <- CA_prison_tract[, GEOID10]

# Create binary indicator for prison tracts in CA_CF_final
CA_CF_final[, prison_tract := ifelse(GEOID10 %in% prison_geoids, 1, 0)]

# Descriptive data -----
# Get the N and population of prison tracts
CA_CF_final[prison_tract == 1, .N]
mean(CA_CF_final[prison_tract == 1, total_pop])
prison_tract_pop <- CA_CF_final[prison_tract == 1, .(GEOID10, total_pop)]

# Get the N and population of jail tracts
CA_CF_final[jail_tract == 1, .N]
mean(CA_CF_final[jail_tract == 1, total_pop])
jail_tract_pop <- CA_CF_final[jail_tract == 1, .(GEOID10, total_pop)]

# Summary of tracts and population near correctional facilities
summary_proximity <- rbindlist(list(
  # Jail proximity
  data.table(
    Facility = "Jail",
    Radius = "0.5 mile",
    N_Tracts = sum(CA_CF_final$near_jail_half == 1, na.rm = TRUE),
    Pct_Tracts = sprintf("%.1f%%", mean(CA_CF_final$near_jail_half == 1, na.rm = TRUE) * 100),
    Population = sum(CA_CF_final[near_jail_half == 1, total_pop], na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(CA_CF_final[near_jail_half == 1, total_pop], na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100)
  ),
  data.table(
    Facility = "Jail",
    Radius = "1 mile",
    N_Tracts = sum(CA_CF_final$near_jail_one == 1, na.rm = TRUE),
    Pct_Tracts = sprintf("%.1f%%", mean(CA_CF_final$near_jail_one == 1, na.rm = TRUE) * 100),
    Population = sum(CA_CF_final[near_jail_one == 1, total_pop], na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(CA_CF_final[near_jail_one == 1, total_pop], na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100)
  ),
  data.table(
    Facility = "Jail",
    Radius = "2 miles",
    N_Tracts = sum(CA_CF_final$near_jail_two == 1, na.rm = TRUE),
    Pct_Tracts = sprintf("%.1f%%", mean(CA_CF_final$near_jail_two == 1, na.rm = TRUE) * 100),
    Population = sum(CA_CF_final[near_jail_two == 1, total_pop], na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(CA_CF_final[near_jail_two == 1, total_pop], na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100)
  ),
  # Prison proximity
  data.table(
    Facility = "Prison",
    Radius = "0.5 mile",
    N_Tracts = sum(CA_CF_final$near_prison_half == 1, na.rm = TRUE),
    Pct_Tracts = sprintf("%.1f%%", mean(CA_CF_final$near_prison_half == 1, na.rm = TRUE) * 100),
    Population = sum(CA_CF_final[near_prison_half == 1, total_pop], na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(CA_CF_final[near_prison_half == 1, total_pop], na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100)
  ),
  data.table(
    Facility = "Prison",
    Radius = "1 mile",
    N_Tracts = sum(CA_CF_final$near_prison_one == 1, na.rm = TRUE),
    Pct_Tracts = sprintf("%.1f%%", mean(CA_CF_final$near_prison_one == 1, na.rm = TRUE) * 100),
    Population = sum(CA_CF_final[near_prison_one == 1, total_pop], na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(CA_CF_final[near_prison_one == 1, total_pop], na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100)
  ),
  data.table(
    Facility = "Prison",
    Radius = "2 miles",
    N_Tracts = sum(CA_CF_final$near_prison_two == 1, na.rm = TRUE),
    Pct_Tracts = sprintf("%.1f%%", mean(CA_CF_final$near_prison_two == 1, na.rm = TRUE) * 100),
    Population = sum(CA_CF_final[near_prison_two == 1, total_pop], na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(CA_CF_final[near_prison_two == 1, total_pop], na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100)
  )
))

print(summary_proximity)

# Table Generating------
# Set metro_core as reference level
CA_CF_final[, urban_diy := factor(urban_diy, levels = c("metro_core", "metro_commuting", "micro", "rural"))]

# Define outcomes and radii
outcomes <- c("asthma_ed_visit")
outcome_labels <- c(
asthma_ed_visit = "Asthma ED Visits"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income +
urban_diy + primary_care_HPSA + ozone_100 + pm2.5 + dieselpm"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL TABLES ────────────────────────────────────────────────────────────────
library(modelsummary)
library(flextable)

jail_radii <- c("near_jail_half", "near_jail_one", "near_jail_two")
jail_radius_labels <- c(
near_jail_half   = "Within 0.5 Miles",
near_jail_one    = "Within 1 Mile" ,
near_jail_two    = "Within 2 Mile" 
)

for (radius in jail_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_final)
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = 5,
    stars     = FALSE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "primary_care_HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM" ,
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Jail and Health Outcomes —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_", radius, ".docx")
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── JAIL TABLES (NO JAIL TRACTS)──────────────────────────────────────────────
library(modelsummary)
library(flextable)

# Define prison radii and labels
jail_radii <- c("near_jail_half", "near_jail_one", "near_jail_two")
jail_radius_labels <- c(
  near_jail_half   = "Within 0.5 Miles",
  near_jail_one    = "Within 1 Mile",
  near_jail_two    = "Within 2 Mile"
)

# Exclude jail tracts from analysis
CA_CF_analysis <- CA_CF_final[jail_tract == 0]

# Run models for each radius
for (radius in jail_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_analysis)  # Using filtered data
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = fmt_normal,
    stars     = FALSE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "primary_care_HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Jail and Health Outcomes Excluding Tracts that Contain Prions —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_without_jail_tracts_", radius, ".docx")
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── PRISON TABLES ────────────────────────────────────────────────────────────────
library(modelsummary)
library(flextable)

prison_radii <- c("near_prison_half", "near_prison_one", "near_prison_two")
prison_radius_labels <- c(
  near_prison_half   = "Within 0.5 Miles",
  near_prison_one    = "Within 1 Mile" ,
  near_prison_two    = "Within 2 Mile" 
)

for (radius in prison_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_final)
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = 5,
    stars     = FALSE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_prison_half"     = "Near Prison (0.5 mi)",
      "near_prison_one"      = "Near Prison (1 mi)",
      "near_prison_two"      = "Near Prison (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "primary_care_HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM" ,
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Prison and Health Outcomes —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_", radius, ".docx")
  )
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}

# ── PRISON TABLES (NO PRISON TRACTS)──────────────────────────────────────────────
library(modelsummary)
library(flextable)

# Define prison radii and labels
prison_radii <- c("near_prison_half", "near_prison_one", "near_prison_two")
prison_radius_labels <- c(
  near_prison_half   = "Within 0.5 Miles",
  near_prison_one    = "Within 1 Mile",
  near_prison_two    = "Within 2 Mile"
)

# Exclude prison tracts from analysis
CA_CF_analysis <- CA_CF_final[prison_tract == 0]

# Run models for each radius
for (radius in prison_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_analysis)  # Using filtered data
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = fmt_normal,
    stars     = FALSE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_prison_half"     = "Near Prison (0.5 mi)",
      "near_prison_one"      = "Near Prison (1 mi)",
      "near_prison_two"      = "Near Prison (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "primary_care_HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Prison and Health Outcomes Excluding Tracts that Contain Prions —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_without_prison_tracts_", radius, ".docx")
  )
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}

# ── PRISON TABLES (NO PRISON TRACTS & INTERACTION)──────────────────────────────────────────────
library(modelsummary)
library(flextable)

covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + primary_care_HPSA + ozone_100 + pm2.5 + dieselpm"

# Define prison radii and labels
prison_radii <- c("near_prison_half", "near_prison_one", "near_prison_two")
prison_radius_labels <- c(
  near_prison_half   = "Within 0.5 Miles",
  near_prison_one    = "Within 1 Mile",
  near_prison_two    = "Within 2 Mile"
)

# Exclude prison tracts from analysis
CA_CF_analysis <- CA_CF_final[prison_tract == 0]

# Run models for each radius
for (radius in prison_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius,  "* urban_diy +", covariates))
    lm(formula, data = CA_CF_analysis)  # Using filtered data
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = fmt_normal,
    stars     = FALSE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      # Main effects
      "near_prison_half"     = "Near Prison (0.5 mi)",
      "near_prison_one"      = "Near Prison (1 mi)",
      "near_prison_two"      = "Near Prison (2 mi)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      
      # Interaction terms
      "near_prison_half:urban_diymetro_commuting" = "Prison (0.5 mi) × Metro Commuting",
      "near_prison_half:urban_diymicro"           = "Prison (0.5 mi) × Micro",
      "near_prison_half:urban_diyrural"           = "Prison (0.5 mi) × Rural",
      "near_prison_one:urban_diymetro_commuting"  = "Prison (1 mi) × Metro Commuting",
      "near_prison_one:urban_diymicro"            = "Prison (1 mi) × Micro",
      "near_prison_one:urban_diyrural"            = "Prison (1 mi) × Rural",
      "near_prison_two:urban_diymetro_commuting"  = "Prison (2 mi) × Metro Commuting",
      "near_prison_two:urban_diymicro"            = "Prison (2 mi) × Micro",
      "near_prison_two:urban_diyrural"            = "Prison (2 mi) × Rural",
      
      # Other covariates
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "primary_care_HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Prison and Health Outcomes Excluding Tracts that Contain Prions —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_without_prison_tracts_", radius, ".docx")
  )
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}