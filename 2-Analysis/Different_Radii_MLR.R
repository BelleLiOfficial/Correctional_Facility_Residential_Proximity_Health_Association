# Multiple linear regression: asthma ED visit rate and residential proximity to correctional facilities
library(readr)
library(data.table)
library(flextable)

CA_CF_final <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_CF_MLR_ready.csv"))

# Set Q5 as reference level 
CA_CF_final[, quintile := factor(quintile, levels = c("Q5", "Q4", "Q3", "Q2", "Q1"))]

# Set metro_core as reference level 
CA_CF_final$urban_diy <- factor(CA_CF_final$urban_diy, 
                                levels = c("metro_core", "metro_commuting", "micro", "rural"))


# Log transform Cleanup Sites score
CA_CF_final[, cleanup_sites_log := log10(cleanup_sites+ 1)]


# Understand Cleanup Sites's distribution and correlation with CFs
hist(CA_CF_final$cleanup_sites_log, breaks = 40)
quantile(CA_CF_final$cleanup_sites_log, na.rm = TRUE)
cor.test(CA_CF_final$cleanup_sites_log, as.numeric(CA_CF_final$near_jail_half))
cor.test(CA_CF_final$cleanup_sites_log, as.numeric(CA_CF_final$near_prison_half))

#  ---- Descriptive data ----
# Define proximity variables
prox_list <- list(
  c("near_jail_half", "Jail", "0.5 mile"),
  c("near_jail_one", "Jail", "1 mile"),
  c("near_jail_two", "Jail", "2 miles"),
  c("near_prison_half", "Prison", "0.5 mile"),
  c("near_prison_one", "Prison", "1 mile"),
  c("near_prison_two", "Prison", "2 miles")
)

# Calculate all summaries
summary_enhanced <- rbindlist(lapply(prox_list, function(p) {
  dt_sub <- CA_CF_final[get(p[1]) == 1]
  data.table(
    ID = paste(p[2], p[3]),
    N_Tracts = nrow(dt_sub),
    Pct_Tracts = sprintf("%.1f%%", nrow(dt_sub) / nrow(CA_CF_final) * 100),
    Population = sum(dt_sub$total_pop, na.rm = TRUE),
    Pct_Population = sprintf("%.1f%%", sum(dt_sub$total_pop, na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100),
    Metro_Core_Pct = sprintf("%.1f%%", mean(dt_sub$urban_diy == "metro_core", na.rm = TRUE) * 100),
    Metro_Commuting_Pct = sprintf("%.1f%%", mean(dt_sub$urban_diy == "metro_commuting", na.rm = TRUE) * 100),
    Micro_Pct = sprintf("%.1f%%", mean(dt_sub$urban_diy == "micro", na.rm = TRUE) * 100),
    Rural_Pct = sprintf("%.1f%%", mean(dt_sub$urban_diy == "rural", na.rm = TRUE) * 100)
  )
}))

# Transpose: variables as rows
summary_wide <- dcast(
  melt(summary_enhanced, id.vars = "ID"),
  variable ~ ID
)

# Export to Word
save_as_docx(
  autofit(
    set_header_labels(
      set_caption(
        flextable(summary_wide),
        "Numbers of Census Tracts, Population, and Urbanicity Distribution by Proximity to Correctional Facilities"
      ),
      variable = "Measure"
    )
  ),
  path = "4-Tables/proximity_summary_transposed.docx"
)

# Summary of urbanicity of tracts near correctional facilities

# Get total tracts by urbanicity
urbanicity_totals <- CA_CF_final[, .(Total_Tracts = .N), by = quintile]

# Summary of urbanicity of tracts near correctional facilities
urbanicity_summary <- rbindlist(list(
  # Jail proximity
  CA_CF_final[near_jail_half == 1, .(N_Tracts = .N), by = quintile][, `:=`(Facility = "Jail", Radius = "0.5 mile")],
  CA_CF_final[near_jail_one == 1, .(N_Tracts = .N), by = quintile][, `:=`(Facility = "Jail", Radius = "1 mile")],
  CA_CF_final[near_jail_two == 1, .(N_Tracts = .N), by = quintile][, `:=`(Facility = "Jail", Radius = "2 miles")],
  
  # Prison proximity
  CA_CF_final[near_prison_half == 1, .(N_Tracts = .N), by = quintile][, `:=`(Facility = "Prison", Radius = "0.5 mile")],
  CA_CF_final[near_prison_one == 1, .(N_Tracts = .N), by = quintile][, `:=`(Facility = "Prison", Radius = "1 mile")],
  CA_CF_final[near_prison_two == 1, .(N_Tracts = .N), by = quintile][, `:=`(Facility = "Prison", Radius = "2 miles")]
))

# Merge with totals and calculate percentage
urbanicity_summary <- urbanicity_summary[urbanicity_totals, on = "quintile"]
urbanicity_summary[, Pct := sprintf("%.1f%%", N_Tracts / Total_Tracts * 100)]
urbanicity_summary <- urbanicity_summary[, .(Facility, Radius, Urbanicity = quintile, N_Tracts, Pct)]

print(urbanicity_summary)

library(ggplot2)
ggplot(urbanicity_summary, aes(x = Urbanicity, y = N_Tracts, fill = Facility)) +
  geom_col(position = "dodge") +
  facet_wrap(~ Radius, scales = "free_y") +
  labs(title = "Number of Tracts by Urbanicity, Facility Type, and Radii",
       x = "Urbanicity Quintile",
       y = "Number of Tracts") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Wide format for easier comparison
urbanicity_wide <- dcast(
  urbanicity_summary,
  Facility + Urbanicity ~ Radius,
  value.var = c("N_Tracts", "Pct")
)

print(urbanicity_wide)

# Generate a median age by population density boxplot
library(ggplot2)

n_labels <- CA_CF_final[, .(n = .N), by = quintile]

ggplot(CA_CF_final, aes(x = quintile, y = median_age)) +
  geom_boxplot(position = "dodge") +
  geom_text(data = n_labels, aes(label = paste0("N=", n), y = 85), 
            position = position_dodge(0.75), size = 3) +
  labs(title = "Median Age by Population Density Quintile",
       x = "Population Density Quintile", y = "Median Age") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Generate a median age by urbanicity boxplot

n_labels <- CA_CF_final[, .(n = .N), by = urban_diy]

ggplot(CA_CF_final, aes(x = urban_diy, y = median_age)) +
  geom_boxplot(position = "dodge") +
  geom_text(data = n_labels, aes(label = paste0("N=", n), y = 85), 
            position = position_dodge(0.75), size = 3) +
  labs(title = "Median Age by Population Density Quintile",
       x = "Urbanicity", y = "Median Age") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Generate a median age, urbanicity, and popuylation density boxplot

n_labels <- CA_CF_final[, .(n = .N), by = .(quintile, urban_diy)]

ggplot(CA_CF_final, aes(x = quintile, y = median_age, fill = urban_diy)) +
  geom_boxplot(position = "dodge") +
  geom_text(data = n_labels, aes(label = paste0("N=", n), y = 85), 
            position = position_dodge(0.75), size = 3) +
  labs(title = "Median Age by Population Density Quintile and Urbanicity",
       x = "Population Density Quintile", y = "Median Age") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ----- Bivariate Results ------
outcomes <- c("asthma_ed_visit")
outcome_labels <- c(asthma_ed_visit = "Asthma ED Visits")

# Define radii for jail and prison
jail_radii <- c("near_jail_half", "near_jail_one", "near_jail_two")
prison_radii <- c("near_prison_half", "near_prison_one", "near_prison_two")

radius_labels <- c(
  near_jail_half    = "Jail: Within 0.5 Miles",
  near_jail_one     = "Jail: Within 1 Mile",
  near_jail_two     = "Jail: Within 2 Miles",
  near_prison_half  = "Prison: Within 0.5 Miles",
  near_prison_one   = "Prison: Within 1 Mile",
  near_prison_two   = "Prison: Within 2 Miles"
)

# Run all models (jail + prison) for each outcome
all_radii <- c(jail_radii, prison_radii)

models <- lapply(all_radii, function(radius) {
  formula <- as.formula(paste("asthma_ed_visit ~", radius))
  lm(formula, data = CA_CF_final)
})
names(models) <- radius_labels[all_radii]

# Generate table
modelsummary(
  models,
  fmt        = 2,
  statistic  = "({std.error})", 
  stars      = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
  coef_omit  = "(Intercept)",     # hide intercept row
  gof_map    = c("nobs", "r.squared"),
  title      = "Bivariate Associations: Proximity to Correctional Facilities and Asthma ED Visits",
  output     = "flextable"
)

#  ----- Table Generating (SES Covariates)------

# Define outcomes and radii
outcomes <- c("asthma_ed_visit")
outcome_labels <- c(
asthma_ed_visit = "Asthma ED Visits"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + median_age + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL TABLES ────────────────────────────────────────────────────────────────
library(modelsummary)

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
    fmt       = 3,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "median_age"         = "Median Age",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "quintileQ4"          = "Medium-high population density (vs High density)",
      "quintileQ3"          = "Medium population density (vs High density)",
      "quintileQ2"          = "Medium-low population density (vs High density)",
      "quintileQ1"          = "Low population density (vs High density)",
      "HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "cleanup_sites_log"      = "Cleanup Sites (log transformed)",
      "incarceration_rate" = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"          = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Jail and Health Outcomes —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_", radius, ".docx"),
    notes     = "38 tracts with >50% institutionalized population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── JAIL TABLES (NO JAIL TRACTS)──────────────────────────────────────────────
library(modelsummary)


# Define prison radii and labels
jail_radii <- c("near_jail_half", "near_jail_one", "near_jail_two")
jail_radius_labels <- c(
  near_jail_half   = "Within 0.5 Miles",
  near_jail_one    = "Within 1 Mile",
  near_jail_two    = "Within 2 Mile"
)

# Exclude jail tracts from analysis
CA_CF_analysis <- CA_CF_final[jail_tract == 0]

# Check the sample size
sum(CA_CF_analysis$near_jail_half==1)
sum(CA_CF_analysis$near_jail_one==1)
sum(CA_CF_analysis$near_jail_two==1)

# Run models for each radius
for (radius in jail_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_analysis)  # Using filtered data
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = 3,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_age"         = "Median Age",
      "median_hh_income"   = "Median HH Income (10k)",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "quintileQ4"          = "Medium-high population density (vs High density)",
      "quintileQ3"          = "Medium population density (vs High density)",
      "quintileQ2"          = "Medium-low population density (vs High density)",
      "quintileQ1"          = "Low population density (vs High density)",
      "HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "cleanup_sites_log"      = "Cleanup Sites (log transformed)",
      "incarceration_rate" = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"          = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Jail and Health Outcomes Excluding Tracts that Contain Jails —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_without_jail_tracts_", radius, ".docx"),
    notes     = "38 tracts with >50% institutionalized population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── PRISON TABLES ────────────────────────────────────────────────────────────────
library(modelsummary)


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
    fmt       = 3,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_prison_half"     = "Near Prison (0.5 mi)",
      "near_prison_one"      = "Near Prison (1 mi)",
      "near_prison_two"      = "Near Prison (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "median_age"         = "Median Age",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "quintileQ4"          = "Medium-high population density (vs High density)",
      "quintileQ3"          = "Medium population density (vs High density)",
      "quintileQ2"          = "Medium-low population density (vs High density)",
      "quintileQ1"          = "Low population density (vs High density)",
      "HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM" ,
      "cleanup_sites_log"      = "Cleanup Sites (log transformed)",
      "incarceration_rate" = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"          = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Prison and Health Outcomes —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_", radius, ".docx"),
    notes     = "38 tracts with >50% institutionalized population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}

# ── PRISON TABLES (NO PRISON TRACTS)──────────────────────────────────────────────
library(modelsummary)


# Define prison radii and labels
prison_radii <- c("near_prison_half", "near_prison_one", "near_prison_two")
prison_radius_labels <- c(
  near_prison_half   = "Within 0.5 Miles",
  near_prison_one    = "Within 1 Mile",
  near_prison_two    = "Within 2 Mile"
)

# Exclude prison tracts from analysis
CA_CF_analysis <- CA_CF_final[prison_tract == 0]

# Check the sample size
sum(CA_CF_analysis$near_prison_half==1)
sum(CA_CF_analysis$near_prison_one==1)
sum(CA_CF_analysis$near_prison_two==1)

# Run models for each radius
for (radius in prison_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_analysis)  # Using filtered data
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    fmt       = 3,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_prison_half"     = "Near Prison (0.5 mi)",
      "near_prison_one"      = "Near Prison (1 mi)",
      "near_prison_two"      = "Near Prison (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "median_age"         = "Median Age",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "quintileQ4"          = "Medium-high population density (vs High density)",
      "quintileQ3"          = "Medium population density (vs High density)",
      "quintileQ2"          = "Medium-low population density (vs High density)",
      "quintileQ1"          = "Low population density (vs High density)",
      "HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "cleanup_sites_log"      = "Cleanup Sites (log transformed)",
      "incarceration_rate" = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"          = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Prison and Health Outcomes Excluding Tracts that Contain Prions —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_without_prison_tracts_", radius, ".docx"),
    notes     = "38 tracts with >50% institutionalized population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}

# Define outcomes and radii
outcomes <- c("asthma_ed_visit")
outcome_labels <- c(
  asthma_ed_visit = "Asthma ED Visits"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + median_age + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL + PRISON TABLES ────────────────────────────────────────────────────────────────

# Define outcomes and radii
outcomes <- c("asthma_ed_visit")
outcome_labels <- c(
  asthma_ed_visit = "Asthma ED Visits"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + median_age + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

library(modelsummary)


radii <- c("near_jail_half + near_prison_half", "near_jail_one + near_prison_one", "near_jail_two + near_prison_two")
radius_labels <- setNames(
  c("Within 0.5 Miles", "Within 1 Mile", "Within 2 Miles"),
  radii
)

for (radius in radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_final)
  })
  names(models) <- outcome_labels[outcomes]

  
  modelsummary(
    models,
    fmt       = 3,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = c(
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "near_prison_half"     = "Near Prison (0.5 mi)",
      "near_prison_one"      = "Near Prison (1 mi)",
      "near_prison_two"      = "Near Prison (2 mi)",
      "ACCESS2_CrudePrev"      = "No Health Insurance (%)",
      "pct_black"          = "% Black",
      "unemployment_rate"  = "Unemployment Rate",
      "median_hh_income"   = "Median HH Income (10k)",
      "median_age"         = "Median Age",
      "urban_diymetro_commuting" = "Metro Commuting (vs Metro Core)",
      "urban_diymicro"           = "Micro (vs Metro Core)",
      "urban_diyrural"           = "Rural (vs Metro Core)",
      "quintileQ4"          = "Medium-high population density (vs High density)",
      "quintileQ3"          = "Medium population density (vs High density)",
      "quintileQ2"          = "Medium-low population density (vs High density)",
      "quintileQ1"          = "Low population density (vs High density)",
      "HPSA"  = "Primary Care HPSA Score",
      "ozone_100"          = "Ozone (per 0.01 unit)",
      "pm2.5"              = "PM2.5",
      "dieselpm"           = "Deisel PM",
      "cleanup_sites_log"      = "Cleanup Sites (log transformed)",
      "incarceration_rate" = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"          = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"        = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to Carceral Facilities and Health Outcomes —", radius_labels[radius]),
    output    = paste0("4-Tables/table_", radius, ".docx"),
    notes     = "Note: 38 tracts with >50% institutionalized population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}
