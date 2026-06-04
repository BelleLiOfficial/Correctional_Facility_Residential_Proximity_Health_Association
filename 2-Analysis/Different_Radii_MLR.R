# Multiple linear regression: asthma ED visit rate and residential proximity to correctional facilities
library(readr)
library(data.table)
library(flextable)
library(modelsummary)


CA_CF_final <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_CF_MLR_ready.csv"))

# Set Q5 as reference level 
CA_CF_final[, quintile := factor(quintile, levels = c("Q5", "Q4", "Q3", "Q2", "Q1"))]

# Set metro_core as reference level 
CA_CF_final$urban_diy <- factor(CA_CF_final$urban_diy, 
                                levels = c("metro_core", "metro_commuting", "micro", "rural"))


# Log transform Cleanup Sites score and Asthma ED visit score
CA_CF_final[, cleanup_sites_log := log10(cleanup_sites+ 1)]
CA_CF_final[, asthma_log := log(asthma_ed_visit+ 1)]


#  ---- Descriptive data ----

# ── VARIABLE DEFINITIONS ──────────────────────────────────────────────────────

# Covariate column names for descriptive table
vars <- c(
  "ACCESS2_CrudePrev", "pct_black", "unemployment_rate", "median_hh_income",
  "POP_DENSITY", "HPSA", "cleanup_sites_log", "incarceration_rate",
  "NEAR_DIST", "ozone_100", "pm2.5", "dieselpm", "asthma_log"
)

# Display labels for each covariate
labels <- c(
  ACCESS2_CrudePrev  = "No Health Insurance (%)",
  pct_black          = "% Black Residents",
  unemployment_rate  = "Unemployment Rate",
  median_hh_income   = "Median Household Income (per $10k)",
  POP_DENSITY        = "Population Density",
  HPSA               = "Primary Care HPSA Score",
  cleanup_sites_log  = "Cleanup Site Score (log)",
  incarceration_rate = "State Prison Incarceration Rate (per 1k)",
  NEAR_DIST          = "Distance to Nearest ED (straight-line)",
  ozone_100          = "Ozone (per 0.01 unit)",
  pm2.5              = "PM2.5",
  dieselpm           = "Diesel PM",
  asthma_log    = "Asthma ED Visit Rate (per 100k, age-adjusted, log)"
)

# Buffer column names and their display labels
buffers <- c(
  "near_jail_half", "near_jail_one", "near_jail_two",
  "near_prison_half", "near_prison_one", "near_prison_two"
)

buffer_labels <- c(
  near_jail_half   = "Jail ≤0.5 mi",  near_jail_one    = "Jail ≤1 mi",
  near_jail_two    = "Jail ≤2 mi",    near_prison_half = "Prison ≤0.5 mi",
  near_prison_one  = "Prison ≤1 mi",  near_prison_two  = "Prison ≤2 mi"
)

# ── MEDIAN / IQR TABLE ────────────────────────────────────────────────────────

# Helper: compute median and IQR for all vars in a given subset
summarise_vars <- function(dt, group_name) {
  rbindlist(lapply(vars, function(v) {
    x <- dt[[v]]
    q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
    data.table(
      Group    = group_name,
      Variable = labels[v],
      Median   = round(median(x, na.rm = TRUE), 2),
      IQR      = paste0("(", round(q[[1]], 2), ", ", round(q[[2]], 2), ")")
    )
  }))
}

# Compute for total sample and each proximity buffer, then stack
result <- rbindlist(c(
  list(summarise_vars(CA_CF_final, "Total")),
  lapply(buffers, function(b) summarise_vars(CA_CF_final[get(b) == 1], buffer_labels[b]))
))

setcolorder(result, c("Group", "Variable", "Median", "IQR"))

# Pivot wide: one row per variable, one column-pair per group
result_wide <- dcast(result, Variable ~ Group, value.var = c("Median", "IQR"))

fwrite(result_wide, "4-Tables/covariate_summary.csv")

# ── HPSA SUPPLEMENTAL SUMMARY ─────────────────────────────────────────────────
# HPSA median = 0 in most buffers (zero-inflated); report % designated and
# mean score among all tracts as more informative summaries

hpsa_pct <- data.table(buffer = character(), pct_HPSA = numeric(), mean_HPSA = numeric())

for (b in buffers) {
  hpsa_pct <- rbind(hpsa_pct, data.table(
    buffer    = buffer_labels[b],
    pct_HPSA  = CA_CF_final[HPSA > 0 & get(b) == 1, .N] / CA_CF_final[get(b) == 1, .N] * 100,
    mean_HPSA = mean(CA_CF_final[get(b) == 1, HPSA])
  ))
}

CA_CF_final[HPSA > 0, .N] / CA_CF_final[,.N]* 100
mean(CA_CF_final$HPSA, na.rm = TRUE)


# ── PROXIMITY SUMMARY TABLE ───────────────────────────────────────────────────
# For each buffer: tract count, population coverage, and urbanicity distribution
# Helper: compute tract count, population, and urbanicity for a given subset
summary_tract <- function(dt, group_name) {
  data.table(
    Group               = group_name,
    N_Tracts            = nrow(dt),
    Pct_Tracts          = sprintf("%.1f%%", nrow(dt) / nrow(CA_CF_final) * 100),
    Population          = sum(dt$total_pop, na.rm = TRUE),
    Pct_Population      = sprintf("%.1f%%", sum(dt$total_pop, na.rm = TRUE) / sum(CA_CF_final$total_pop, na.rm = TRUE) * 100),
    Metro_Core_Pct      = sprintf("%.1f%%", mean(dt$urban_diy == "metro_core", na.rm = TRUE) * 100),
    Metro_Commuting_Pct = sprintf("%.1f%%", mean(dt$urban_diy == "metro_commuting", na.rm = TRUE) * 100),
    Micro_Pct           = sprintf("%.1f%%", mean(dt$urban_diy == "micro", na.rm = TRUE) * 100),
    Rural_Pct           = sprintf("%.1f%%", mean(dt$urban_diy == "rural", na.rm = TRUE) * 100)
  )
}

result <- rbindlist(c(
  list(summary_tract(CA_CF_final, "Total")),
  lapply(buffers, function(b) summary_tract(CA_CF_final[get(b) == 1], buffer_labels[b]))
))

result_wide <- dcast(melt(result, id.vars = "Group"), variable ~ Group)

# ── EXPORT ────────────────────────────────────────────────────────────────────
save_as_docx(
  autofit(
    set_header_labels(
      set_caption(
        flextable(result_wide),
        "Numbers of Census Tracts, Population, and Urbanicity Distribution by Proximity to Correctional Facilities"
      ),
      variable = "Measure"
    )
  ),
  path = "4-Tables/proximity_summary_transposed.docx"
)

# ---- Summary of urbanicity of tracts near correctional facilities ---- 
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


# ----- Bivariate Results ------
outcomes <- c("asthma_log")
outcome_labels <- c(asthma_log = "Asthma ED Visits (log)")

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
  formula <- as.formula(paste("asthma_log ~", radius))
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
  title      = "Bivariate Associations: Proximity to Correctional Facilities and Log Transformed Asthma ED Visits (County Jails and State Prisons)",
  output     = "flextable"
)

#  ----- Table Generating (SES Covariates)------

# Define outcomes and radii
outcomes <- c("asthma_log")
outcome_labels <- c(
asthma_log = "Asthma ED Visits (log)"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL TABLES ────────────────────────────────────────────────────────────────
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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to County Jail and Health Outcomes —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── JAIL TABLES (NO JAIL TRACTS)──────────────────────────────────────────────
# Define prison radii and labels
jail_radii <- c("near_jail_half", "near_jail_one", "near_jail_two")
jail_radius_labels <- c(
  near_jail_half   = "Within 0.5 Miles",
  near_jail_one    = "Within 1 Mile",
  near_jail_two    = "Within 2 Mile"
)

# Exclude jail tracts from analysis
CA_CF_analysis <- CA_CF_final[county_jail_tract == 0]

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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to County Jail and Health Outcomes Excluding Tracts that Contain County Jails —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_without_jail_tracts_", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── PRISON TABLES ────────────────────────────────────────────────────────────────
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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to State Prison and Health Outcomes —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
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
CA_CF_analysis <- CA_CF_final[state_prison_tract == 0]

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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to State Prison and Health Outcomes Excluding Tracts that Contain State Prions —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_without_prison_tracts_", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}

# Define outcomes and radii
outcomes <- c("asthma_log")
outcome_labels <- c(
  asthma_log = "Asthma ED Visits (log)"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL + PRISON TABLES ────────────────────────────────────────────────────────────────

# Define outcomes and radii
outcomes <- c("asthma_log")
outcome_labels <- c(
  asthma_log = "Asthma ED Visits (log)"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to State Prisons and County Jails and Health Outcomes —", radius_labels[radius]),
    output    = paste0("4-Tables/table_", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

#  ----- Table Generating (air pollution + SES Covariates)------

# Define outcomes and radii
outcomes <- c("asthma_log")
outcome_labels <- c(
  asthma_log = "Asthma ED Visits (log)"
)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST + dieselpm + ozone_100 + pm2.5"

# Custom formatting function to avoid scientific notation
fmt_normal <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# ── JAIL TABLES ────────────────────────────────────────────────────────────────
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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to County Jail and Health Outcomes —", jail_radius_labels[radius]),
    output    = paste0("4-Tables/table_jail_SES&enviro", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_jail_SES&enviro_", radius, ".docx\n")
}

# ── PRISON TABLES ────────────────────────────────────────────────────────────────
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
    exponentiate = TRUE,
    fmt       = 2,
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
    title     = paste("Association Between Proximity to State Prison and Health Outcomes —", prison_radius_labels[radius]),
    output    = paste0("4-Tables/table_prison_SES&enviro", radius, ".docx"),
    notes     = "Note: 34 tracts that contain correctional facilities and with >50% quarter group population were excluded from the multivariable linear regression" 
  )
  cat("Saved: 4-Tables/table_prison_SES&enviro_", radius, ".docx\n")
}

# ----- Interaction: Urbanicity × Proximity -----
# Covariates WITHOUT urban_diy (will be included via interaction term)
covariates_int <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income +
  quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# ── JAIL × URBANICITY ──────────────────────────────────────────────────────────

jail_radii <- c("near_jail_half", "near_jail_one", "near_jail_two")
jail_radius_labels <- c(
  near_jail_half = "Within 0.5 Miles",
  near_jail_one  = "Within 1 Mile",
  near_jail_two  = "Within 2 Miles"
)

coef_map_jail_int <- c(
  "near_jail_half"                              = "Near Jail (0.5 mi)",
  "near_jail_one"                               = "Near Jail (1 mi)",
  "near_jail_two"                               = "Near Jail (2 mi)",
  "urban_diymetro_commuting"                    = "Metro Commuting (vs Metro Core)",
  "urban_diymicro"                              = "Micro (vs Metro Core)",
  "urban_diyrural"                              = "Rural (vs Metro Core)",
  "near_jail_half:urban_diymetro_commuting"     = "Near Jail (0.5 mi) × Metro Commuting",
  "near_jail_half:urban_diymicro"               = "Near Jail (0.5 mi) × Micro",
  "near_jail_half:urban_diyrural"               = "Near Jail (0.5 mi) × Rural",
  "near_jail_one:urban_diymetro_commuting"      = "Near Jail (1 mi) × Metro Commuting",
  "near_jail_one:urban_diymicro"                = "Near Jail (1 mi) × Micro",
  "near_jail_one:urban_diyrural"                = "Near Jail (1 mi) × Rural",
  "near_jail_two:urban_diymetro_commuting"      = "Near Jail (2 mi) × Metro Commuting",
  "near_jail_two:urban_diymicro"                = "Near Jail (2 mi) × Micro",
  "near_jail_two:urban_diyrural"                = "Near Jail (2 mi) × Rural",
  "ACCESS2_CrudePrev"                           = "No Health Insurance (%)",
  "pct_black"                                   = "% Black",
  "unemployment_rate"                           = "Unemployment Rate",
  "median_hh_income"                            = "Median HH Income (10k)",
  "quintileQ4"                                  = "Medium-high population density (vs High density)",
  "quintileQ3"                                  = "Medium population density (vs High density)",
  "quintileQ2"                                  = "Medium-low population density (vs High density)",
  "quintileQ1"                                  = "Low population density (vs High density)",
  "HPSA"                                        = "Primary Care HPSA Score",
  "cleanup_sites_log"                           = "Cleanup Sites (log transformed)",
  "incarceration_rate"                          = "Neighborhood State Prison Incarceration Rate (1k)",
  "NEAR_DIST"                                   = "Euclidean Distance from Tract Centroid to Nearest ED",
  "(Intercept)"                                 = "Intercept"
)

for (radius in jail_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(
      outcome, "~", radius, "* urban_diy", covariates_int
    ))
    lm(formula, data = CA_CF_final)
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    exponentiate = TRUE,
    fmt       = 2,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = coef_map_jail_int,
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste(
      "Interaction Between Proximity to County Jail and Urbanicity on Asthma ED Visits —",
      jail_radius_labels[radius]
    ),
    output    = paste0("4-Tables/table_jail_urbanicity_interaction_", radius, ".docx"),
    notes     = paste(
      "Reference categories: Metro Core (urbanicity), High density quintile (population density).",
      "Note: 34 tracts that contain correctional facilities and with >50% incarcerated population were excluded."
    )
  )
  cat("Saved: 4-Tables/table_jail_urbanicity_interaction_", radius, ".docx\n")
}


# ── PRISON × URBANICITY ────────────────────────────────────────────────────────

prison_radii <- c("near_prison_half", "near_prison_one", "near_prison_two")
prison_radius_labels <- c(
  near_prison_half = "Within 0.5 Miles",
  near_prison_one  = "Within 1 Mile",
  near_prison_two  = "Within 2 Miles"
)

coef_map_prison_int <- c(
  "near_prison_half"                              = "Near Prison (0.5 mi)",
  "near_prison_one"                               = "Near Prison (1 mi)",
  "near_prison_two"                               = "Near Prison (2 mi)",
  "urban_diymetro_commuting"                      = "Metro Commuting (vs Metro Core)",
  "urban_diymicro"                                = "Micro (vs Metro Core)",
  "urban_diyrural"                                = "Rural (vs Metro Core)",
  "near_prison_half:urban_diymetro_commuting"     = "Near Prison (0.5 mi) × Metro Commuting",
  "near_prison_half:urban_diymicro"               = "Near Prison (0.5 mi) × Micro",
  "near_prison_half:urban_diyrural"               = "Near Prison (0.5 mi) × Rural",
  "near_prison_one:urban_diymetro_commuting"      = "Near Prison (1 mi) × Metro Commuting",
  "near_prison_one:urban_diymicro"                = "Near Prison (1 mi) × Micro",
  "near_prison_one:urban_diyrural"                = "Near Prison (1 mi) × Rural",
  "near_prison_two:urban_diymetro_commuting"      = "Near Prison (2 mi) × Metro Commuting",
  "near_prison_two:urban_diymicro"                = "Near Prison (2 mi) × Micro",
  "near_prison_two:urban_diyrural"                = "Near Prison (2 mi) × Rural",
  "ACCESS2_CrudePrev"                             = "No Health Insurance (%)",
  "pct_black"                                     = "% Black",
  "unemployment_rate"                             = "Unemployment Rate",
  "median_hh_income"                              = "Median HH Income (10k)",
  "quintileQ4"                                    = "Medium-high population density (vs High density)",
  "quintileQ3"                                    = "Medium population density (vs High density)",
  "quintileQ2"                                    = "Medium-low population density (vs High density)",
  "quintileQ1"                                    = "Low population density (vs High density)",
  "HPSA"                                          = "Primary Care HPSA Score",
  "cleanup_sites_log"                             = "Cleanup Sites (log transformed)",
  "incarceration_rate"                            = "Neighborhood State Prison Incarceration Rate (1k)",
  "NEAR_DIST"                                     = "Euclidean Distance from Tract Centroid to Nearest ED",
  "(Intercept)"                                   = "Intercept"
)

for (radius in prison_radii) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(
      outcome, "~", radius, "* urban_diy", covariates_int
    ))
    lm(formula, data = CA_CF_final)
  })
  names(models) <- outcome_labels[outcomes]
  
  modelsummary(
    models,
    exponentiate = TRUE,
    fmt       = 2,
    stars     = TRUE,
    statistic = c("std.error", "p.value"),
    coef_map  = coef_map_prison_int,
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste(
      "Interaction Between Proximity to State Prison and Urbanicity on Asthma ED Visits —",
      prison_radius_labels[radius]
    ),
    output    = paste0("4-Tables/table_prison_urbanicity_interaction_", radius, ".docx"),
    notes     = paste(
      "Reference categories: Metro Core (urbanicity), High density quintile (population density).",
      "Note: 34 tracts that contain correctional facilities and with >50% incarcerated population were excluded."
    )
  )
  cat("Saved: 4-Tables/table_prison_urbanicity_interaction_", radius, ".docx\n")
}
