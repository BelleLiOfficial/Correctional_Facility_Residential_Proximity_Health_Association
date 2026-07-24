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

# Remove the imprisonment tracts from the table
CA_CF_final <- CA_CF_final[imprisonment_tract == 0]

# Covariate column names for descriptive table
vars <- c(
  "ACCESS2_CrudePrev", "pct_black", "unemployment_rate", "median_hh_income",
  "POP_DENSITY", "HPSA", "cleanup_sites_log", "incarceration_rate",
  "NEAR_DIST", "ozone_100", "pm2.5", "dieselpm", "asthma_log"
)

# Keep only the complete rows
cols <- c("asthma_ed_visit", vars)
keep <- complete.cases(CA_CF_final[, cols, with = FALSE])
CA_CF_final <- CA_CF_final[keep,]

#  ---- Descriptive data ----

# ── VARIABLE DEFINITIONS ──────────────────────────────────────────────────────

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
# HPSA median = 0 in most buffers (zero-inflated); report mean score and 95% CI

hpsa_pct <- rbindlist(lapply(buffers, function(b) {
  x <- CA_CF_final[get(b) == 1, HPSA]
  ci <- t.test(x)$conf.int
  data.table(buffer = buffer_labels[b], mean_HPSA = mean(x), CI_low = ci[1], CI_high = ci[2])
}))

mean_HPSA = mean(CA_CF_final[, HPSA])
ci <- t.test(CA_CF_final[, HPSA])$conf.int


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

# Formula string (for use in model formulas)
covariates <- "+ ACCESS2_CrudePrev + pct_black + unemployment_rate + median_hh_income + urban_diy +
quintile + HPSA + cleanup_sites_log + incarceration_rate + NEAR_DIST"

# Vector of covariate names (for subsetting/complete.cases)
covariate_vars <- c(
  "ACCESS2_CrudePrev", "pct_black", "unemployment_rate", "median_hh_income",
  "urban_diy", "quintile", "HPSA", "cleanup_sites_log", "incarceration_rate", "NEAR_DIST"
)

# Get rows with no NA
cols <- c("asthma_ed_visit", covariate_vars)
CA_CF_complete <- CA_CF_final[complete.cases(CA_CF_final[, cols, with = FALSE]), ]

library(flextable)

# ── JAIL TABLES ────────────────────────────────────────────────────────────
jail_radii_labels <- c(
  near_jail_half = "Within 0.5 Miles",
  near_jail_one  = "Within 1 Mile",
  near_jail_two  = "Within 2 Mile"
)

for (radius in names(jail_radii_labels)) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_complete)
  })
  names(models) <- outcome_labels[outcomes]
  
  ft <- modelsummary(
    models,
    exponentiate = TRUE,
    fmt       = 3,
    stars     = TRUE,
    statistic = c("conf.int", "p.value"),
    conf_level = 0.95,
    coef_map  = c(
      "near_jail_half"     = "Near Jail (0.5 mi)",
      "near_jail_one"      = "Near Jail (1 mi)",
      "near_jail_two"      = "Near Jail (2 mi)",
      "ACCESS2_CrudePrev"  = "No Health Insurance (%)",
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
      "HPSA"                = "Primary Care HPSA Score",
      "ozone_100"           = "Ozone (per 0.01 unit)",
      "pm2.5"               = "PM2.5",
      "dieselpm"            = "Deisel PM",
      "cleanup_sites_log"   = "Cleanup Sites (log transformed)",
      "incarceration_rate"  = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"           = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"         = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to County Jail and Health Outcomes —", jail_radii_labels[[radius]]),
    output    = "flextable"
  )
  
  save_as_docx(ft, path = paste0("4-Tables/table_jail_", radius, ".docx"))
  cat("Saved: 4-Tables/table_jail_", radius, ".docx\n")
}

# ── PRISON TABLES ──────────────────────────────────────────────────────────
prison_radius_labels <- c(
  near_prison_half = "Within 0.5 Miles",
  near_prison_one  = "Within 1 Mile",
  near_prison_two  = "Within 2 Mile"
)

for (radius in names(prison_radius_labels)) {
  models <- lapply(outcomes, function(outcome) {
    formula <- as.formula(paste(outcome, "~", radius, covariates))
    lm(formula, data = CA_CF_complete)
  })
  names(models) <- outcome_labels[outcomes]
  
  ft <- modelsummary(
    models,
    exponentiate = TRUE,
    fmt       = 3,
    stars     = TRUE,
    statistic = c("conf.int", "p.value"),
    conf_level = 0.95,
    coef_map  = c(
      "near_prison_half"   = "Near Prison (0.5 mi)",
      "near_prison_one"    = "Near Prison (1 mi)",
      "near_prison_two"    = "Near Prison (2 mi)",
      "ACCESS2_CrudePrev"  = "No Health Insurance (%)",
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
      "HPSA"                = "Primary Care HPSA Score",
      "ozone_100"           = "Ozone (per 0.01 unit)",
      "pm2.5"               = "PM2.5",
      "dieselpm"            = "Deisel PM",
      "cleanup_sites_log"   = "Cleanup Sites (log transformed)",
      "incarceration_rate"  = "Neighborhood State Prison Incarceration Rate (1k)",
      "NEAR_DIST"           = "Euclidean Distance from the Centriod of Tract to the Nearest Emergency Department",
      "(Intercept)"         = "Intercept"
    ),
    gof_map   = c("nobs", "r.squared", "adj.r.squared"),
    title     = paste("Association Between Proximity to State Prison and Health Outcomes —", prison_radius_labels[[radius]]),
    output    = "flextable"
  )
  
  save_as_docx(ft, path = paste0("4-Tables/table_prison_", radius, ".docx"))
  cat("Saved: 4-Tables/table_prison_", radius, ".docx\n")
}