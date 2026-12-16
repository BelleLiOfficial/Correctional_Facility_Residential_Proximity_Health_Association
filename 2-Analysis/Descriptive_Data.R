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

# Create traffic volume using 1k vehicle as unit 
CA_CF_final[, traffic_k := traffic/1000]

# Covariate column names for descriptive table
vars <- c(
  "ACCESS2_CrudePrev", "pct_black", "pct_unemployment", "median_hh_income",
  "POP_DENSITY", "HPSA", "cleanup_sites", "incarceration_rate",
  "NEAR_DIST", "pct_old_house", "pm2.5", "dieselpm", "ozone_100", "traffic_k"
)

# Keep only the complete rows
cols <- c("asthma_ed_visit", vars)
keep <- complete.cases(CA_CF_final[, cols, with = FALSE])
CA_CF_final <- CA_CF_final[keep,]

#  ---- Descriptive data ----

# ── VARIABLE DEFINITIONS ──────────────────────────────────────────────────────

# Display labels for each covariate
labels <- c(
  ACCESS2_CrudePrev  = "% of Adults Without Health Insurance",
  pct_black          = "% Black Residents",
  pct_unemployment   = "% Unemployed",
  median_hh_income   = "Median Household Income (per $10k)",
  POP_DENSITY        = "Population Density",
  HPSA               = "Primary Care HPSA Score",
  cleanup_sites      = "Cleanup Site Score",
  incarceration_rate = "State Prison Incarceration Rate (per 1k)",
  NEAR_DIST          = "Distance to Nearest ED (straight-line)",
  pct_old_house      = "Percentage of housing unit built before 1960",
  ozone_100          = "Ozone (per 0.01 unit)",
  pm2.5              = "PM2.5",
  dieselpm           = "Diesel PM",
  traffic_k          = "Traffic density (per 1k)",
  asthma_ed_visit    = "Asthma ED Visit Rate (per 10k, age-adjusted)"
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

# Compute median and IQR for all vars in a given subset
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
result_descriptive <- rbindlist(c(
  list(summarise_vars(CA_CF_final, "Total")),
  lapply(buffers, function(b) summarise_vars(CA_CF_final[get(b) == 1], buffer_labels[b]))
))

setcolorder(result_descriptive, c("Group", "Variable", "Median", "IQR"))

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

result_proximity <- rbindlist(c(
  list(summary_tract(CA_CF_final, "Total")),
  lapply(buffers, function(b) summary_tract(CA_CF_final[get(b) == 1], buffer_labels[b]))
))

save_as_docx(
  "Descriptive Statistics" = autofit(flextable(result_descriptive)),
  "Proximity Summary" = autofit(flextable(result_proximity)),
  path = "4-Tables/descriptive_summary.docx"
)

# ---- Median (IQR) and p-values: Within vs. Outside 2 miles ----

test_vars <- c(vars, "asthma_ed_visit")

# Median (IQR) formatting
median_iqr <- function(x) {
  q <- quantile(x, c(0.25, 0.5, 0.75), na.rm = TRUE)
  sprintf("%.1f (%.1f, %.1f)", q[2], q[1], q[3])
}

# Compare within vs. outside 2 miles
compare_groups <- function(buffer) {
  rbindlist(lapply(test_vars, function(v) {
    x <- CA_CF_final[[v]]
    g <- CA_CF_final[[buffer]]
    
    data.table(
      Variable = unname(labels[v]),
      Within = median_iqr(x[g == 1]),
      Outside = median_iqr(x[g == 0]),
      P = wilcox.test(x ~ g, exact = FALSE)$p.value
    )
  }))
}

jail <- compare_groups("near_jail_two")
prison <- compare_groups("near_prison_two")

# Combine jail and prison results
p_table <- data.table(
  Variable = jail$Variable,
  `Jail Within` = jail$Within,
  `Jail Outside` = jail$Outside,
  `Jail p-value` = jail$P,
  `Prison Within` = prison$Within,
  `Prison Outside` = prison$Outside,
  `Prison p-value` = prison$P
)

# Urbanicity: chi-square test
urban_p <- function(buffer) {
  chisq.test(table(CA_CF_final$urban_diy,
                   CA_CF_final[[buffer]]))$p.value
}

p_table <- rbind(
  p_table,
  data.table(
    Variable = "Urbanicity",
    `Jail Within` = "—",
    `Jail Outside` = "—",
    `Jail p-value` = urban_p("near_jail_two"),
    `Prison Within` = "—",
    `Prison Outside` = "—",
    `Prison p-value` = urban_p("near_prison_two")
  )
)

# Format p-values
p_cols <- c("Jail p-value", "Prison p-value")
p_table[, (p_cols) := lapply(.SD, function(p)
  ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))),
  .SDcols = p_cols]

# Export to Word
ft <- flextable(p_table) |>
  theme_booktabs() |>
  fontsize(size = 9, part = "all") |>
  autofit()

save_as_docx(
  "Within vs. Outside 2 Miles: Median (IQR) and P-values" = ft,
  path = "4-Tables/proximity_median_pvalues.docx"
)

# HPSA: mean (SD) and proportion with nonzero score
hpsa_summary <- function(buffer) {
  CA_CF_final[, .(
    N = .N,
    Mean = mean(HPSA),
    SD = sd(HPSA),
    Nonzero_n = sum(HPSA > 0),
    Nonzero_pct = 100 * mean(HPSA > 0)
  ), by = buffer]
}

hpsa_summary("near_jail_two")
hpsa_summary("near_prison_two")

# Urbanicity: n (%) within each proximity group
urban_summary <- function(buffer) {
  CA_CF_final[, .N, by = c(buffer, "urban_diy")][
    , Percent := 100 * N / sum(N), by = buffer][]
}

urban_summary("near_jail_two")
urban_summary("near_prison_two")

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

