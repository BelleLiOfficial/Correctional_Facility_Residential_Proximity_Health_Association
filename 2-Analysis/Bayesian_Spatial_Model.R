# Run besag model on log transformed asthma data
# install.packages("INLA", repos = c(getOption("repos"), INLA = "https://inla.r-inla-download.org/R/stable"), dep = TRUE)
library(INLA)
library(readr)
library(data.table)
library(flextable)
library(modelsummary)
library(ggplot2)
library(tigris)
library(spdep)

# ----Data cleaning----
CA_CF_final <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_CF_MLR_ready.csv"))

# Set Q5 as reference level 
CA_CF_final[, quintile := factor(quintile, levels = c("Q5", "Q4", "Q3", "Q2", "Q1"))]

# Set metro_core as reference level 
CA_CF_final$urban_diy <- factor(CA_CF_final$urban_diy, 
                                levels = c("metro_core", "metro_commuting", "micro", "rural"))


# Log transform Cleanup Sites score and Asthma ED visit score
CA_CF_final[, cleanup_sites_log := log10(cleanup_sites+ 1)]
CA_CF_final[, asthma_log := log(asthma_ed_visit+ 1)]

# Create a smaller range traffic density variable
CA_CF_final[, traffic_k := traffic / 1000]


# ---- Create neighborhood matrix (it quantifies how close or connected geographic areas are)----
prox <- c("near_jail_half","near_jail_one","near_jail_two",
          "near_prison_half","near_prison_one","near_prison_two")
cov <- c("ACCESS2_CrudePrev", "pct_black", "pct_unemployment",
         "median_hh_income", "urban_diy", "quintile", "HPSA",
         "cleanup_sites_log", "incarceration_rate", "NEAR_DIST",
         "pct_old_house")
cov_air <- c("ACCESS2_CrudePrev", "pct_black", "pct_unemployment",
         "median_hh_income", "urban_diy", "quintile", "HPSA",
         "cleanup_sites_log", "incarceration_rate", "NEAR_DIST",
         "pct_old_house", "pm2.5", "dieselpm", "ozone_100", "traffic_k")

# Full-resolution boundaries (cb = FALSE) to avoid small gaps between tracts that are actually adjacent
full_tracts <- tracts("CA", year = 2017, cb = FALSE)

# Join CA_CF_final and full geography 
sf_dat_full <- merge(full_tracts, CA_CF_final, by = "GEOID")
stopifnot(nrow(sf_dat_full) == nrow(CA_CF_final))

# Build the neighbor graph on the FUll tract set, before any missing-data filtering,
# so adjacency reflects true geography rather than missingness pattern
nb_full <- poly2nb(sf_dat_full, queen = TRUE)

# Now apply the complete-case filter 
keep <- complete.cases(st_drop_geometry(sf_dat_full)[, c("asthma_ed_visit", prox, cov_air)])
sf_dat <- sf_dat_full[keep, ]

# Subset the neighbor list to match the analytic sample, preserving true adjacency
nb <- subset(nb_full, keep)

# Adjacency graph for INLA
nb2INLA("map.adj", nb)
g <- inla.read.graph(filename = "map.adj")

# Assigns a unique integer ID to every row in sf_dat
setDT(sf_dat)
sf_dat[, idarea := .I]

# ---- Besag Main Analysis ----
# Test whether residual SD differs meaningfully across the six proximity models 
resid_sd_table <- rbindlist(lapply(prox, function(px) {
  fit <- lm(as.formula(paste("asthma_log ~", paste(c(px, cov), collapse = " + "))),
            data = as.data.frame(sf_dat))
  list(proximity_var = px, resid_sd = sd(residuals(fit)))
}))

print(resid_sd_table, digits = 6) # They are very similar

# Fit a plain OLS to get residual SD 
ols_formula <- as.formula(
  paste("asthma_log ~", paste(c("near_jail_half", cov_air), collapse = " + "))
)
ols_fit <- lm(ols_formula, data = as.data.frame(sf_dat))
resid_sd <- sd(residuals(ols_fit))

# Define the prior 
prior <- list(
  prec = list(prior = "pc.prec", param = c(resid_sd, 0.01))
)

# Run besag models that loop through all proximity and CF types
results <- list()

for (px in prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov_air), collapse = " + "),
          "+ f(idarea, model = 'besag', graph = g, hyper = prior, scale.model = TRUE)")
  )
  
  results[[px]] <- inla(
    formula,
    data   = as.data.frame(sf_dat),
    family = "gaussian"
  )
}

# For each proximity variable's model, extract ALL fixed-effect rows (not just the exposure row)
# and reshape into a single flat data frame for easy comparison across models.
coef_table <- do.call(rbind,        # stack the 6 per-model data frames into one table
                      lapply(prox, function(px) {       # loop over each proximity variable
                        fe <- results[[px]]$summary.fixed  # pull fixed effects table from that model
                        data.frame(
                          model     = px,                    # which model this came from
                          term      = rownames(fe),          # covariate name (was previously dropped)
                          mean      = fe[, "mean"],           # posterior mean (point estimate)
                          sd        = fe[, "sd"],             # posterior standard deviation
                          lower95   = fe[, "0.025quant"],     # lower bound of 95% credible interval
                          upper95   = fe[, "0.975quant"]      # upper bound of 95% credible interval
                        )
                      })
)
print(coef_table)

# Exponentiate the means, upper bound, and lower bound because the outcome is log transformed
coef_table$exp_mean  <- exp(coef_table$mean)
coef_table$exp_lower <- exp(coef_table$lower95)
coef_table$exp_upper <- exp(coef_table$upper95)

# Only keep three decimal places
coef_table$mean      <- round(coef_table$mean, 3)
coef_table$sd        <- round(coef_table$sd, 3)
coef_table$lower95   <- round(coef_table$lower95, 3)
coef_table$upper95   <- round(coef_table$upper95, 3)
coef_table$exp_mean  <- round(coef_table$exp_mean, 3)
coef_table$exp_lower <- round(coef_table$exp_lower, 3)
coef_table$exp_upper <- round(coef_table$exp_upper, 3)

write.csv(coef_table, "4-Tables/besag_air_main_coef_table.csv", row.names = FALSE)

# Create a forest plot to visualize the coef_table
# Keep only the exposure coefficient from each model
exposure_table <- coef_table[coef_table$term == coef_table$model, ]

# Make labels more readable
exposure_table$exposure <- factor(
  exposure_table$model,
  levels = c(
    "near_jail_half",
    "near_jail_one",
    "near_jail_two",
    "near_prison_half",
    "near_prison_one",
    "near_prison_two"
  ),
  labels = c(
    "Jail: 0.5 mile",
    "Jail: 1 mile",
    "Jail: 2 miles",
    "Prison: 0.5 mile",
    "Prison: 1 mile",
    "Prison: 2 miles"
  )
)

num_cols <- sapply(exposure_table, is.numeric)

exposure_table[num_cols] <- lapply(
  exposure_table[num_cols], round, digits = 3
)

ggplot(exposure_table, aes(x = exp_mean, y = exposure)) +
  geom_point() +
  geom_errorbar(
    aes(xmin = exp_lower, xmax = exp_upper),
    width = 0.2,
    orientation = "y"
  ) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(
    x = "Exponentiated coefficient (95% credible interval)",
    y = NULL
  ) +
  theme_minimal()

# ---- Sensitivity Analysis 1: exclude tracts that has facilities of interest ----

# Create a sf_dat_no_county_jail and a sf_dat_no_state_prison
sf_dat_no_county_jail <- sf_dat[county_jail_tract == 0]
sf_dat_no_state_prison <- sf_dat[state_prison_tract == 0]

# Run besag models that loop through all proximity for proximity to county jails 
# without tracts that contain a county jail
jail_prox <- c("near_jail_half","near_jail_one","near_jail_two")

results <- list()

for (px in jail_prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov), collapse = " + "),
          "+ f(idarea, model = 'besag', graph = g, hyper = prior, scale.model = TRUE)")
  )
  
  results[[px]] <- inla(
    formula,
    data   = as.data.frame(sf_dat_no_county_jail),
    family = "gaussian"
  )
}


# For each proximity variable, extract its row from the fixed effects summary
# and reshape into a single flat data frame for easy comparison across models.
coef_table_exclude_jail_tract <- do.call(rbind,        # stack the 6 per-model data frames into one table
                      lapply(jail_prox, function(px) {       # loop over each proximity variable
                        fe <- results[[px]]$summary.fixed  # pull fixed effects table from that model
                        data.frame(
                          exposure  = px,                    # proximity variable
                          mean      = fe[px, "mean"],        # posterior mean (point estimate)
                          sd        = fe[px, "sd"],          # posterior standard deviation
                          lower95   = fe[px, "0.025quant"],  # lower bound of 95% credible interval
                          upper95   = fe[px, "0.975quant"]   # upper bound of 95% credible interval
                        )
                      })
)

print(coef_table_exclude_jail_tract)

# Exponentiate the means, upper bound, and lower bound because the outcome is log transformed
coef_table_exclude_jail_tract$exp_mean  <- exp(coef_table_exclude_jail_tract$mean)
coef_table_exclude_jail_tract$exp_lower <- exp(coef_table_exclude_jail_tract$lower95)
coef_table_exclude_jail_tract$exp_upper <- exp(coef_table_exclude_jail_tract$upper95)

num_cols <- sapply(coef_table_exclude_jail_tract, is.numeric)

coef_table_exclude_jail_tract[num_cols] <- lapply(
  coef_table_exclude_jail_tract[num_cols], round, digits = 3
)

# Run besag models that loop through all proximity for proximity to state prison
# without tracts that contain a state prison
prison_prox <- c("near_prison_half","near_prison_one","near_prison_two")

results <- list()

for (px in prison_prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov), collapse = " + "),
          "+ f(idarea, model = 'besag', graph = g, hyper = prior, scale.model = TRUE)")
  )
  
  results[[px]] <- inla(
    formula,
    data   = as.data.frame(sf_dat_no_state_prison),
    family = "gaussian"
  )
}


# For each proximity variable, extract its row from the fixed effects summary
# and reshape into a single flat data frame for easy comparison across models.
coef_table_exclude_prison_tract <- do.call(rbind,        # stack the 6 per-model data frames into one table
                              lapply(prison_prox, function(px) {       # loop over each proximity variable
                                fe <- results[[px]]$summary.fixed  # pull fixed effects table from that model
                                data.frame(
                                  exposure  = px,                    # proximity variable
                                  mean      = fe[px, "mean"],        # posterior mean (point estimate)
                                  sd        = fe[px, "sd"],          # posterior standard deviation
                                  lower95   = fe[px, "0.025quant"],  # lower bound of 95% credible interval
                                  upper95   = fe[px, "0.975quant"]   # upper bound of 95% credible interval
                                )
                              })
)

print(coef_table_exclude_prison_tract)

# Exponentiate the means, upper bound, and lower bound because the outcome is log transformed
coef_table_exclude_prison_tract$exp_mean  <- exp(coef_table_exclude_prison_tract$mean)
coef_table_exclude_prison_tract$exp_lower <- exp(coef_table_exclude_prison_tract$lower95)
coef_table_exclude_prison_tract$exp_upper <- exp(coef_table_exclude_prison_tract$upper95)

num_cols <- sapply(coef_table_exclude_prison_tract, is.numeric)

coef_table_exclude_prison_tract[num_cols] <- lapply(
  coef_table_exclude_prison_tract[num_cols], round, digits = 3
)

# ---- Sensitivity Analysis 2: include both county jail and state prison proximity indicators simultaneously ----
# Fit a plain OLS to get residual SD 
ols_formula <- as.formula(
  paste("asthma_log ~", paste(c("near_jail_half", "near_prison_half", cov), collapse = " + "))
)
ols_fit <- lm(ols_formula, data = as.data.frame(sf_dat))
resid_sd <- sd(residuals(ols_fit))

# Define the prior 
prior <- list(
  prec = list(prior = "pc.prec", param = c(resid_sd / 0.31, 0.01))
)

# Run besag models that loop through all buffer distances

prox_list <- list(
  half = c("near_jail_half", "near_prison_half"),
  one  = c("near_jail_one", "near_prison_one"),
  two  = c("near_jail_two", "near_prison_two")
)

results <- list()

for (dist_name in names(prox_list)) {
  vars <- prox_list[[dist_name]]
  
  formula <- as.formula(
    paste("asthma_log ~", paste(c(vars, cov), collapse = " + "),
          "+ f(idarea, model = 'besag', graph = g, hyper = prior, scale.model = TRUE)")
  )
  
  results[[dist_name]] <- inla(
    formula,
    data   = as.data.frame(sf_dat),
    family = "gaussian"
  )
}

coef_table_sens_2 <- do.call(rbind,
                             lapply(names(prox_list), function(dist_name) {  # loop over each distance name
                               vars <- prox_list[[dist_name]]                # jail/prison var pair for this distance
                               fe   <- results[[dist_name]]$summary.fixed    # pull fixed effects table from that model
                               data.frame(
                                 distance  = dist_name,                # which buffer (half/one/two)
                                 exposure  = vars,                      # proximity variable (jail, prison)
                                 mean      = fe[vars, "mean"],          # posterior mean (point estimate)
                                 sd        = fe[vars, "sd"],            # posterior standard deviation
                                 lower95   = fe[vars, "0.025quant"],    # lower bound of 95% credible interval
                                 upper95   = fe[vars, "0.975quant"]     # upper bound of 95% credible interval
                               )
                             })
)
print(coef_table_sens_2)

# Exponentiate the means, upper bound, and lower bound because the outcome is log transformed
coef_table_sens_2$exp_mean  <- exp(coef_table_sens_2$mean)
coef_table_sens_2$exp_lower <- exp(coef_table_sens_2$lower95)
coef_table_sens_2$exp_upper <- exp(coef_table_sens_2$upper95)

num_cols <- sapply(coef_table_sens_2, is.numeric)

coef_table_sens_2[num_cols] <- lapply(
  coef_table_sens_2[num_cols], round, digits = 3
)
# ---- Supplementary analysis: Tracts containing correctional facilities ----

# Define exposure variables
exposures <- c("county_jail_tract", "state_prison_tract")

# Run separate Bayesian spatial Besag models
results_facility_tract <- list()

for (px in exposures) {
  
  formula <- as.formula(
    paste(
      "asthma_log ~",
      paste(c(px, cov), collapse = " + "),
      "+ f(idarea, model = 'besag', graph = g, hyper = prior, scale.model = TRUE)"
    )
  )
  
  results_facility_tract[[px]] <- inla(
    formula,
    data = as.data.frame(sf::st_drop_geometry(sf_dat)),
    family = "gaussian"
  )
}

# Extract exposure coefficients
coef_table_facility_tract <- do.call(
  rbind,
  lapply(exposures, function(px) {
    
    fe <- results_facility_tract[[px]]$summary.fixed
    
    data.frame(
      exposure = px,
      mean = fe[px, "mean"],
      sd = fe[px, "sd"],
      lower95 = fe[px, "0.025quant"],
      upper95 = fe[px, "0.975quant"]
    )
  })
)

# Exponentiate coefficients and 95% credible intervals
coef_table_facility_tract$exp_mean <- exp(coef_table_facility_tract$mean)
coef_table_facility_tract$exp_lower <- exp(coef_table_facility_tract$lower95)
coef_table_facility_tract$exp_upper <- exp(coef_table_facility_tract$upper95)

num_cols <- sapply(coef_table_facility_tract, is.numeric)

coef_table_facility_tract[num_cols] <- lapply(
  coef_table_facility_tract[num_cols], round, digits = 3
)

print(coef_table_facility_tract)

#------ Investigation on the excluded tracts---------

# 1. Identify tracts excluded due to missing data
required_vars <- c("asthma_ed_visit", prox, cov)

keep <- complete.cases(
  st_drop_geometry(sf_dat_full)[, required_vars]
)

excluded <- as.data.table(
  st_drop_geometry(sf_dat_full[!keep, ])
)

# 2. Identify missing variables for each excluded tract
excluded[, missing_vars := apply(
  is.na(.SD), 1,
  function(x) paste(required_vars[x], collapse = ", ")
), .SDcols = required_vars]

# 3. List excluded tracts and their populations
excluded_summary <- excluded[
  , .(GEOID, total_pop, missing_vars)
][order(-total_pop)]
