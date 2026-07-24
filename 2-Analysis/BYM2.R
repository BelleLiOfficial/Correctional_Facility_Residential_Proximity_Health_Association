# Run BYM2 model on log transformed asthma data
install.packages("INLA", repos = c(getOption("repos"), INLA = "https://inla.r-inla-download.org/R/stable"), dep = TRUE)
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

SD(CA_CF_final$asthma_log)

# ---- Create neighborhood matrix (it quantifies how close or connected geographic areas are)----
prox <- c("near_jail_half","near_jail_one","near_jail_two",
          "near_prison_half","near_prison_one","near_prison_two")
cov  <- c("ACCESS2_CrudePrev","pct_black","unemployment_rate","median_hh_income",
          "urban_diy","quintile","HPSA","cleanup_sites_log","incarceration_rate","NEAR_DIST")

# Full-resolution boundaries (cb = FALSE) to avoid small gaps between tracts that are actually adjacent
full_tracts <- tracts("CA", year = 2017, cb = FALSE)

# Join CA_CF_final and full geography 
sf_dat_full <- merge(full_tracts, CA_CF_final, by = "GEOID")
stopifnot(nrow(sf_dat_full) == nrow(CA_CF_final))

# Build the neighbor graph on the FUll tract set, before any missing-data filtering,
# so adjacency reflects true geography rather than your missingness pattern
nb_full <- poly2nb(sf_dat_full, queen = TRUE)

# Now apply the complete-case filter and remove imprisonment tracts
keep <- complete.cases(st_drop_geometry(sf_dat_full)[, c("asthma_ed_visit", prox, cov)]) &
  sf_dat_full$imprisonment_tract == 0
sf_dat <- sf_dat_full[keep, ]

# Subset the neighbor list to match the analytic sample, preserving true adjacency
nb <- subset(nb_full, keep)

# Adjacency graph for INLA
nb2INLA("map.adj", nb)
g <- inla.read.graph(filename = "map.adj")

# Assigns a unique integer ID to every row in sf_dat
setDT(sf_dat)
sf_dat[, idarea := .I]

# ---- BYM2 Main Analysis ----
# Test whether residual SD differs meaningfully across the six proximity models 
resid_sd_table <- rbindlist(lapply(prox, function(px) {
  fit <- lm(as.formula(paste("asthma_log ~", paste(c(px, cov), collapse = " + "))),
            data = as.data.frame(sf_dat))
  list(proximity_var = px, resid_sd = sd(residuals(fit)))
}))

print(resid_sd_table, digits = 6) 
# They are very similar

# Fit a plain OLS to get residual SD 
ols_formula <- as.formula(
  paste("asthma_log ~", paste(c("near_jail_half", cov), collapse = " + "))
)
ols_fit <- lm(ols_formula, data = as.data.frame(sf_dat))
resid_sd <- sd(residuals(ols_fit))

# Define the prior 
prior <- list(
  prec = list(prior = "pc.prec", param = c(resid_sd / 0.31, 0.01))
)

# Run BYM2 models that loop through all proximity and CF types
results <- list()

for (px in prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov), collapse = " + "),
          "+ f(idarea, model = 'bym2', graph = g, hyper = prior)")
  )
  
  results[[px]] <- inla(
    formula,
    data   = as.data.frame(sf_dat),
    family = "gaussian"
  )
}

# Check the bayesian model result for one facility type and one buffer distance
summary(results[["near_jail_half"]])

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

write.csv(coef_table, "4-Tables/BYM2_main_coef_table.csv", row.names = FALSE)

# Create a forest plot to visualize the coef_table
ggplot(coef_table, aes(x = exp_mean, y = exposure)) +
  geom_point() +
  geom_errorbar(aes(xmin = exp_lower, xmax = exp_upper), width = 0.2, orientation = "y") +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(x = "Rate ratio (95% CI)", y = NULL) +
  theme_minimal()


# ---- Extract hyperparameter posteriors for each BYM2 model ----

hyper_table <- rbindlist(lapply(prox, function(px) {
  mod <- results[[px]]
  
  # Transform precision posterior to SD, then summarize
  sd_stats  <- inla.zmarginal(inla.tmarginal(function(x) 1/sqrt(x),
                                             mod$marginals.hyperpar[["Precision for idarea"]]), silent = TRUE)
  
  # Summarize phi posterior directly (no transformation needed)
  phi_stats <- inla.zmarginal(mod$marginals.hyperpar[["Phi for idarea"]], silent = TRUE)
  
  list(
    proximity_var = px,
    sd_mean    = sd_stats$mean,   sd_lower95 = sd_stats$quant0.025,   sd_upper95 = sd_stats$quant0.975,
    phi_mean   = phi_stats$mean,  phi_lower95 = phi_stats$quant0.025, phi_upper95 = phi_stats$quant0.975
  )
}))

print(hyper_table)

# ---- Plot & save BYM2 posterior mean spatial random effect for all 6 proximity models ----
for (px in prox) {
  
  # Extract combined spatial random effect (first n rows) and attach to spatial data
  n <- nrow(sf_dat)
  sf_dat[, re_mean := results[[px]]$summary.random$idarea[1:n, "mean"]]
  
  # Plot
  p <- ggplot(st_as_sf(sf_dat)) +
    geom_sf(aes(fill = re_mean), color = NA) +
    scale_fill_gradientn(
      colors = c("#2166ac", "white", "#d73027"),
      values = scales::rescale(c(-2, 0, 2)),
      oob    = scales::squish,  # clamps outliers to endpoint colors instead of grey
      limits = c(-2, 2),
      name   = "Posterior mean"
    )
    labs(title = paste("Spatial Random Effect:", px)) +
    theme_void
  
  ggsave(paste0("3-Figures/bym2_spatial_random_effect_", px, ".png"), p, width = 10, height = 10, dpi = 600)
}

# ---- Sensitivity Analysis 1: exclude tracts that has facilities of interest ----

# Create a sf_dat_no_county_jail and a sf_dat_no_state_prison
sf_dat_no_county_jail <- sf_dat[county_jail_tract == 0]
sf_dat_no_state_prison <- sf_dat[state_prison_tract == 0]

# Run BYM2 models that loop through all proximity for proximity to county jails 
# without tracts that contain a county jail
jail_prox <- c("near_jail_half","near_jail_one","near_jail_two")

results <- list()

for (px in jail_prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov), collapse = " + "),
          "+ f(idarea, model = 'bym2', graph = g, hyper = prior)")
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

# Run BYM2 models that loop through all proximity for proximity to state prison
# without tracts that contain a state prison
prison_prox <- c("near_prison_half","near_prison_one","near_prison_two")

results <- list()

for (px in prison_prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov), collapse = " + "),
          "+ f(idarea, model = 'bym2', graph = g, hyper = prior)")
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

# Run BYM2 models that loop through all buffer distances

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
          "+ f(idarea, model = 'bym2', graph = g, hyper = prior)")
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

# ---- Sensitivity Analysis 3: add air pollution indicators (ozone, PM2.5, and diesel PM) as covariates  ----
# Test whether residual SD differs meaningfully across the six proximity models 
cov_air  <- c("ACCESS2_CrudePrev","pct_black","unemployment_rate","median_hh_income",
          "urban_diy","quintile","HPSA","cleanup_sites_log","incarceration_rate",
          "NEAR_DIST","ozone_100","pm2.5","dieselpm")

resid_sd_table <- rbindlist(lapply(prox, function(px) {
  fit <- lm(as.formula(paste("asthma_log ~", paste(c(px, cov_air), collapse = " + "))),
            data = as.data.frame(sf_dat))
  list(proximity_var = px, resid_sd = sd(residuals(fit)))
}))

print(resid_sd_table, digits = 6) 
# They are very similar

# Fit a plain OLS to get residual SD 
ols_formula <- as.formula(
  paste("asthma_log ~", paste(c("near_jail_half", cov_air), collapse = " + "))
)
ols_fit <- lm(ols_formula, data = as.data.frame(sf_dat))
resid_sd <- sd(residuals(ols_fit))

# Define the prior 
prior <- list(
  prec = list(prior = "pc.prec", param = c(resid_sd / 0.31, 0.01))
)

# Run BYM2 models that loop through all proximity and CF types
results <- list()

for (px in prox) {
  formula <- as.formula(
    paste("asthma_log ~", paste(c(px, cov_air), collapse = " + "),
          "+ f(idarea, model = 'bym2', graph = g, hyper = prior)")
  )
  
  results[[px]] <- inla(
    formula,
    data   = as.data.frame(sf_dat),
    family = "gaussian"
  )
}

# Check the bayesian model result for one facility type and one buffer distance
summary(results[["near_jail_half"]])

# For each proximity variable, extract its row from the fixed effects summary
# and reshape into a single flat data frame for easy comparison across models.
coef_table_air <- do.call(rbind,        # stack the 6 per-model data frames into one table
                      lapply(prox, function(px) {       # loop over each proximity variable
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

print(coef_table_air)

# Exponentiate the means, upper bound, and lower bound because the outcome is log transformed
coef_table_air$exp_mean  <- exp(coef_table_air$mean)
coef_table_air$exp_lower <- exp(coef_table_air$lower95)
coef_table_air$exp_upper <- exp(coef_table_air$upper95)
