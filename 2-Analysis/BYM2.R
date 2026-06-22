# Run BYM2 model on log transformed asthma data
install.packages("fmesher")
library(INLA)
library(readr)
library(data.table)
library(flextable)
library(modelsummary)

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

summary(CA_CF_final$asthma_log)
hist(CA_CF_final$asthma_log)


# ----Set up hyperprior (optional)----
sigma_ceiling <- sd(CA_CF_final$asthma_log, na.rm = TRUE)

prior <- list(
  # precision prior, total standard deviation of the combined spatial-plus-noise effect
  prec = list(prior = "pc.prec", param = c(sigma_ceiling / 0.31, 0.01)), # 0.31 is a calibration constant from Simpson et al.'s scaling work when using α = 0.01
  # mixing parameter prior, measures the proportion of the marginal variance explained by the spatially structured effect
  phi  = list(prior = "pc", param = c(0.5, 0.5))
)

# ---- Create neighborhood matrix (it quantifies how close or connected geographic areas are)----
library(tigris)
library(spdep)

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

# Now apply the complete-case filter
keep <- complete.cases(st_drop_geometry(sf_dat_full)[, c("asthma_ed_visit", prox, cov)])
sf_dat <- sf_dat_full[keep, ]

# Subset the neighbor list to match the analytic sample, preserving true adjacency
nb <- subset(nb_full, keep)

# Adjacency graph for INLA
nb2INLA("map.adj", nb)
g <- inla.read.graph(filename = "map.adj")

# Assigns a unique integer ID to every row in sf_dat
setDT(sf_dat)
sf_dat[, idarea := .I]

# Loop through each near_X_X. Build the formula. BYM2 is a reparameterization of the traditional Besag, York, and Mollié (BYM) spatial model, 
# which improves computational efficiency and interpretability. Fit a statistical model using INLA 
# (Integrated Nested Laplace Approximation) and store the fitted model in model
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

# For each proximity variable, extract its row from the fixed effects summary
# and reshape into a single flat data frame for easy comparison across models.
coef_table <- do.call(rbind,        # stack the 6 per-model data frames into one table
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

print(coef_table)

# Exponentiate the means, upper bound, and lower bound because the outcome is log transformed
coef_table$exp_mean  <- exp(coef_table$mean)
coef_table$exp_lower <- exp(coef_table$lower95)
coef_table$exp_upper <- exp(coef_table$upper95)

# Create a forest plot to visualize the coef_table
ggplot(coef_table, aes(x = exp_mean, y = exposure)) +
  geom_point() +
  geom_errorbar(aes(xmin = exp_lower, xmax = exp_upper), width = 0.2, orientation = "y") +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(x = "Rate ratio (95% CI)", y = NULL) +
  theme_minimal()
 