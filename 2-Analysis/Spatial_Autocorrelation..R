library(sf)
library(spdep)
library(tigris)
library(readr)
library(data.table)
library(spatialreg)
library(conleyreg)
library(modelsummary)
library(flextable)
library(geodist)


# Moran's I test 

CA_CF_final <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_CF_MLR_ready.csv"))
CA_CF_final[, cleanup_sites_log := log10(cleanup_sites + 1)]
CA_CF_final[, asthma_log := log(asthma_ed_visit+ 1)]
# Set Q5 as reference level 
CA_CF_final[, quintile := factor(quintile, levels = c("Q5", "Q4", "Q3", "Q2", "Q1"))]

# Set metro_core as reference level 
CA_CF_final$urban_diy <- factor(CA_CF_final$urban_diy, 
                                levels = c("metro_core", "metro_commuting", "micro", "rural"))

prox <- c("near_jail_half","near_jail_one","near_jail_two",
          "near_prison_half","near_prison_one","near_prison_two")
cov  <- c("ACCESS2_CrudePrev","pct_black","unemployment_rate","median_hh_income",
          "urban_diy","quintile","HPSA","cleanup_sites_log","incarceration_rate","NEAR_DIST")

sf_dat <- merge(tracts("CA", year = 2017, cb = FALSE), CA_CF_final, by = "GEOID")
sf_dat <- sf_dat[complete.cases(st_drop_geometry(sf_dat)[, c("asthma_ed_visit", prox, cov)]), ]

lw <- nb2listw(poly2nb(sf_dat, queen = TRUE), zero.policy = TRUE)

sapply(prox, function(v)
  lm.morantest(lm(reformulate(c(v, cov), "asthma_log"), sf_dat),
               lw, zero.policy = TRUE)$p.value)

library(data.table)

moran_dt <- rbindlist(lapply(prox, function(v) {
  m <- lm.morantest(lm(reformulate(c(v, cov), "asthma_log"), sf_dat),
                    lw, zero.policy = TRUE)
  data.table(
    Model   = v,
    Moran_I = round(as.numeric(m$estimate["Observed Moran I"]), 4),
    Z       = round(as.numeric(m$statistic), 2),
    p       = format.pval(m$p.value, digits = 3, eps = .Machine$double.eps)
  )
}))
print(moran_dt)

# ---- Moran's Correlogram using sp.correlogram ----
nb <- poly2nb(sf_dat, queen = TRUE)
resid_v <- residuals(lm(reformulate(c("near_jail_one", cov), "asthma_log"), 
                        data = sf_dat))

cg <- sp.correlogram(nb, resid_v, order = 20, method = "I", zero.policy = TRUE)
plot(cg, main = "Moran's I Correlogram of OLS Residuals")
print(cg)

# ---- Average distance between lag-1 neighbors (in km) ----
library(spdep)

nb <- poly2nb(sf_dat, queen = TRUE)
cc <- st_coordinates(st_centroid(sf_dat))

lag1_dists <- sapply(seq_along(nb), function(i) {
  if (nb[[i]][1] == 0) return(NA)  # skip tracts with no neighbors
  mean(geodist(cc[i, , drop = FALSE], cc[nb[[i]], , drop = FALSE], 
               measure = "haversine")) / 1000  # km
})

summary(lag1_dists)
hist(lag1_dists, main = "Distribution of Lag-1 Neighbor Distances (km)",
     xlab = "km", breaks = 50)


# ---- One-time setup ----
if (is.null(sf_dat$lon)) {
  cc <- st_coordinates(st_centroid(sf_dat))
  sf_dat$lon <- cc[,1]; sf_dat$lat <- cc[,2]
}
dat <- as.data.frame(st_drop_geometry(sf_dat))

coef_labels <- c(
  near_jail_half           = "Near Jail (0.5 mi)",
  near_jail_one            = "Near Jail (1 mi)",
  near_jail_two            = "Near Jail (2 mi)",
  near_prison_half         = "Near Prison (0.5 mi)",
  near_prison_one          = "Near Prison (1 mi)",
  near_prison_two          = "Near Prison (2 mi)",
  ACCESS2_CrudePrev        = "No Health Insurance (%)",
  pct_black                = "% Black",
  unemployment_rate        = "Unemployment Rate",
  median_hh_income         = "Median HH Income (10k)",
  urban_diymetro_commuting = "Metro Commuting (vs Metro Core)",
  urban_diymicro           = "Micro (vs Metro Core)",
  urban_diyrural           = "Rural (vs Metro Core)",
  quintileQ4               = "Medium-high density (vs High)",
  quintileQ3               = "Medium density (vs High)",
  quintileQ2               = "Medium-low density (vs High)",
  quintileQ1               = "Low density (vs High)",
  HPSA                     = "Primary Care HPSA Score",
  cleanup_sites_log        = "Cleanup Sites (log)",
  incarceration_rate       = "Incarceration Rate (per 1k)",
  NEAR_DIST                = "Distance to Nearest ED",
  lambda                   = "λ (spatial error parameter)"
)

gof_map <- data.frame(
   raw   = c("nobs",  "r2",  "loglik",    "aic"),
   clean = c("N",     "R²",  "Log Lik.",  "AIC"),
   fmt   = c(0L,       3L,    1L,          1L)
)

# Exclusion subsets and weights
excl <- list(
  jail   = sf_dat[sf_dat$county_jail_tract  == 0, ],
  prison = sf_dat[sf_dat$state_prison_tract == 0, ]
)
lw_excl <- lapply(excl, \(s) nb2listw(poly2nb(s, queen = TRUE), zero.policy = TRUE))

# ---- Loop ----
for (v in prox) {
  type <- if (grepl("^near_jail", v)) "jail" else "prison"
  f    <- reformulate(c(v, cov), "asthma_log")
  
  m_ols      <- lm(f, data = sf_dat)
  m_sem      <- errorsarlm(f, data = sf_dat,    listw = lw,           zero.policy = TRUE, method = "Matrix")
  m_sens     <- errorsarlm(f, data = excl[[type]], listw = lw_excl[[type]], zero.policy = TRUE, method = "Matrix")
  vcov_con   <- conleyreg(f, data = dat, dist_cutoff = 10, lat = "lat", lon = "lon", vcov = TRUE)
  
  # Diagnostics
  for (nm in c("full", "sens")) {
    m_  <- list(full = m_sem, sens = m_sens)[[nm]]
    lw_ <- list(full = lw,    sens = lw_excl[[type]])[[nm]]
    mi  <- moran.test(residuals(m_), lw_, zero.policy = TRUE)
    cat(sprintf("[%s | %s] Lambda=%.4f SE=%.4f LR-p=%s | Moran I=%.4f z=%.2f p=%s\n",
                v, nm, m_$lambda, m_$lambda.se,
                format.pval(LR1.Sarlm(m_)$p.value, digits = 3),
                mi$estimate["Moran I statistic"], mi$statistic,
                format.pval(mi$p.value, digits = 3)))
  }
  
  modelsummary(
    list("OLS" = m_ols, "SEM" = m_sem,
         "SEM (excl. facility tracts)" = m_sens,
         "OLS + Conley SE (10 km)"     = m_ols),
    vcov      = list("classical", "classical", "classical", vcov_con),
    exponentiate = TRUE,
    fmt       = "%.3f",
    stars     = c("+" = .1, "*" = .05, "**" = .01, "***" = .001),
    statistic = c("({std.error})", "[{p.value}]"),
    coef_map  = coef_labels,
    gof_map   = gof_map,
    glance    = \(m) data.frame(
      nobs   = as.integer(nobs(m)),
      r2     = if (inherits(m, "lm")) summary(m)$r.squared else NA_real_,
      loglik = as.numeric(logLik(m)),
      aic    = AIC(m)
    ),
    title  = paste("Sensitivity analyses —", coef_labels[v]),
    notes  = paste0(
      "+ p<0.1, * p<0.05, ** p<0.01, *** p<0.001. SEs in parentheses, p-values in brackets."
    ),
    output = paste0("4-Tables/OLS_SEM_SEMsens_Conley_", v, ".docx")
  )
  cat("  Saved: 4-Tables/OLS_SEM_SEMsens_Conley_", v, ".docx\n")
}





# ---- Moran's Correlogram on all tracts (memory-efficient) ----
# No sampling; avoids outer(z,z) by indexing pairs directly

library(geodist)
library(ggplot2)
library(data.table)

BREAKS_KM <- seq(0, 300, by = 10)

# Centroid coordinates for all tracts
if (is.null(sf_dat$lon)) {
  cc <- st_coordinates(st_centroid(sf_dat))
  sf_dat$lon <- cc[, 1]
  sf_dat$lat <- cc[, 2]
}
dat <- as.data.frame(st_drop_geometry(sf_dat))
coords_all <- as.matrix(dat[, c("lon", "lat")])

# Compute full pairwise distance matrix ONCE (~512 MB for n=8000; takes ~1-2 min)
cat("Computing distance matrix for", nrow(coords_all), "tracts...\n")
dist_mat <- geodist(coords_all, measure = "haversine") / 1000  # km
cat("Done.\n")

# Pre-extract upper triangle indices per bin (avoids redundant pair counting)
correlog_list <- lapply(prox, function(v) {
  cat("Correlogram for", v, "...\n")
  
  resid_v <- residuals(lm(reformulate(c(v, cov), "asthma_ed_visit"), data = dat))
  z <- scale(resid_v)[, 1]
  v_z <- var(z)
  
  rbindlist(lapply(seq_len(length(BREAKS_KM) - 1), function(i) {
    d_lo <- BREAKS_KM[i]
    d_hi <- BREAKS_KM[i + 1]
    
    # Upper triangle indices only (avoid double-counting pairs)
    pairs <- which(dist_mat > d_lo & dist_mat <= d_hi & 
                     upper.tri(dist_mat), arr.ind = TRUE)
    
    n_pairs <- nrow(pairs)
    if (n_pairs < 10) return(NULL)
    
    # Cross-product without materializing outer(z,z)
    mi <- sum(z[pairs[, 1]] * z[pairs[, 2]]) / (n_pairs * v_z)
    
    data.table(model   = v,
               dist_km = (d_lo + d_hi) / 2,
               moran_i = mi,
               n_pairs = n_pairs)
  }))
})

correlog_dt <- rbindlist(correlog_list)

correlog_dt[, facility := fifelse(grepl("jail", model), "Jail", "Prison")]
correlog_dt[, radius   := fcase(
  grepl("half", model), "0.5 mi",
  grepl("_one", model), "1 mi",
  grepl("_two", model), "2 mi"
)]

# ---- Plot ----
vline_labels <- data.frame(
  dist_km = c(10, 25, 50),
  label   = c("10 km", "25 km", "50 km"),
  moran_i = max(correlog_dt$moran_i, na.rm = TRUE) * 0.95
)

ggplot(correlog_dt, aes(x = dist_km, y = moran_i,
                        color = radius, linetype = radius)) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_vline(xintercept = c(10, 25, 50), linetype = "dotted",
             color = "steelblue", alpha = 0.8) +
  geom_text(data = vline_labels,
            aes(x = dist_km, y = moran_i, label = label),
            inherit.aes = FALSE,
            hjust = -0.1, size = 3, color = "steelblue") +
  facet_wrap(~ facility, ncol = 1, scales = "free_y") +
  scale_color_brewer(palette = "Dark2", name = "Buffer radius") +
  scale_linetype_manual(values = c("0.5 mi" = "solid",
                                   "1 mi"   = "dashed",
                                   "2 mi"   = "dotted"),
                        name = "Buffer radius") +
  labs(
    title    = "Moran's I Correlogram of OLS Residuals (All Tracts)",
    subtitle = "Vertical lines = candidate Conley bandwidths",
    x        = "Distance (km)",
    y        = "Moran's I"
  ) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom",
        strip.text      = element_text(face = "bold"))

ggsave("4-Tables/moran_correlogram_full.png", width = 8, height = 7, dpi = 300)

# ---- Crossover summary ----
crossover_dt <- correlog_dt[, .(
  first_zero_km = dist_km[which(moran_i <= 0)[1]],
  near_zero_km  = dist_km[which(abs(moran_i) < 0.02)[1]]
), by = .(model, facility, radius)]

print(crossover_dt)

