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
CA_CF_final[, quintile := factor(quintile, levels = c("Q5", "Q4", "Q3", "Q2", "Q1"))]
CA_CF_final[, ozone_100 := ozone * 100]
CA_CF_final[, traffic_k := traffic / 1000]


# Set metro_core as reference level 
CA_CF_final$urban_diy <- factor(CA_CF_final$urban_diy, 
                                levels = c("metro_core", "metro_commuting", "micro", "rural"))

prox <- c("near_jail_half","near_jail_one","near_jail_two",
          "near_prison_half","near_prison_one","near_prison_two")
cov_air <- c("ACCESS2_CrudePrev", "pct_black", "pct_unemployment",
             "median_hh_income", "urban_diy", "quintile", "HPSA",
             "cleanup_sites_log", "incarceration_rate", "NEAR_DIST",
             "pct_old_house", "pm2.5", "dieselpm", "ozone_100", "traffic_k")

sf_dat <- merge(tracts("CA", year = 2017, cb = FALSE), CA_CF_final, by = "GEOID")
sf_dat <- sf_dat[complete.cases(st_drop_geometry(sf_dat)[, c("asthma_ed_visit", prox, cov_air)]), ]

lw <- nb2listw(poly2nb(sf_dat, queen = TRUE), zero.policy = TRUE)

sapply(prox, function(v)
  lm.morantest(lm(reformulate(c(v, cov_air), "asthma_log"), sf_dat),
               lw, zero.policy = TRUE)$p.value)

library(data.table)

moran_dt <- rbindlist(lapply(prox, function(v) {
  m <- lm.morantest(lm(reformulate(c(v, cov_air), "asthma_log"), sf_dat),
                    lw, zero.policy = TRUE)
  data.table(
    Model   = v,
    Moran_I = round(as.numeric(m$estimate["Observed Moran I"]), 4),
    Z       = round(as.numeric(m$statistic), 2),
    p       = format.pval(m$p.value, digits = 3, eps = .Machine$double.eps)
  )
}))
print(moran_dt)
