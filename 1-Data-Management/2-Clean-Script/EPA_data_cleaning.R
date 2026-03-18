library(data.table)
library(R.utils)

# Read PM2.5 daily data directly from compressed file
pm25_daily <- fread("~/Downloads/2019_pm25_daily_average.txt.gz")

# Calculate annual averages by tract
pm25_annual <- pm25_daily[, .(
  pm25_annual_avg = mean(`pm25_daily_average(ug/m3)`, na.rm = TRUE),
  pm25_days = .N
), by = .(FIPS)]

# Filter to Missouri (FIPS 29) and Tennessee (FIPS 47)
pm25_mo <- pm25_annual[substr(FIPS, 1, 2) == "29"]
pm25_tn <- pm25_annual[substr(FIPS, 1, 2) == "47"]

# Same process for ozone
ozone_daily <- fread("~/Downloads/2019_ozone_daily_8hour_maximum.txt.gz")

ozone_annual <- ozone_daily[, .(
  ozone_annual_avg = mean(pred, na.rm = TRUE),
  ozone_days = .N
), by = .(FIPS)]

ozone_mo_tn <- ozone_annual[substr(FIPS, 1, 2) %in% c("29", "47")]

# Save for later use
fwrite(pm25_mo_tn, "pm25_mo_tn_2019_annual.csv")
fwrite(ozone_mo_tn, "ozone_mo_tn_2019_annual.csv")
