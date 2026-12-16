library(readxl)
library(readr)
library(data.table)
CalEnviroScreen_4 <- read_excel("1-Data-Management/1-Dataset/ CalEnviroScreen 4.0.xlsx")
CalEnviroScreen_3 <- read_csv("1-Data-Management/1-Dataset/calenviroscreen-3.0-results-june-2018-update.csv")
setDT(CalEnviroScreen_4)
setDT(CalEnviroScreen_3)

# Select GEOID, Asthma ED visit rate, and air pollution indicators from CalEnviroScreen_4
asthma_ed_visit <- CalEnviroScreen_4[, .(`Census Tract`, Asthma, `Diesel PM`, Ozone, PM2.5, Traffic)]

# Select GEOID, Clean up site from CalEnviroScreen_3
cleanup <- CalEnviroScreen_3[, .(`Census Tract`, `Cleanup Sites`)]

# Merge two tables together
merge <- asthma_ed_visit[cleanup, on = .(`Census Tract`)]

# Rename columns
setnames(merge, 
         old = c("Census Tract", "Asthma", "Diesel PM", "Ozone", "PM2.5", "Cleanup Sites", "Traffic"), 
         new = c("GEOID", "asthma_ed_visit", "dieselpm", "ozone", "pm2.5", "cleanup_sites", "traffic"))

# Convert GEOID to character first
merge[, GEOID := as.character(GEOID)]

# Fix 10-digit values by adding a leading zero
merge[nchar(GEOID) == 10, GEOID := paste0("0", GEOID)]

# Save
fwrite(merge, "1-Data-Management/1-Dataset/asthma_enviro.csv")