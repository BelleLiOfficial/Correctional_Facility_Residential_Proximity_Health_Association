library(readxl)
library(data.table)
CalEnviroScreen <- read_excel("1-Data-Management/1-Dataset/ CalEnviroScreen 4.0.xlsx")
setDT(CalEnviroScreen)

# Select only GEOID and Asthma
asthma_ed_visit <- CalEnviroScreen[, .(`Census Tract`, Asthma, `Diesel PM`, Ozone, PM2.5, `Cleanup Sites`)]

# Rename columns
setnames(asthma_ed_visit, 
         old = c("Census Tract", "Asthma", "Diesel PM", "Ozone", "PM2.5", "Cleanup Sites"), 
         new = c("GEOID", "asthma_ed_visit", "dieselpm", "ozone", "pm2.5", "cleanup_sites"))

# Convert GEOID to character first
asthma_ed_visit[, GEOID := as.character(GEOID)]

# Fix 10-digit values by adding a leading zero
asthma_ed_visit[nchar(GEOID) == 10, GEOID := paste0("0", GEOID)]

# Save
fwrite(asthma_ed_visit, "1-Data-Management/1-Dataset/asthma_enviro.csv")