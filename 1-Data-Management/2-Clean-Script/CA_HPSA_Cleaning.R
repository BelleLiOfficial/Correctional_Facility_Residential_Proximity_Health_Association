library(readxl)
library(data.table)

CA_HPSA <- read_excel("1-Data-Management/1-Dataset/CA Health Professional Shortage Areas.xlsx")

# Convert to data.table if not already
setDT(CA_HPSA)

# Detect and fix 10-digit values by adding a leading zero
CA_HPSA[nchar(as.character(GEOID)) == 10, GEOID := paste0("0", GEOID)]

# Check for duplicates in the id column
CA_HPSA[, .N, by = GEOID][N > 1]

# Look at the actual duplicate rows to understand why they're duplicated
dupes <- CA_HPSA[GEOID %in% CA_HPSA[, .N, by = GEOID][N > 1, GEOID]]

# Split by Discipline
CA_HPSA_mental  <- CA_HPSA[Discipline == "Mental Health"]
CA_HPSA_primary <- CA_HPSA[Discipline == "Primary Care"]

# Save as separate CSVs
fwrite(CA_HPSA_mental,  "1-Data-Management/1-Dataset/CA_HPSA_mental_health.csv")
setnames(CA_HPSA_primary, "HPSA Score", "HPSA")
fwrite(CA_HPSA_primary, "1-Data-Management/1-Dataset/Old_HPSA_primary_care.csv")
































