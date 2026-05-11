# HPSA score cleaning second attempt

library(readxl)
library(data.table)

HPSA <- read_excel("1-Data-Management/1-Dataset/BCD_HPSA_FCT_DET_PC.xlsx")
setDT(HPSA)

# Filter to CA Geographic HPSA only, exclude facilities so the only census tract and county are included
HPSA_CA <- HPSA[`Primary State Abbreviation` == "CA" & `Designation Type` %in% c("Geographic HPSA", "High Needs Geographic HPSA")]
HPSA_CA_no_point <- HPSA_CA[`HPSA Geography Identification Number` != "POINT"]

# Find the area that has HPSA status any time between 2015-2017
HPSA_CA_2015_2017 <- HPSA_CA_no_point[
  `HPSA Designation Date` < as.Date("2018-01-01") &
    `HPSA Designation Last Update Date` >= as.Date("2015-01-01")
]

# Investigate whether the tract here use 2010 census delineation
HPSA_tracts <- unique(HPSA_CA_2015_2017$`HPSA Geography Identification Number`)
# How many match the 2010 tract universe?
sum(HPSA_tracts %in% urban_tract_2010 $TRACT_FIPS10)
# How many don't match?
HPSA_tracts [!HPSA_tracts %in% urban_tract_2010$TRACT_FIPS10]

# rename important variables
setnames(HPSA_CA_2015_2017, "HPSA Geography Identification Number", "GEOID")
setnames(HPSA_CA_2015_2017, "HPSA Score", "HPSA")

# Check duplication
dups <- HPSA_CA_2015_2017[, .N, by = GEOID][N > 1] 
dups_score <- HPSA_CA_2015_2017[GEOID %in% dups$GEOID]

# For duplication, only keep the HPSA score that has the latest designation date
setorder(HPSA_CA_2015_2017, GEOID, -`HPSA Designation Date`)
HPSA_CA_clean <- HPSA_CA_2015_2017[, .SD[1], by = GEOID]

# Get a data.table with only HPSA score and GEOID
HPSA_CA_clean <- HPSA_CA_clean[, c("GEOID", "HPSA")]

# Find tracts that start with 06015, 06011, and 06049 in urban_tract_2010
county_tracts <- urban_tract_2010[grepl("^(06015|06011|06049)", urban_tract_2010$TRACT_FIPS10), ]

# Assign the tract the county HPSA score
HPSA_CA_clean[GEOID %in% c("06015", "06011", "06049")]
setDT(county_tracts)
county_tracts[, HPSA := fcase(
  substr(GEOID, 1, 5) == "06015", 9,
  substr(GEOID, 1, 5) == "06011", 11,
  substr(GEOID, 1, 5) == "06049", 15,
  default = NA_real_
)]

# Add these tracts and their HPSA scores to HPSA_CA_clean
county_tracts_clean <- county_tracts[, c("GEOID", "HPSA")]
HPSA_combined <- rbind(county_tracts_clean, HPSA_CA_clean)
exclude_list <- c("06015", "06011", "06049")
HPSA_combined <- HPSA_combined[!GEOID %chin% exclude_list]

# Check duplications
dups <- HPSA_combined[, .N, by = GEOID][N > 1] 
dups_score <- HPSA_CA_2015_2017[GEOID %in% dups$GEOID]


fwrite(HPSA_combined, "1-Data-Management/1-Dataset/CA_HPSA_primary_care.csv")
