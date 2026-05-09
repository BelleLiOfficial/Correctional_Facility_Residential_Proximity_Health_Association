# HPSA score cleaning second attempt

library(readxl)
library(data.table)

HPSA <- read_excel("1-Data-Management/1-Dataset/BCD_HPSA_FCT_DET_PC.xlsx")
setDT(HPSA)

# Filter to CA only, exclude facilities so ther only census tract and county are included
HPSA_CA <- HPSA[`Primary State Abbreviation` == "CA"]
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

# Get a data.table with only HPSA score and GEOID
HPSA_CA_clean <- HPSA_CA_2015_2017[, c("HPSA Geography Identification Number", "HPSA Score")]
setnames(HPSA_CA_clean, "HPSA Geography Identification Number", "GEOID")
setnames(HPSA_CA_clean, "HPSA Score", "HPSA")


# Find tracts that start with 06015, 06011, and 06049 in urban_tract_2010
county_tracts <- urban_tract_2010[grepl("^(06015|06011|06049)", urban_tract_2010$TRACT_FIPS10), ]