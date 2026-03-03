# Add a "0" in front of the GEOID column
setDT(AR_CA_albert)
AR_CA_albert[, GEOID := sprintf("%011.0f", as.numeric(GEOID))]

# Delete all the columns except TRACT_FIPS10, RUCA4, and RUCA7
setDT(urban_tract_2010)
urban_tract_cleaned <- urban_tract_2010[, .(TRACT_FIPS10, RUCA4, RUCA7)]

# Join urban_tract_2010 to AR_CA_albert
AR_CA_RUCA_4_7 <- AR_CA_albert[urban_tract_cleaned, on = .(GEOID = TRACT_FIPS10), nomatch = NULL]

# Save the final data
fwrite(AR_CA_RUCA_4_7, here("1-Data-Management","AR_CA(with more ubranicity catagories).csv"))
