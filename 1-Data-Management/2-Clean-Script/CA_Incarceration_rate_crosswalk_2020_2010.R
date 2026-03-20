# Crosswalk CA incarceration rates from 2020 tracts to 2010 tracts
library(readxl)
library(data.table)

imprisonment_2020 <- read_excel("1-Data-Management/1-Dataset/CA_incarceration_rate_tracts_2020.xlsx")
crosswalk <- fread("1-Data-Management/1-Dataset/nhgis_tr2020_tr2010_06.csv")

setDT(imprisonment_2020)
setDT(crosswalk)

# Filter to CA only (remove NV/OR tracts)
crosswalk <- crosswalk[substr(as.character(tr2020ge), 1, 1) == "6"]

# Merge the two tables on 2020 GEOIDs
merged <- imprisonment_2020[crosswalk, on = .(FIPS = tr2020ge), nomatch = NULL]

# Calculate the inmates and total population using weight
merged[, `:=`(imprisoned_allocated = imprisoned_count * wt_adult,
              pop_allocated = total_pop * wt_pop)]

# Calculate the sum of populations in the same 2010 GEODIs
imprisonment_2010 <- merged[, .(
  imprisoned_count_crosswalked_2010 = sum(imprisoned_allocated),
  total_pop_crosswalked_2010 = sum(pop_allocated)
), by = .(GEOID = tr2010ge)]

# Check merge success
print(paste("2020 tracts:", nrow(imprisonment_2020)))
print(paste("After merge:", nrow(merged)))
print(paste("2010 tracts:", nrow(imprisonment_2010)))

# Remove the tracts in CA_incar_rate where total population is lower than 6 persons
imprisonment_2010 <- imprisonment_2010[total_pop_crosswalked_2010 >= 6]

# Calculate incarceration rate
imprisonment_2010[, incarceration_rate := (imprisoned_count_crosswalked_2010/total_pop_crosswalked_2010) * 1000]

# Add leading 0 to GEOID
imprisonment_2010[, GEOID := paste0("0", GEOID)]

# Prepare imprisonment_2010 for merging
imprisonment_2010[, GEOID := as.character(GEOID)]

# Prevent scientific notation
options(scipen = 999)

# Check for NA values
print(sum(is.na(imprisonment_2010$incarceration_rate)))

# Check ,ean incarceration rates
summary(imprisonment_2010$incarceration_rate)

# Save the 2010 CA incarceration rate
fwrite(imprisonment_2010,"1-Data-Management/1-Dataset/CA_incarceration_rate_tract.csv")
