# CA Data Merging and Cleaning 
library(here)
library(readr)
library(readxl)
library(data.table)

# Read and convert all to data.table
asthma_enviro         <- as.data.table(read_csv("1-Data-Management/1-Dataset/asthma_enviro.csv"))
CA_HPSA_primary_care  <- as.data.table(read_csv("1-Data-Management/1-Dataset/Old_HPSA_primary_care.csv"))
CA_tract_nearCF       <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_tracts_near_jail+prison.csv"))
CA_SES                <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_SES.csv"))
PLACES                <- as.data.table(read_csv("1-Data-Management/1-Dataset/PLACES__Census_Tract_Data_(GIS_Friendly_Format),_2020_release_20260422.csv"))
CA_incar_rate         <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_incarceration_rate_tract.csv"))
CA_ED_distance        <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_ED_distance.csv"))

# Get the percentage uninsured data in CA from PLACES
PLACES <- PLACES[, .(TractFIPS, ACCESS2_CrudePrev)]
setnames(PLACES, old = "TractFIPS", new = "GEOID")
PLACES <- PLACES[startsWith(GEOID, "06")]

# Merge (left join)
CA_CF_combine <- Reduce(function(x, y) merge(x, y, by.x = "GEOID", by.y = "GEOID", all.x = TRUE),
                        list(CA_tract_nearCF, asthma_enviro, CA_HPSA_primary_care, CA_SES, PLACES, CA_incar_rate, CA_ED_distance))


# Replace NA with 0 in primary_care_HPSA
CA_CF_combine[is.na(HPSA), HPSA := 0]

# Collapse RUCA categories into 4 urbanicity groups
CA_CF_combine[, urban_diy := fcase(
  grepl("^\\(01\\)", RUCA_PRIMARY_2010), "metro_core",
  grepl("^\\(02\\)|^\\(03\\)", RUCA_PRIMARY_2010), "metro_commuting",
  grepl("^\\(04\\)|^\\(05\\)|^\\(06\\)", RUCA_PRIMARY_2010), "micro",
  default = "rural"
)]

# Convert the unit of income to 10k dollars
CA_CF_combine[  , median_hh_income := median_hh_income / 10000]

# Ozone: rescale to per 0.01 unit (multiply by 100)
CA_CF_combine[, ozone_100 := ozone * 100]

# Remove the tracts that have more than half of the census population institutionalized
institution_tract <- CA_CF_combine[total_pop_crosswalked_2010/total_pop < 0.5]
institution_tract[, .(total_pop, total_pop_crosswalked_2010)]
CA_CF_final <- CA_CF_combine[!GEOID %in% institution_tract$GEOID]

# Clean the jail tract data and merge it to the CA_CF_final
CA_jail_tract <- read_excel("1-Data-Management/1-Dataset/CA_tracts_contain_jails.xlsx")
setDT(CA_jail_tract)

# Extract GEOID values as a vector
jail_geoids <- CA_jail_tract[, GEOID]

# Create binary indicator for prison tracts in CA_CF_final
CA_CF_final[, jail_tract := ifelse(GEOID %in% jail_geoids, 1, 0)]

# Clean the prison tract data and merge it to the CA_CF_final
CA_prison_tract <- read_excel("1-Data-Management/1-Dataset/CA_tracts_contain_prisons.xlsx")
setDT(CA_prison_tract)

# Extract GEOID values as a vector
prison_geoids <- CA_prison_tract[, GEOID]

# Create binary indicator for prison tracts in CA_CF_final
CA_CF_final[, prison_tract := ifelse(GEOID %in% prison_geoids, 1, 0)]

# Check the number of the institutionalized tracts are also prison tracts
nrow(CA_prison_tract[institution_tract, on = "GEOID", nomatch = NULL])

# Check the number unique prison tracts are included into the main analysis
sum(CA_CF_final$prison_tract == 1)

# Save CA_CF_final
fwrite(CA_CF_final, here("1-Data-Management/1-Dataset/","CA_CF_MLR_ready.csv"))
