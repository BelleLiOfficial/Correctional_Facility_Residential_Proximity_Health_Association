# CA Data Merging and Cleaning 
library(here)
library(readr)
library(readxl)
library(data.table)

# Read and convert all to data.table
asthma_enviro         <- as.data.table(read_csv("1-Data-Management/1-Dataset/asthma_enviro.csv"))
CA_HPSA_primary_care  <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_HPSA_primary_care.csv"))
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

# Clean the jail tract data and merge it to the CA_CF_final
CA_jail_tract <- read_csv("1-Data-Management/1-Dataset/County_Jails_GEOIDs.csv")
setDT(CA_jail_tract)

# Extract GEOID values as a vector
jail_geoids <- CA_jail_tract[, GEOID]

# Check the total number of tracts that contain state prisons
length(unique(jail_geoids))

# Create binary indicator for state prison tracts in CA_CF_combine
CA_CF_combine[, county_jail_tract := ifelse(GEOID %in% jail_geoids, 1, 0)]

# Clean the prison tract data and merge it to the CA_CF_final
CA_prison_tract <- read_csv("1-Data-Management/1-Dataset/State_Prisons_GEOIDs.csv")
setDT(CA_prison_tract)

# Extract GEOID values as a vector
prison_geoids <- CA_prison_tract[, GEOID]

# Check the total number of tracts that contain state prisons
length(unique(prison_geoids))

# Create binary indicator for prison tracts in CA_CF_final
CA_CF_combine[, state_prison_tract := ifelse(GEOID %in% prison_geoids, 1, 0)]

# Create binary indicator for federal prison tracts, city jails, and federal jails in CA_CF_combine
prisons_tracts <- read_excel("1-Data-Management/1-Dataset/CA_tracts_contain_prisons.xlsx")
city_federal_jails_tracts <- read_excel("1-Data-Management/1-Dataset/city&federal_ jails_GEOIDs.xlsx")
setDT(prisons_tracts)
setDT(city_federal_jails_tracts)
federal_prisons <- prisons_tracts[!(V005 %in% CA_prison_tract[, name])]
CA_CF_combine[, federal_prison_tract := ifelse(GEOID %in% federal_prisons[, GEOID], 1, 0)]
city_jails <- city_federal_jails_tracts[Type == "City"]
CA_CF_combine[, city_jail_tract := ifelse(GEOID %in% city_jails[, GEOID], 1, 0)]
federal_jails <- city_federal_jails_tracts[Type == "Federal"]
CA_CF_combine[, federal_jail_tract := ifelse(GEOID %in% federal_jails[, GEOID], 1, 0)]

# Find out CF tracts that have more than half of the population in quarter group
CA_CF_combine[, CF_tract := ifelse(county_jail_tract == 1 | state_prison_tract == 1 | 
  federal_prison_tract == 1 | city_jail_tract == 1 | federal_jail_tract == 1, 1, 0)]
nrow(CA_CF_combine[CF_tract==1])
CA_CF_combine[, imprisonment_tract := ifelse(CF_tract == 1 & quarter_group_rate > 0.5, 1, 0)]
nrow(CA_CF_combine[imprisonment_tract==1])
imprisonment_tract <- CA_CF_combine[imprisonment_tract==1]
colSums(imprisonment_tract[, .(county_jail_tract, state_prison_tract, 
                          federal_prison_tract, city_jail_tract, federal_jail_tract)])

# Check the number of county jail tracts and state prison tracts are included into the main analysis
sum(CA_CF_combine$county_jail_tract == 1)
sum(CA_CF_combine$state_prison_tract == 1)

# Plot the population of county jail tracts
hist(CA_CF_combine[county_jail_tract == 1,total_pop])

# Plot the capacity of county jails
CA_jail_2015_2017_capacity_classified <- read_csv("1-Data-Management/1-Dataset/CA_jail_2015_2017_capacity_classified.csv")
setDT(CA_jail_2015_2017_capacity_classified)
CA_jail_2015_2017_capacity_classified[, rate_capacity_2019 := as.numeric(rate_capacity_2019)]
hist(CA_jail_2015_2017_capacity_classified[type == "County" & !is.na(rate_capacity_2019), rate_capacity_2019])

# Make a scatter plot with jail capacity and census tract population
plot_table <- CA_jail_2015_2017_capacity_classified[CA_jail_tract, on = "name"]
plot_table[, rated_capacity_estimate := rowMeans(
  cbind(rate_capacity_2019, rate_capacity_2013, rate_capacity_manual),
  na.rm = TRUE
)]
length(unique(plot_table$GEOID))
plot_table <- plot_table[, .(rated_capacity_estimate = sum(rated_capacity_estimate, na.rm = TRUE)), by = GEOID]
plot_table <- plot_table[CA_SES, on = "GEOID", nomatch = NULL]
plot(plot_table$total_pop,plot_table$rated_capacity_estimate)

# Remove the imprisonment tracts from the table
CA_CF_final <- CA_CF_combine[imprisonment_tract == 0]

# Save CA_CF_final
fwrite(CA_CF_final, here("1-Data-Management/1-Dataset/","CA_CF_MLR_ready.csv"))
