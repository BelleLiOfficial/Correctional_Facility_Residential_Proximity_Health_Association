# Jail Capacity Data Cleaning 
library(here)
library(data.table)
library(readr)
library(readxl)

CA_Jail_2015_2017 <- as.data.table(read_excel("1-Data-Management/1-Dataset/CA_Jail_2015-2017.xlsx"))
load(here("1-Data-Management/1-Dataset/Jail Census 2013.rda"))
jail_census_2013 <- as.data.table(da36128.0001)

# Jail census filter to only CA jails
CA_jail_census_2013 <- jail_census_2013[grepl("^05", jail_census_2013$FACID), ]

# CA_jail_census_2013 filter to only jail names, GEOID, and rate capacity
CA_jail_2013_rate <- CA_jail_census_2013[, .(FACID, NAME, RATED)]
setnames(CA_jail_2013_rate, "RATED", "rate_capacity_2013")
fwrite(CA_jail_2013_rate,  "1-Data-Management/1-Dataset/CA_jail_2013_rate_capacity")

# CA_Jail_2015_2017 filter to only jail RUNNAME, name, type, address, city, state, zip_code, GEOID, and rate capacity
CA_jail_2015_2017_rate <- CA_Jail_2015_2017[, .(RUNAME, name, type, address, city, state, zip_code, GID, RATED)]
setnames(CA_jail_2015_2017_rate, "RATED", "rate_capacity_2019")
fwrite(CA_jail_2015_2017_rate,  "1-Data-Management/1-Dataset/CA_jail_2015_2017_capacity_classified")