# Figure out the prison that opened or closed during 2012 and 2019
library(here)
library(data.table)
library(readr)

confinement_CA_address_corrected <- as.data.table(read_csv("1-Data-Management/1-Dataset/confinement_CA_address_corrected.csv"))
load(here("1-Data-Management/1-Dataset/prison_census_2012.rda"))
prison_census_2012 <- as.data.table(da37294.0001)

# Filter to only CA confinement prison
confinement_CA_2012 <- prison_census_2012[V08 == "CA"]

# Collapse the facility names by address
# Wrap trimws(V05) in .()
confinement_CA_2012 <- confinement_CA_2012[, 
                                           .(facility_2012 = paste(trimws(V04), collapse = "; ")), 
                                           by = .(address = trimws(V05))]

confinement_CA_2019 <- confinement_CA_address_corrected[, 
                                                        .(facility_2019 = paste(trimws(V005), collapse = "; ")), 
                                                        by = .(address = trimws(V006))]

# Merge on address
confinement_CA_2012[, address := as.character(address)]
comparison <- merge(confinement_CA_2012, confinement_CA_2019 , by = "address", all = TRUE)

# Save
fwrite(comparison, "1-Data-Management/1-Dataset/prison_comparison_clean.csv")