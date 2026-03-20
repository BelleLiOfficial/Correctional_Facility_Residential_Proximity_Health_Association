# Clean 2019 prison census data
library(data.table)
library(here)
library(writexl)
library(readxl)

prison_data <- read.csv(here("1-Data-Management","1-Dataset", "prison_data_2019.csv"))
setDT(prison_data)

# Remove all the complexs that mainly just contain NAs
prison_data <- prison_data[!is.na(TYPE)]

# Removed the trailing whitespace in prison_data
prison_data[, V005 := trimws(V005)]

# List all the addresses that contain PO BOX
pobox_address <- prison_data[grepl("PO BOX", prison_data$V006, ignore.case = TRUE), ]

#───── CA ──────

# List all the CA drresses using PO BOX and save as xlsx
pobox_address_CA <- pobox_address[V008 == "CA"]
write_xlsx(pobox_address_CA, "pobox_address_CA.xlsx")

# Addresses in pobox_address_CA are manually corrected based on the physical addresses 
# listed on California Department of Corrections and Rehabilitation's website

# Use pobox_address_CA_corrected to replace the corresponding rows in prison_data
CA_pobox_corrected <- read_excel(here("1-Data-Management","1-Dataset", "pobox_address_CA_corrected.xlsx"))
setDT(CA_pobox_corrected)

# Use the CA_pobox_corrected addresses to replace the PO BOX ones in prison_data
prison_data[CA_pobox_corrected, on = .(V005), V006 := i.V006]

# Save as csv file
write.csv(prison_data, here("1-Data-Management","1-Dataset", "prison_data_2019_CA_address_corrected.csv"), row.names = FALSE)

#───── Remove community-based facilities ─────
prison_confinement <- prison_data[TYPE == "(1) Confinement"]

#───── MO & TN ─────

# Select MO & TN and save as xlsx
prison_confinement_MO_TN <- prison_confinement[V008 == "MO"|V008 == "TN"]
write_xlsx(prison_confinement_MO_TN, "prison_confinement_MO_TN.xlsx")

# Addresses in are manually corrected

# Use MO_TN_address_corrected to replace the corresponding rows in prison_confinemen
MO_TN_address_corrected <- read_excel(here("1-Data-Management","1-Dataset", "prison_confinement_MO_TN_address_corrected.xlsx"))
setDT(MO_TN_address_corrected)
prison_confinement[MO_TN_address_corrected, on = .(V005), V006 :=  i.V006]

# Select only CA MO TN data
confinement_CA_MO_TN_address_corrected <- prison_confinement[V008 == "CA"|V008 == "MO"|V008 == "TN"]

confinement_CA_MO_TN_address_corrected[V008 == "CA", .N]

# Save as csv file
write.csv(confinement_CA_MO_TN_address_corrected, here("1-Data-Management","1-Dataset", "confinement_CA_MO_TN_address_corrected.csv"), row.names = FALSE)
