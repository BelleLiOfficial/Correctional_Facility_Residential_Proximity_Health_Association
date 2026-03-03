# Clean 2019 prison census data
library(data.table)
library(here)
library(writexl)
library(readxl)

prison_data <- read.csv(here("1-Data-Management","prison_data_2019.csv"))
setDT(prison_data)

# Remove all the complexs that mainly just contain NAs
prison_data <- prison_data[!is.na(TYPE)]

# List all the addresses that contain PO BOX
pobox_address <- prison_data[grepl("PO BOX", prison_data$V006, ignore.case = TRUE), ]

# List all the CA drresses using PO BOX and save as xlsx
pobox_address_CA <- pobox_address[V008 == "CA"]
write_xlsx(pobox_address_CA, "pobox_address_CA.xlsx")

# Addresses in pobox_address_CA are manually corrected based on the physical addresses 
# listed on California Department of Corrections and Rehabilitation's website

# Use pobox_address_CA_corrected to replace the corresponding rows in prison_data
CA_pobox_corrected <- read_excel(here("1-Data-Management","1-Dataset", "pobox_address_CA_corrected.xlsx"))
setDT(CA_pobox_corrected)

# Removed the trailing whitespace in prison_data
prison_data[, V005 := trimws(V005)]

# Use the CA_pobox_corrected addresses to replace the PO BOX ones in prison_data
prison_data[CA_pobox_corrected, on = .(V005), V006 := i.V006]

# Save as csv file
write.csv(prison_data, here("1-Data-Management","1-Dataset", "prison_data_2019_CA_address_corrected.csv"), row.names = FALSE)


