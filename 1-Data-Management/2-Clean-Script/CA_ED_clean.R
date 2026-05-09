# Clean the CA ED data to prepare for ArcGIS mapping
library(readr)
library(data.table)
library(here)

CA_hospitals <- read_csv("1-Data-Management/1-Dataset/licensed-healthcare-facility-listing-december-31-2016.csv")
setDT(CA_hospitals)

# Get the descriptive statistics of suspense status, ER service level
status_frequency_table <- CA_hospitals[, .N, by = FACILITY_STATUS_DESC]
level_frequency_table <- CA_hospitals[, .N, by = ER_SERVICE_LEVEL_DESC]

# Create a data table only contains hospitals with ED and were open whne the data were collected
CA_hospitals_open <- CA_hospitals[FACILITY_STATUS_DESC == "Open"]
CA_ED <- CA_hospitals_open[ER_SERVICE_LEVEL_DESC == "Emergency - Basic" | 
                           ER_SERVICE_LEVEL_DESC == "Emergency - Standby" | 
                           ER_SERVICE_LEVEL_DESC == "Emergency - Comprehensive"]

fwrite(CA_ED, here("1-Data-Management/1-Dataset/","CA_ED_coordinate.csv"))



