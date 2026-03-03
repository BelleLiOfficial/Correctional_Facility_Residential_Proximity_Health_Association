# Clean the health data in CA with 1 mile buffers of prisons and add covariates ----

library(readxl)
library(data.table)
CA_Health_Prison <- read_excel("1-Data-Management/1-Dataset/CA_Health_Prison_Onemile_TableToExcel.xlsx")
setDT(CA_Health_Prison)

# Delete all the unneccasry columns
cols_to_remove <- names(CA_Health_Prison)[which(names(CA_Health_Prison) == "Status"):which(names(CA_Health_Prison) == "Shape_Area")]
CA_Health_Prison[, (cols_to_remove) := NULL]

# Create "near_prison" variable based on Join_Count and then remove Join_Count
CA_Health_Prison[, near_prison := ifelse(Join_Count != 0, 1, 0)]
CA_Health_Prison[, Join_Count := NULL]

# Obtain census data from ACS 2015-2019 ----

library(tidycensus)
library(data.table)

# Set Census API key
census_api_key("4993dd94df7c543110db9cd61d73e8b7eb53116e", overwrite=TRUE, install = TRUE)

# Define variables
vars_needed <- c(
  # Race/ethnicity (for percentages)
  total_pop = "B02001_001",
  black_pop = "B02001_003",
  hispanic_pop = "B03003_003",
  
  # Unemployment rate
  labor_force = "B23025_002",
  unemployed = "B23025_005",
  
  # Educational attainment (population 25+)
  total_25plus = "B15003_001",
  less_than_hs = "B15003_002",  # You'll need to sum B15003_002:016
  hs_grad = "B15003_017",
  some_college = "B15003_018",  # You'll need to sum B15003_018:021
  bachelors = "B15003_022",
  graduate = "B15003_023",      # You'll need to sum B15003_023:025
  
  # Income
  median_hh_income = "B19013_001"
)

# Get data for CA 
ca_data <- get_acs(
  geography = "tract",
  variables = vars_needed,
  state = "CA",
  year = 2019,
  survey = "acs5"
)

# Convert to data.table
ca_data <- setDT(ca_data)

# Reshape to wide format
ca_dt_wide <- dcast(ca_data, GEOID + NAME ~ variable, value.var = "estimate")

# Calculate percentages and rates
ca_dt_wide[, `:=`(
  # Calculate percentages
  pct_black = (black_pop / total_pop) * 100,
  pct_hispanic = (hispanic_pop / total_pop) * 100,
  
  # Calculate unemployment rate
  unemployment_rate = (unemployed / labor_force) * 100,
  
  # Calculate education percentages (of population 25+)
  pct_less_than_hs = (less_than_hs / total_25plus) * 100,
  pct_hs_grad = (hs_grad / total_25plus) * 100,
  pct_some_college = (some_college / total_25plus) * 100,
  pct_bachelors = (bachelors / total_25plus) * 100,
  pct_graduate = (graduate / total_25plus) * 100
)]

# Select final columns
final_census_dt <- ca_dt_wide[, .(GEOID, NAME, 
                               pct_black, pct_hispanic, 
                               unemployment_rate,
                               pct_less_than_hs, pct_hs_grad, pct_some_college, 
                               pct_bachelors, pct_graduate,
                               median_hh_income)]

# Clean the ubranicity data and join it to the census data -----
library(here)

# Load the .rda file and convert to data table
urban_tract_2010 <- readRDS(here("1-Data-Management", "1-Dataset", "urban_tract_2010.rds"))
setDT(urban_tract_2010)

# Join the urbanicity table to the census table
joined_dt <- final_census_dt[urban_tract_2010, on = .(GEOID = TRACT_FIPS10), nomatch = NULL]

# Join the covariates to the CA_Health_Prison_Onemile data -----

# Join the data tables together
final_dt <- joined_dt[CA_Health_Prison, on = .(GEOID = TractFIPS), nomatch = NULL]

# Save the final_data
fwrite(final_dt, here("1-Data-Management","1-Dataset", "CA_health_prison_buffer_onemile_covariates.csv"))

