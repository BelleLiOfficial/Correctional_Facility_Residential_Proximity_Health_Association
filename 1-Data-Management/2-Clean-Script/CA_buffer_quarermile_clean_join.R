# Add SES covariates and Ubranicity to the Quarter Buffer CA Data
library(tidycensus)
library(data.table)
library(readxl)
library(here)

# Getting CA's census data from ACS 2015-2019 ----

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

# Combine and convert to data.table
dt <- setDT(ca_data)

# Reshape to wide format
dt_wide <- dcast(dt, GEOID + NAME ~ variable, value.var = "estimate")

# Calculate percentages and rates
dt_wide[, `:=`(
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
final_census_dt <- dt_wide[, .(GEOID, NAME, 
                               pct_black, pct_hispanic, 
                               unemployment_rate,
                               pct_less_than_hs, pct_hs_grad, pct_some_college, 
                               pct_bachelors, pct_graduate,
                               median_hh_income)]

# Clean the ubranicity data and join it to the census data -----

# Load the .rda file
load(here("1-Data-Management","ICPSR_urbannicity_2010_tract.rda"))

# Check what loaded
ls()

# Save as .rds with clean name
saveRDS(da38606.0001, here("urban_tract_2010.rds"))
urban_tract_2010 <- readRDS(here("urban_tract_2010.rds"))
setDT(urban_tract_2010)

# Join the urbanicity table to the census table
covariate_dt <- final_census_dt[urban_tract_2010, on = .(GEOID = TRACT_FIPS10), nomatch = NULL]

# Join the covariates to the buffer data -----
CA_Quarter_Mile <- read_excel(here("1-Data-Management","Health_Jail_CA_QuarterMile.xlsx"))

# Clean the variable names
names(CA_Quarter_Mile) <- substring(names(CA_Quarter_Mile), 30)
cols <- grep("AddSpatialJoin", names(CA_Quarter_Mile), value = TRUE)
setnames(CA_Quarter_Mile, cols, substring(cols, 22))

# Join covariate_dt to CA_Quarter_Mile
CA_Quarter_Mile <- setDT(CA_Quarter_Mile)
CA_buffer_quartermile <- CA_Quarter_Mile[covariate_dt, on = .(TractFIPS = GEOID), nomatch = NULL]

# Create a Near_Jail variable in CA_buffer_quartermile
CA_buffer_quartermile[, Near_Jail := as.integer(Join_Count != 0)]

# Save the final data
fwrite(CA_buffer_quartermile, here("1-Data-Management","CA_buffer_quartermile_covariates.csv"))