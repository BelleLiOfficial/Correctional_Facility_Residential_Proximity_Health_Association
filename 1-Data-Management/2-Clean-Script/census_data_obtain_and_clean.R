# Getting CA census data from ACS 2013-2017
library(tidycensus)
library(data.table)
library(here)

census_api_key("4993dd94df7c543110db9cd61d73e8b7eb53116e", overwrite=TRUE, install = TRUE)

# Load variables for 2017 (2013-2017 5-year estimates)
vars_2017 <- load_variables(2017, "acs5", cache = TRUE)

# View the entire dictionary
View(vars_2017)

# Define variables
vars_b <- c(
  total_pop = "B02001_001",
  black_pop = "B02001_003",
  hispanic_pop = "B03003_003",
  labor_force = "B23025_002",
  unemployed = "B23025_005",
  median_hh_income = "B19013_001",
  median_age = "B01002A_001",
  quarter_group_pop = "B26001_001",
  all_house_unit = "B25034_001",
  house_unit_pre1939 = "B25034_011",
  house_unit_pre1949 = "B25034_010",
  house_unit_pre1959 = "B25034_009",
  
  # Health insurance - total population by age/sex
  m_19_25 = "B27001_009",
  m_26_34 = "B27001_012",
  m_35_44 = "B27001_015",
  m_45_54 = "B27001_018",
  m_55_64 = "B27001_021",
  f_19_25 = "B27001_037",
  f_26_34 = "B27001_040",
  f_35_44 = "B27001_043",
  f_45_54 = "B27001_046",
  f_55_64 = "B27001_049",
  
  # Males - no insurance by age group
  m_unins_19_25 = "B27001_011",
  m_unins_26_34 = "B27001_014",
  m_unins_35_44 = "B27001_017",
  m_unins_45_54 = "B27001_020",
  m_unins_55_64 = "B27001_023",
  
  # Females - no insurance by age group
  f_unins_19_25 = "B27001_039",
  f_unins_26_34 = "B27001_042",
  f_unins_35_44 = "B27001_045",
  f_unins_45_54 = "B27001_048",
  f_unins_55_64 = "B27001_051"
)

# Fetch data for 2017 (2013-2017 5-year estimates)
ca_data_b <- get_acs(
  geography = "tract",
  variables = vars_b,
  state = "CA",
  year = 2017,  
  survey = "acs5"
)

# Reshape
dt_wide <- dcast(setDT(ca_data_b), GEOID + NAME ~ variable, value.var = "estimate")

# Calculate percentages
dt_wide[, `:=`(
  # Sum all uninsured across age/sex
  total_uninsured = m_unins_19_25 + m_unins_26_34 + m_unins_35_44 + m_unins_45_54 + m_unins_55_64 + 
    f_unins_19_25 + f_unins_26_34 + f_unins_35_44 + f_unins_45_54 + f_unins_55_64,
  
  # Sum total population 19-64 (FIXED: added m_45_54 and f_45_54)
  total_pop_19_64 = m_19_25 + m_26_34 + m_35_44 + m_45_54 + m_55_64 + 
    f_19_25 + f_26_34 + f_35_44 + f_45_54 + f_55_64,   
  
  pct_black = (black_pop / total_pop) * 100,
  pct_hispanic = (hispanic_pop / total_pop) * 100,
  pct_unemployment = (unemployed / labor_force) * 100,
  quarter_group_rate = (quarter_group_pop / total_pop), 
  pct_old_house = ((house_unit_pre1939 + house_unit_pre1949 + house_unit_pre1959)/all_house_unit) * 100
)]

# Calculate percent uninsured
dt_wide[, pct_uninsured := (total_uninsured / total_pop_19_64) * 100]

# Check results
head(dt_wide[, .(GEOID, total_pop_19_64, total_uninsured, pct_uninsured)])

# Select final columns
final_census_dt <- dt_wide[, .(GEOID, NAME, total_pop, pct_black, pct_hispanic, pct_unemployment,
                               median_hh_income, pct_uninsured, median_age, quarter_group_rate, pct_old_house)]

# Join urbanicity data and population density data
load(here("1-Data-Management", "1-Dataset","ICPSR_urbannicity_2010_tract.rda"))
urban_tract_2010 <- setDT(da38606.0001)
urbannicity <- urban_tract_2010[, .(RUCA_PRIMARY_2010, TRACT_FIPS10, POP_DENSITY)]
joined_dt <- final_census_dt[urbannicity, on = .(GEOID = TRACT_FIPS10), nomatch = NULL]

# Create quintiles for population density
joined_dt[, quintile := cut(POP_DENSITY,
                            breaks = quantile(POP_DENSITY, 
                                              probs = c(0, 0.20, 0.40, 0.60, 0.80, 1),
                                              na.rm = TRUE),
                            labels = c("Q1", "Q2", "Q3", "Q4", "Q5"),
                            include.lowest = TRUE)]

# Save final data
fwrite(joined_dt, here("1-Data-Management/1-Dataset/","CA_SES.csv"))
