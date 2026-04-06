# Getting CA census data from ACS 2015-2019
library(tidycensus)
library(data.table)
library(here)

census_api_key("4993dd94df7c543110db9cd61d73e8b7eb53116e", overwrite=TRUE, install = TRUE)
vars_2019 <- load_variables(2019, "acs5", cache = TRUE)

# View the entire dictionary
View(vars_2019)

# Define variables
# Fetch B tables
vars_b <- c(
  total_pop = "B02001_001",
  black_pop = "B02001_003",
  hispanic_pop = 	"B03003_003",
  labor_force = "B23025_002",
  unemployed = "B23025_005",
  median_hh_income = "B19013_001",
  median_age = "B01002A_001",
  
  
  # Health insurance
  total_for_insurance = "B27001_001",  # Total civilian noninstitutionalized population
  # Males - no insurance by age group
  m_unins_u6 = "B27001_005",
  m_unins_6_18 = "B27001_008",
  m_unins_19_25 = "B27001_011",
  m_unins_26_34 = "B27001_014",
  m_unins_35_44 = "B27001_017",
  m_unins_45_54 = "B27001_020",
  m_unins_55_64 = "B27001_023",
  m_unins_65_74 = "B27001_026",
  m_unins_75plus = "B27001_029",
  # Females - no insurance by age group
  f_unins_u6 = "B27001_033",
  f_unins_6_18 = "B27001_036",
  f_unins_19_25 = "B27001_039",
  f_unins_26_34 = "B27001_042",
  f_unins_35_44 = "B27001_045",
  f_unins_45_54 = "B27001_048",
  f_unins_55_64 = "B27001_051",
  f_unins_65_74 = "B27001_054",
  f_unins_75plus = "B27001_057"
)

ca_data_b <- get_acs(
  geography = "tract",
  variables = vars_b,
  state = "CA",
  year = 2019,
  survey = "acs5"
)

# Reshape
dt_wide <- dcast(setDT(ca_data_b), GEOID + NAME ~ variable, value.var = "estimate")

# Calculate percentages
dt_wide[, `:=`(
  # Sum all uninsured across age/sex
  total_uninsured = m_unins_u6 + m_unins_6_18 + m_unins_19_25 + m_unins_26_34 + 
    m_unins_35_44 + m_unins_45_54 + m_unins_55_64 + m_unins_65_74 + m_unins_75plus +
    f_unins_u6 + f_unins_6_18 + f_unins_19_25 + f_unins_26_34 + 
    f_unins_35_44 + f_unins_45_54 + f_unins_55_64 + f_unins_65_74 + f_unins_75plus,
  
  pct_black = (black_pop / total_pop) * 100,
  pct_hispanic = (hispanic_pop / total_pop) * 100,
  unemployment_rate = (unemployed / labor_force) * 100
)]

# Calculate percent uninsured
dt_wide[, pct_uninsured := (total_uninsured / total_for_insurance) * 100]

# Check results
head(dt_wide[, .(GEOID, total_for_insurance, total_uninsured, pct_uninsured)])

# Select final columns
final_census_dt <- dt_wide[, .(GEOID, NAME, total_pop, pct_black, pct_hispanic, unemployment_rate,
                               median_hh_income, pct_uninsured, median_age)]

# Join urbanicity data and population density data
load(here("1-Data-Management", "1-Dataset","ICPSR_urbannicity_2010_tract.rda"))
urban_tract_2010 <- setDT(da38606.0001)
urbannicity <- urban_tract_2010 [, .(RUCA_PRIMARY_2010, TRACT_FIPS10, POP_DENSITY)]
joined_dt <- final_census_dt[urbannicity, on = .(GEOID = TRACT_FIPS10), nomatch = NULL]


# Create quartiles for urban core tracts only
joined_dt[, quintile := cut(POP_DENSITY,
                          breaks = quantile(POP_DENSITY, 
                                            probs = c(0, 0.20, 0.40, 0.60, 0.80, 1),
                                            na.rm = TRUE),
                          labels = c("Q1", "Q2", "Q3", "Q4", "Q5"),
                          include.lowest = TRUE)]

# Save final data
fwrite(joined_dt, here("1-Data-Management/1-Dataset/","CA_SES.csv"))
