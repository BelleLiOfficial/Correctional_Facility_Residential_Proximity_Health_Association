library(readxl)
library(data.table)

Jail_Buffer_Half   <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/State_Prisons_County_Jails/Jails_Buffer_half_SpatialJoin_TableToExcel.xlsx")
Jail_Buffer_One    <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/State_Prisons_County_Jails/Jails_Buffer_one_SpatialJoin_TableToExcel.xlsx")
Jail_Buffer_Two    <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/State_Prisons_County_Jails/Jails_Buffer_two_SpatialJoin_TableToExcel.xlsx")
Prison_Buffer_Half <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/State_Prisons_County_Jails/Prisons_Buffer_half_SpatialJoin_TableToExcel.xlsx")
Prison_Buffer_One  <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/State_Prisons_County_Jails/Prisons_Buffer_one_SpatialJoin_TableToExcel.xlsx")
Prison_Buffer_Two  <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/State_Prisons_County_Jails/Prisons_Buffer_two_SpatialJoin_TableToExcel.xlsx")

# Find all data.frames and convert in place
df_names <- Filter(function(x) is.data.frame(get(x)), ls())

for (nm in df_names) {
  setDT(get(nm))
}

# Verify
sapply(df_names, function(nm) is.data.table(get(nm)))

# Add near_jail and near_prison colunms
Jail_Buffer_Half[,  near_jail_half := ifelse(N_Facility != 0, 1, 0)]
Jail_Buffer_One[, near_jail_one := ifelse(N_Facility != 0, 1, 0)]
Jail_Buffer_Two[, near_jail_two := ifelse(N_Facility != 0, 1, 0)]
Prison_Buffer_Half[, near_prison_half := ifelse(N_Facility != 0, 1, 0)]
Prison_Buffer_One[, near_prison_one := ifelse(N_Facility != 0, 1, 0)]
Prison_Buffer_Two[, near_prison_two := ifelse(N_Facility != 0, 1, 0)]

# Keep only the GEOID and near_jail/near prison colunms
Jail_Buffer_Half   <- Jail_Buffer_Half[, .(GEOID, near_jail_half)]
Jail_Buffer_One    <- Jail_Buffer_One[, .(GEOID, near_jail_one)]
Jail_Buffer_Two    <- Jail_Buffer_Two[, .(GEOID, near_jail_two)]
Prison_Buffer_Half <- Prison_Buffer_Half[, .(GEOID, near_prison_half)]
Prison_Buffer_One  <- Prison_Buffer_One[, .(GEOID, near_prison_one)]
Prison_Buffer_Two  <- Prison_Buffer_Two[, .(GEOID, near_prison_two)]

# List of all data.tables
dt_list <- list(Jail_Buffer_Half, Jail_Buffer_One, Jail_Buffer_Two, Prison_Buffer_Half, Prison_Buffer_One, Prison_Buffer_Two)

# Merge all by common key
combined <- Reduce(
  function(x, y) merge(x, y, by = "GEOID", all = TRUE),
  dt_list
)

# Save the merged csv
fwrite(combined ,"1-Data-Management/1-Dataset/CA_tracts_near_jail+prison.csv")

