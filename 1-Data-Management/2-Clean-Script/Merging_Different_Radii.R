library(readxl)
library(data.table)

Jail_Buffer_Half   <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_Tract_2010_Jail_Buffer_Half_TableToExcel.xlsx")
Jail_Buffer_One    <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_Tract_2010_Jail_Buffer_One_TableToExcel.xlsx")
Jail_Buffer_Two    <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_Tract_2010_Jail_Buffer_Two_TableToExcel.xlsx")
Prison_Buffer_Half <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_Tract_2010_Prison_Buffer_Half_TableToExcel.xlsx")
Prison_Buffer_One  <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_Tract_2010_Prison_Buffer_One_TableToExcel.xlsx")
Prison_Buffer_Two  <- read_excel("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/CA_Tract_2010_Prison_Buffer_Two_TableToExcel.xlsx")

# Find all data.frames and convert in place
df_names <- Filter(function(x) is.data.frame(get(x)), ls())

for (nm in df_names) {
  setDT(get(nm))
}

# Verify
sapply(df_names, function(nm) is.data.table(get(nm)))

# Add near_jail and near_prison colunms
Jail_Buffer_Half[,  near_jail_half := ifelse(Join_Count != 0, 1, 0)]
Jail_Buffer_One[, near_jail_one := ifelse(Join_Count != 0, 1, 0)]
Jail_Buffer_Two[, near_jail_two := ifelse(Join_Count != 0, 1, 0)]
Prison_Buffer_Half[, near_prison_half := ifelse(Join_Count != 0, 1, 0)]
Prison_Buffer_One[, near_prison_one := ifelse(Join_Count != 0, 1, 0)]
Prison_Buffer_Two[, near_prison_two := ifelse(Join_Count != 0, 1, 0)]

# Keep only the GEOID10 and near_jail/near prison colunms
Jail_Buffer_Half   <- Jail_Buffer_Half[, .(GEOID10, near_jail_half)]
Jail_Buffer_One    <- Jail_Buffer_One[, .(GEOID10, near_jail_one)]
Jail_Buffer_Two    <- Jail_Buffer_Two[, .(GEOID10, near_jail_two)]
Prison_Buffer_Half <- Prison_Buffer_Half[, .(GEOID10, near_prison_half)]
Prison_Buffer_One  <- Prison_Buffer_One[, .(GEOID10, near_prison_one)]
Prison_Buffer_Two  <- Prison_Buffer_Two[, .(GEOID10, near_prison_two)]

# List of all data.tables
dt_list <- list(Jail_Buffer_Half, Jail_Buffer_One, Jail_Buffer_Two, Prison_Buffer_Half, Prison_Buffer_One, Prison_Buffer_Two)

# Merge all by common key
combined <- Reduce(
  function(x, y) merge(x, y, by = "GEOID10", all = TRUE),
  dt_list
)

# Save the merged csv
fwrite(combined ,"1-Data-Management/1-Dataset/CA_tracts_near_jail+prison.csv")

