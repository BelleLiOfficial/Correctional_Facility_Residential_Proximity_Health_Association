library(readxl)
library(data.table)

Jail_Buffer_Half  <- read_excel("1-Data-Management/1-Dataset/Jail_Buffer_Half_SpatialJoin_TableToExcel.xlsx")
Jail_Buffer_One   <- read_excel("1-Data-Management/1-Dataset/Jail_Buffer_One_SpatialJoin_TableToExcel.xlsx")
Jail_Buffer_Two    <- read_excel("1-Data-Management/1-Dataset/Jail_Buffer_Two_SpatialJoin_TableToExcel.xlsx")
Jail_Buffer_Five   <- read_excel("1-Data-Management/1-Dataset/Jail_Buffer_Five_SpatialJoin_TableToExcel.xlsx")
Prison_Buffer_Two <- read_excel("1-Data-Management/1-Dataset/Prison_Buffer_Two_SpatialJoinn_TableToExcel.xlsx")
Prison_Buffer_Five <- read_excel("1-Data-Management/1-Dataset/Prison_Buffer_Five_SpatialJoinn_TableToExcel.xlsx")

# Find all data.frames and convert in place
df_names <- Filter(function(x) is.data.frame(get(x)), ls())

for (nm in df_names) {
  setDT(get(nm))
}

# Verify
sapply(df_names, function(nm) is.data.table(get(nm)))

# Add near_jail and near_prison colunms
Jail_Buffer_Half[,  near_jail_half  := ifelse(Join_Count != 0, 1, 0)]
Jail_Buffer_One[, near_jail_one   := ifelse(Join_Count != 0, 1, 0)]
Jail_Buffer_Two[, near_jail_two   := ifelse(Join_Count != 0, 1, 0)]
Jail_Buffer_Five[, near_jail_five   := ifelse(Join_Count != 0, 1, 0)]
Prison_Buffer_Two[, near_prison_two := ifelse(Join_Count != 0, 1, 0)]
Prison_Buffer_Five[,near_prison_five := ifelse(Join_Count != 0, 1, 0)]

# Contian only the TractFIPs and near_jail/near prison colunms
Jail_Buffer_Half   <- Jail_Buffer_Half[,   .(TractFIPS, near_jail_half)]
Jail_Buffer_One    <- Jail_Buffer_One[,    .(TractFIPS, near_jail_one)]
Jail_Buffer_Two    <- Jail_Buffer_Two[,    .(TractFIPS, near_jail_two)]
Jail_Buffer_Five    <- Jail_Buffer_Five[,    .(TractFIPS, near_jail_five)]
Prison_Buffer_Two  <- Prison_Buffer_Two[,  .(TractFIPS, near_prison_two)]
Prison_Buffer_Five <- Prison_Buffer_Five[, .(TractFIPS, near_prison_five)]

# Merging these into the CA_health_jail_buffer_covariates.csv and CA_health_prison_buffer_covariates.csv
CA_health_jail_buffer_covariates <- read_csv("1-Data-Management/1-Dataset/CA_health_jail_buffer_covariates.csv")
CA_health_prison_buffer_covariates <- read_csv("1-Data-Management/1-Dataset/CA_health_prison_buffer_covariates.csv")
CA_health_jail_buffer_covariates <- Jail_Buffer_Half[Jail_Buffer_One, on = "TractFIPS"][Jail_Buffer_Two, on = "TractFIPS"][Jail_Buffer_Five, on = "TractFIPS"]x[CA_health_jail_buffer_covariates, on = "TractFIPS"]
CA_health_prison_buffer_covariates <- Prison_Buffer_Two[Prison_Buffer_Five, on = "TractFIPS"][CA_health_prison_buffer_covariates, on = "TractFIPS"]

# Save the merged csv
fwrite(CA_health_jail_buffer_covariates,   "1-Data-Management/1-Dataset/CA_health_jail_buffer_covariates.csv")
fwrite(CA_health_prison_buffer_covariates, "1-Data-Management/1-Dataset/CA_health_prison_buffer_covariates.csv")
