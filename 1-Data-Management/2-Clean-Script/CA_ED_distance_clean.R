# ED distance data cleaning
library(readxl)
library(data.table)
ED_distance_raw <- read_excel("1-Data-Management/1-Dataset/tract_centroid_XYTab_Project_TableToExcel.xlsx")
setDT(ED_distance_raw)
ED_distance <- ED_distance_raw[, .(GEOID,NEAR_DIST)]

fwrite(ED_distance, here("1-Data-Management/1-Dataset/","CA_ED_distance.csv"))
