library(readr)
library(data.table)
CA_jail_2015_2017_rate_capacity_updated <- as.data.table(read_csv("1-Data-Management/1-Dataset/CA_jail_2015_2017_rate_capacity_updated.csv"))

# Assign "large" as size classification for rated capacity ≥ 250 
CA_jail_2015_2017_rate_capacity_updated[, size_class := as.character(size_class)]
CA_jail_2015_2017_rate_capacity_updated[rate_capacity_2013 >= 250 & rate_capacity_2019 >= 250,
                                        size_class := "large"]
CA_jail_2015_2017_rate_capacity_updated[is.na(rate_capacity_2013) & rate_capacity_2019 >= 250,
                                        size_class := "large"]
CA_jail_2015_2017_rate_capacity_updated[rate_capacity_2013 >= 250 & is.na(rate_capacity_2019),
                                        size_class := "large"]
CA_jail_2015_2017_rate_capacity_updated[rate_capacity_manual >= 250,
                                        size_class := "large"]

# Assign "small" as size classification for rated capacity < 250
CA_jail_2015_2017_rate_capacity_updated[rate_capacity_2013 < 250 & rate_capacity_2019 < 250,
                                        size_class := "small"]
CA_jail_2015_2017_rate_capacity_updated[is.na(rate_capacity_2013) & rate_capacity_2019 < 250,
                                        size_class := "small"]
CA_jail_2015_2017_rate_capacity_updated[rate_capacity_2013 < 250 & is.na(rate_capacity_2019),
                                        size_class := "small"]
CA_jail_2015_2017_rate_capacity_updated[rate_capacity_manual < 250,
                                        size_class := "small"]

# For the rows that have NA as class_size, calculate the mean for both years as the rate capacity
CA_jail_2015_2017_rate_capacity_updated[is.na(size_class),
                                        size_class := ifelse((rate_capacity_2013 + rate_capacity_2019)/2 >= 250, "large", "small")]

fwrite(CA_jail_2015_2017_rate_capacity_updated, "1-Data-Management/1-Dataset/CA_jail_2015_2017_capacity_classified.csv")

#Filter to large county jails only
CA_large_county_jail_2015_2017 <- CA_jail_2015_2017_rate_capacity_updated[size_class == "large" & type == "County"]
fwrite(CA_large_county_jail_2015_2017, "1-Data-Management/1-Dataset/CA_large_county_jail_2015_2017.csv")

# Excluding federal jails and city jails
CA_county_jail_only_2015_2017 <- CA_jail_2015_2017_rate_capacity_updated[type == "County"]
fwrite(CA_county_jail_only_2015_2017, "1-Data-Management/1-Dataset/CA_county_jail_only_2015_2017.csv")
