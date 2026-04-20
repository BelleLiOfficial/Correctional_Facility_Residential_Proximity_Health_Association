# Figure out the jails that opened or closed during 2013 and 2019
library(here)
library(data.table)
library(readr)

jail_census_2019 <- as.data.table(read_csv("1-Data-Management/1-Dataset/jail_census_2019.csv"))
load(here("1-Data-Management/1-Dataset/Jail Census 2013.rda"))
jail_census_2013 <- as.data.table(da36128.0001)

# Filter to only CA jails
CA_jail_census_2019 <- jail_census_2019[FACSTATE == "CA"]
CA_jail_census_2013 <- jail_census_2013[grepl("^05", jail_census_2013$FACID), ]

# Aggregate 2013 facilities by JURISID
jails_2013 <- CA_jail_census_2013[, .(
  facilities_2013 = paste(unique(trimws(NAME)), collapse = " | "),
  n_facilities_2013 = uniqueN(NAME)
), by = JURISID]

# Aggregate 2019 facilities by JURISID
jails_2019 <- CA_jail_census_2019[, .(
  facilities_2019 = paste(unique(trimws(FACNAME)), collapse = " | "),
  n_facilities_2019 = uniqueN(FACNAME)
), by = JURISID]

# Merge (each JURISID appears only once)
comparison <- merge(jails_2013, jails_2019, by = "JURISID", all = TRUE)

# Save
fwrite(comparison, "1-Data-Management/1-Dataset/jail_comparison_clean.csv")

# Figure out the jails that opened or closed during 2013 and 2019
library(here)
library(data.table)
library(readr)

jail_census_2019 <- as.data.table(read_csv("1-Data-Management/1-Dataset/jail_census_2019.csv"))
load(here("1-Data-Management/1-Dataset/Jail Census 2013.rda"))
jail_census_2013 <- as.data.table(da36128.0001)

# Filter to only CA jails
CA_jail_census_2019 <- jail_census_2019[FACSTATE == "CA"]
CA_jail_census_2013 <- jail_census_2013[grepl("^05", jail_census_2013$FACID), ]

# Aggregate 2013 facilities by JURISID
jails_2013 <- CA_jail_census_2013[, .(
  facilities_2013 = paste(unique(trimws(NAME)), collapse = " | "),
  n_facilities_2013 = uniqueN(NAME)
), by = JURISID]

# Aggregate 2019 facilities by JURISID
jails_2019 <- CA_jail_census_2019[, .(
  facilities_2019 = paste(unique(trimws(FACNAME)), collapse = " | "),
  n_facilities_2019 = uniqueN(FACNAME)
), by = JURISID]

# Merge (each JURISID appears only once)
comparison <- merge(jails_2013, jails_2019, by = "JURISID", all = TRUE)

# Save
fwrite(comparison, "1-Data-Management/1-Dataset/jail_comparison_clean.csv")