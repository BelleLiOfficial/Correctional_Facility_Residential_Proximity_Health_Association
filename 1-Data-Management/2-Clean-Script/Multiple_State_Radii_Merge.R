library(readxl)
library(data.table)

states <- c("CA") 

for (state in states) {
  
  files <- c("jail_buffer_half", "jail_buffer_one", "jail_buffer_two",
             "prison_buffer_half", "prison_buffer_one", "prison_buffer_two")
  
  dt_list <- lapply(files, function(f) {
    path <- sprintf("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/%s_%s_SpatialJoin_TableToExcel.xlsx", 
                    state, f)
    dt <- setDT(read_excel(path))
    
    # Remove "buffer_" from the column name
    col_name <- paste0("near_", gsub("buffer_", "", f))
    dt[, (col_name) := ifelse(Join_Count != 0, 1, 0)]
    dt[, c("GEOID", col_name), with = FALSE]  
  })
  
  combined <- Reduce(function(x, y) merge(x, y, by = "GEOID", all = TRUE), dt_list)
  fwrite(combined, sprintf("1-Data-Management/1-Dataset/TIGER_Shapefiles_Based/%s_tracts_near_jail+prison.csv", state))
}

# Basic descriptive data on tract number and percentage classfied as near facilities

# Read all state files and add state identifier
states <- c("CA")
combined <- rbindlist(lapply(states, function(s) {
  dt <- fread(sprintf("1-Data-Management/1-Dataset/%s_tracts_near_jail+prison.csv", s))
  dt[, state := s]  # Add state column
  dt
}))

proximity_vars <- c("near_jail_half", "near_jail_one", "near_jail_two",
                    "near_prison_half", "near_prison_one", "near_prison_two")

# Create summary for each state
summary_stats <- rbindlist(lapply(states, function(s) {
  state_data <- combined[state == s]
  n_tracts <- nrow(state_data)
  
  data.table(
    State = s,
    Total_Tracts = n_tracts,
    Variable = proximity_vars,
    Count = sapply(proximity_vars, function(v) sum(state_data[[v]], na.rm = TRUE)),
    Percentage = sapply(proximity_vars, function(v) 
      round(100 * sum(state_data[[v]], na.rm = TRUE) / n_tracts, 2))
  )
}))

print(summary_stats)