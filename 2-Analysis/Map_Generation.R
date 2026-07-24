# Create a CA map with all county jails and state prisons + asthma ED visit rate at each census tract

library(data.table)
library(sf)
library(ggplot2)
library(tigris)
library(here)
library(ggnewscale)

options(tigris_use_cache = TRUE)

# ── Load data ────────────────────────────────────────────────────────────────

jails   <- fread("1-Data-Management/1-Dataset/jails_lat_lon.csv")
prisons <- fread("1-Data-Management/1-Dataset/prisons_lat_lon.csv")

jails[,   facility_type := "County Jail"]
prisons[, facility_type := "State Prison"]

facilities <- rbindlist(list(jails, prisons), fill = TRUE)

asthma <- fread("1-Data-Management/1-Dataset/asthma_enviro.csv")

# Pad GEOID back to 11 characters with leading zero
asthma[, GEOID := sprintf("%011.0f", as.numeric(GEOID))]

# Convert to sf
facilities_sf <- st_as_sf(facilities, coords = c("POINT_X", "POINT_Y"), crs = 4326)

# ── Basemap ───────────────────────────────────────────────────────────────────

ca_state    <- states(cb = TRUE)
ca_state    <- ca_state[ca_state$STUSPS == "CA", ]
ca_state    <- st_transform(ca_state, 4326)

# ── Get CA census tracts from tigris and merge ────────────────────────────────

ca_tracts <- tracts(state = "CA", cb = TRUE, year = 2019)
ca_tracts <- st_transform(ca_tracts, 4326)

# Merge asthma data onto tracts
ca_tracts <- merge(ca_tracts, asthma, by = "GEOID", all.x = TRUE)

# ── Map ───────────────────────────────────────────────────────────────────────

ggplot() +
  # Choropleth tract layer
  geom_sf(
    data = ca_tracts,
    aes(fill = asthma_ed_visit),
    color = NA
  ) +
  scale_fill_gradientn(
    colors   = c("lightyellow", "orangered1", "red3"),
    na.value = "grey90",
    name     = "Asthma ED Visit Rate",
    limits   = c(0, 200),
    oob      = scales::squish
  ) +
  # Reset fill scale before facility layers
  ggnewscale::new_scale_fill() +
  # State border
  geom_sf(data = ca_state, fill = NA, color = "grey30", linewidth = 0.5) +
  # Facility ring layer
  geom_point(
    data = facilities_coords,
    aes(x = X, y = Y, shape = facility_type),
    color = "black",
    fill = NA, size = 2.2, stroke = 0.75
  ) +
  scale_shape_manual(
    values = c("County Jail" = 21, "State Prison" = 24),
    name = NULL
  ) +
  coord_sf(crs = 4326) +
  theme_void() +
  theme(
    plot.title       = element_text(face = "bold", size = 13, hjust = 0.5, margin = margin(b = 6)),
    legend.position  = "right",
    
    # Legend text & title
    legend.text      = element_text(size = 11),       
    legend.title     = element_text(size = 11),
    
    # Make the legend keys physically larger
    legend.key.size  = unit(0.6, "cm"),                
    legend.key.width = unit(0.6, "cm"),                
    
    # Space between legend items
    legend.spacing.y = unit(0.3, "cm"),
  )

ggsave("3-Figures/ca_facilities_asthma_map.png",
       width = 8, height = 8,   
       dpi = 300)