# CA Census Tract PM2.5 Extraction 

library(data.table)
library(sf)
#install.packages("raster")
library(raster)
#install.packages("exactextractr")
library(exactextractr)
#install.packages("ncdf4")
library(ncdf4)
library(here)

# Converts your NetCDF file into a format R can work with
raster("1-Data-Management/1-Dataset/V5NA05.HybridPM25.xNorthAmerica.2019001-2019364.nc")

# Load PM2.5 raster
pm25_raster <- raster("1-Data-Management/1-Dataset/V5NA05.HybridPM25.xNorthAmerica.2019001-2019364.nc", 
                      varname = "GWRPM25")

# Load census tracts
tracts <- st_read("1-Data-Management/1-Dataset/tl_2019_06_tract /tl_2019_06_tract.shp")

# Check the Coordinate Reference System for pm25_raster and shapefile
st_crs(tracts)
st_crs(pm25_raster)

# Convert pm25_raster to AD83  system
pm25_raster_nad83 <- projectRaster(pm25_raster, crs = st_crs(tracts)$wkt)

# Extract mean PM2.5 (can also do 'median', 'stdev', etc.)
tracts$pm25_mean <- exact_extract(pm25_raster, tracts, 'mean')

# Convert to data.table and save
dt <- as.data.table(st_drop_geometry(tracts))
fwrite(dt[, .(GEOID, pm25_mean)], "ca_tracts_pm25_2019.csv")

---
  
  ## Key Considerations for Your Research
  
  ### 1. Which PM2.5 Metric to Use?
  
  **For regression models:**
  - **Primary:** `pm25_mean` (recommended for comparability with other studies)
- **Alternative:** `pm25_median` (less sensitive to outliers)
- **Consider adding:** `pm25_std` (captures within-tract variability)

**Comparison with your current covariates:**
  - CalEnviroScreen 4.0: Uses annual average PM2.5 (similar to this)
- EPA AirToxScreen: Diesel PM ambient concentration (different pollutant)
- This dataset: Total PM2.5 from all sources (broader measure)

### 2. Handling Tracts with Missing Data

Some tracts (especially coastal or small ones) may have NaN values:
  
  ```python
# Check for missing values
print(f"Missing PM2.5: {tracts['pm25_mean'].isna().sum()} tracts")

# Option A: Drop tracts with missing PM2.5
tracts_clean = tracts[tracts['pm25_mean'].notna()]

# Option B: Use nearest neighbor imputation (if few missing)
from sklearn.impute import KNNImputer
# ... impute based on neighboring tracts

# Option C: Use centroid method as fallback for missing tracts
```

### 3. Spatial Resolution Match

- **NetCDF resolution:** 0.01° (~1.1 km grid cells)
- **Census tracts:** Variable size (urban tracts smaller, rural larger)
- **Implication:** Urban tracts may contain 1-5 grid cells, rural tracts 10-50+ cells
- **Zonal statistics captures this variation better than centroids**
  
  ### 4. Integration with Your Current Analysis
  
  ```r
# Your existing data.table workflow
dt_ca <- fread("california_facility_proximity_data.csv")
dt_pm25 <- fread("ca_tracts_pm25_2019.csv")

# Merge PM2.5 data
dt_ca <- merge(dt_ca, dt_pm25, by = "GEOID", all.x = TRUE)

# Add to multivariable model
lm_model <- lm(asthma_rate ~ 
                 jail_proximity_0.5mi + 
                 prison_proximity_0.5mi + 
                 diesel_pm_airscreen +
                 pm25_mean +           # Add this
                 pct_poverty + 
                 pct_hispanic +
                 population_density,
               data = dt_ca)
```

### 5. Year Matching Consideration

- **This PM2.5 data:** 2019 annual average
- **Your asthma data:** Check what year(s) you have
- **AirToxScreen data:** 2019 (good match!)
- **CalEnviroScreen 4.0:** Compiled 2017-2019 (close match)

**If you need other years:** van Donkelaar dataset has 1998-2020 available

---
  
  ## Data Quality Checks
  
  ```python
# 1. Check PM2.5 range (should be 0-50 µg/m³ for most US areas)
print(f"Min: {tracts['pm25_mean'].min():.2f}")
print(f"Max: {tracts['pm25_mean'].max():.2f}")
print(f"Mean: {tracts['pm25_mean'].mean():.2f}")

# 2. Compare with EPA monitor data (if available)
# EPA annual PM2.5 standard: 12 µg/m³ (2024: 9 µg/m³)

# 3. Spatial patterns check
import matplotlib.pyplot as plt
tracts.plot(column='pm25_mean', cmap='YlOrRd', legend=True)
plt.title("Census Tract PM2.5 (2019)")
plt.savefig("pm25_map_check.png", dpi=300, bbox_inches='tight')
```

---
  
  ## File Requirements
  
  **Input files needed:**
  1. NetCDF file: `V5NA05_HybridPM25_xNorthAmerica_2019001-2019364.nc` ✓ (you have this)
2. Census tract shapefiles for CA, MO, TN (get from Census TIGER/Line)
3. Your existing tract-level datasets with GEOID

**Python packages needed:**
  ```bash
pip install xarray netCDF4 geopandas rasterstats rasterio --break-system-packages
```

**R packages needed:**
  ```r
install.packages(c("sf", "raster", "ncdf4", "exactextractr", "data.table"))
```

---
  
  ## Expected Output
  
  CSV with columns:
  - `GEOID`: 11-digit census tract identifier
- `pm25_mean`: Mean PM2.5 concentration (µg/m³)
- `pm25_median`: Median PM2.5 (optional)
- `pm25_std`: Standard deviation (optional)

**Example:**
  ```
GEOID,pm25_mean,pm25_median,pm25_std
06001400100,8.45,8.42,0.23
06001400200,9.12,9.08,0.31
...
```

---
  
  ## Processing Time Estimates
  
  **Per state:**
  - California (~8,000 tracts): ~5-10 minutes
- Missouri (~1,400 tracts): ~2-3 minutes
- Tennessee (~1,500 tracts): ~2-3 minutes

**Total:** ~15-20 minutes for all three states

---
  
  ## Troubleshooting
  
  **Error: "Memory error" or "Killed"**
  - Process one state at a time
- Use `chunks` parameter in xarray: `ds = xr.open_dataset(..., chunks={'lat': 1000})`

**Error: "CRS mismatch"**
  - Ensure tracts are in EPSG:4326: `tracts = tracts.to_crs(epsg=4326)`

**Values seem too high/low:**
  - Check units (should be µg/m³)
- Verify you're using GWRPM25 variable
- Compare against known values for your area

---

## Questions to Consider

1. **Will you use this as a covariate or do sensitivity analysis?**
   - Covariate: Include in main model
   - Sensitivity: Compare models with/without this PM2.5 measure

2. **Do you want total PM2.5 or diesel PM specifically?**
   - This dataset: Total PM2.5 (all sources)
   - AirToxScreen: Diesel PM only
   - Both together: Can capture total burden vs. traffic-specific

3. **How will you handle high correlation with diesel PM?**
   - Check correlation: `cor(dt$pm25_mean, dt$diesel_pm_airscreen)`
   - If r > 0.8: May want to use one or create composite measure
   - If r < 0.6: Both capture different aspects, keep separate

---

**Full script:** `/home/claude/extract_pm25_by_tract.py`

Let me know if you need help processing any specific state or have questions!