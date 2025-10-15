# Databricks notebook source
# MAGIC %md
# MAGIC ### CONVERT .NC NMME FILE TO TABLE

# COMMAND ----------

# MAGIC %md
# MAGIC ###BASIC INFORMATION
# MAGIC This notebook:
# MAGIC
# MAGIC Ingests a .nc file downloaded from http://weather.ou.edu/~kpegion/nmme/forecasts/data/ saved in the nmme_data volume for the project
# MAGIC Clips the .nc file to the ROI
# MAGIC Creates a dataframe for each xy point 
# MAGIC Saves the table as delta table in Catalog
# MAGIC
# MAGIC Input:
# MAGIC a vector shapefile
# MAGIC a raster of NMME data
# MAGIC
# MAGIC Output:
# MAGIC Delta Table
# MAGIC Variables: X, Y, layer (model), values (daily anomaly), year, month, anomaly_mmpermonth
# MAGIC
# MAGIC
# MAGIC LAST UPDATED AUGUST 21, 2025
# MAGIC Notebook was developed by E. Menzies Pluer and K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC ### SET UP NOTEBOOK

# COMMAND ----------

R_LIB_PATH_MOUNTED <- '/Volumes/packages/r-packages/r/'
# Add the library to the search path at the start
.libPaths(c(.libPaths(), R_LIB_PATH_MOUNTED))

#install
install.packages("dplyr")
install.packages('sparklyr')
# load libraries
library(terra)
library(dplyr)
library(sparklyr)
library(lubridate)
# create spark connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

project.number =  XX #e.g. 34
roi = 'yyyyy' # e.g. 'Lesotho'
month = 'zzzz' #e.g. 'July'

# COMMAND ----------

# Import NetCDF files
raster_nc <- terra::rast(paste("/Volumes/projects/", project_number, "_", roi, "/nmme_data/", "[FILL_IN_FORECAST.nc FILE"))
crs(raster_nc)<- "EPSG:4326"

# COMMAND ----------

raster_proj <- project(raster_nc, "EPSG:4326")

# COMMAND ----------

#Import Vector File to clip
shp_vect <- vect("/Volumes/projects/", project_number, "_", roi,"shapefiles/", "[FILL IN SHAPEFILE].shp")
#project polygon 
vect_proj <- project(shp_vect,"EPSG:4326")


# COMMAND ----------

#compare the two files to confirm projections and make sure everything is as expected
raster_proj

# COMMAND ----------

vect_proj

# COMMAND ----------

vect_agg <- aggregate(vect_proj)

# COMMAND ----------

#crop the raster NMME data to the polygons
raster_clip <- crop(raster_nc, vect_agg, snap = 'out', mask = TRUE)

# COMMAND ----------

#convert it to a dataframe
raster_df <- terra::as.data.frame(raster_clip, xy = TRUE, wide = FALSE, time = TRUE)

# COMMAND ----------

#name it and add a year and a month column
raster_df <- raster_df %>%
  mutate(year = year(time), 
        month = month(time), 
        anomaly_mmpermonth = ifelse(month %in% c(4, 6, 9, 11), values * 30,
                              ifelse(month == 2, values * 28, values * 31)))

# COMMAND ----------

head(raster_df)

# COMMAND ----------

# Save table with xy points labeled 
df_spark <- sparklyr::copy_to(sc, raster_df, "df_spark", overwrite = TRUE) 
#create spark table
table.name = paste("projects.", project_number, "_", roi, ".", month, "NMME")
# Save
sparklyr::spark_write_table(df_spark,
                  name = table.name,
                  mode = 'overwrite')
