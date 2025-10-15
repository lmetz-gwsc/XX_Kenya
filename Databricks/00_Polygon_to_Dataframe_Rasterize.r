# Databricks notebook source
# MAGIC %md
# MAGIC # CONVERT VECTOR TO TABLE

# COMMAND ----------

# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC
# MAGIC This notebook:
# MAGIC 1. Ingests a vector file
# MAGIC 2. Rasterizes that file based on a CMIP raster
# MAGIC 3. Creates a dataframe where each xy point is labeled according to vector
# MAGIC 4. Saves the table as delta table in Catalog
# MAGIC
# MAGIC Input: 
# MAGIC - a vector shapefile
# MAGIC - a raster of the region of interest
# MAGIC
# MAGIC Output: 
# MAGIC - Delta Table
# MAGIC - Variables: X, Y, Classification
# MAGIC
# MAGIC <p>Compute Cluster:
# MAGIC <br>This notebook uses the package 'terra' which should be an installed library on your cluster. Note: This cluster can be slightly larger than the smaller ones used for other calculations. The one KKH currently uses to run this notebook has 32 GB Memory, 4 cores, and scales from 1 to 6 workers.
# MAGIC
# MAGIC
# MAGIC **LAST UPDATED FEBRUARY 5, 2025**
# MAGIC <br>Notebook was developed by E. Menzies Pluer and is maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # NOTEBOOK SETUP
# MAGIC Installing packages, loading in necessary libraries, and creating a spark connection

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
# create spark connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ##DEFINE VARIABLES TO BE USED THROUGHOUT SCRIPT

# COMMAND ----------

roi = "YYY" # e.g., for romania project, 'romania'
project.number = "XX" # e.g., for romania project, '18'
shapefile.name = paste("/Volumes/projects/",project.number,"_",roi,"/shapefiles/[FILL_IN]shp", sep="") #e.g., for romania project '/Volumes/projects/18_romania/romania_koppenzones/romania_koppen_zone_simplify.shp'
classification = "ZZZ" #e.g., for romania project, 'class'

#classification is the name of the classifying variable you want to rasterize

# COMMAND ----------

# MAGIC %md
# MAGIC ## LOAD IN VECTOR FILES TO BE TRANSFORMED TO TABLES

# COMMAND ----------

# LOAD IN VECTOR FILES FOR CLIPPING AND LABELING
# Pull in vector to convert to table
vect <- terra::vect(shapefile.name)
vect <- project(vect, "EPSG:4326")
# Add in raster file
raster_file <- rast("/Volumes/projects/template_netcdf/cmip6_template_netcdf/pr_day_ACCESS-ESM1-5_ssp245_r1i1p1f1_gn_2015.nc") # this is for global cmip raster

# COMMAND ----------

# Need to crop vector file to raster file
rast_sub <- terra::subset(raster_file, 1) # pull out first layer of raster
rast_sub <- terra::crop(rast_sub, vect, mask = TRUE, snap = "out")

# COMMAND ----------

# MAGIC %md
# MAGIC # RASTERIZE VECTOR 

# COMMAND ----------

# Rasterize the vector file
classify <- terra::rasterize(vect, rast_sub, field = classification, touches = TRUE) #field should be populated by the column that we want to pull from
# change to a dataframe
classify_df <- terra::as.data.frame(classify, xy = TRUE)

# COMMAND ----------

str(classify_df)

# COMMAND ----------

# Save table with xy points labeled 
df_spark <- copy_to(sc, classify_df, "df_spark", overwrite = TRUE) #create spark table
# Save
spark_write_table(df_spark,
                 name = paste("projects.", project.number, "_", roi, ".", roi, "_",classification, sep = ""),
                 mode = 'overwrite')
