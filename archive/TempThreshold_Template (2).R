#Templates
#Temperature Threshold Count
#Last Updated March 6, 2025

#This script generates rasters and boxplots of days over a temperature threshold
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of days over the threshold in tabular format 
# NEX_GDDP CMIP6 count of days over the threshold for historic, future, and the difference 
# both from notebook XX_TemperatureThresholds

#Outputs: 
# rasters and graphs of days above a temperature threshold 

#Project Specific Notes:
#

# Session Initialization -----------------------------------------
# Load libraries
library(sparklyr)
library(dplyr)
library(dbplyr)
library(here)
library(ggplot2)
library(colorspace)
library(tidyterra)
library(terra)
library(ggpubr)

# Create a Spark Connection
sc <- spark_connect(
  cluster_id = Sys.getenv("DATABRICKS_CLUSTER_ID"),
  method = "databricks_connect"
)

project.folder= '[FILL THIS IN]'
# example: project.folder='16_afghan_illicit_agriculture'
threshold = [FILL THIS IN]
# example: threshold = 27
temperature_metric = '[FILL THIS IN]'
# example: temperature_metric = 'max_temp'

project.folder= '36_ogallala'
threshold = 27
temperature_metric = 'max_temp'

cmip_filename = paste(temperature_metric,"_", threshold,"_threshold_cmip_TEST", sep = "")
era5_filename = paste(temperature_metric,"_", threshold,"_threshold_era5_TEST", sep = "")

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_temps <- tbl(sc, in_catalog("projects", project.folder, cmip_filename))
era5_temps <- tbl(sc, in_catalog("projects", project.folder, era5_filename))

# Collect data into R Session
cmip_temps <- collect(cmip_temps)
era5_temps <- collect(era5_temps)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
#cat.var <- tbl(sc, in_catalog('projects', project.folder,[FILL THIS IN])) # example: 'jordan_countries_kz'
#cat.var <- collect(cat.var)

#category_name = '[FILL THIS IN]'   #insert the name of the column that categorizes the data in cat.var
# example 'koppenzones'

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
cat.var <- era5_temps %>%
  filter(future == 2010) %>%
  select(x, y) %>%
  mutate(category = "None")

category_name = "category"

## Shapefile ---------------------------------------
# pull in vector file for graphing
shapefile <- vect(here("Datasets/shapefiles/[FILL THIS IN].shp"))

shapefile <- vect("C:/Users/egmenziespluer/Documents/Quicklooks/36_Ogallala/36_Ogallala/Datasets/shapefiles/ogallala_aoi/ogallala_aoi.shp")
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable
cmip_temps <- cmip_temps %>%
  left_join(cat.var, by=c("x","y"))

era5_temps <- era5_temps %>%
  left_join(cat.var, by=c("x","y"))


# Final Step Aggregation and Analysis ------------------------
## 


# Look at distribution of models
ggplot() + 
  geom_boxplot(data = cmip_temps, aes(x = model, y = over_threshold_count_diff)) + 
  facet_wrap(~future)


# Join CMIP with ERA5 2010 data
era5_temps_2010 <- era5_temps %>%
  filter(future == 2010) %>%
  select(-future) %>%
  select(-.data[[category_name]])

temps_join <- cmip_temps %>%
  left_join(era5_temps_2010, by = c('x', 'y')) %>%
  #filter(!is.na(mean_over_threshold_count_era5)) %>%
  mutate(proj_over_threshold = over_threshold_count_diff + mean_over_threshold_count_era5)

# Aggregate over models
temps_agg <- temps_join %>%
  group_by(x, y, ssp, future) %>%
  summarize(over_threshold_count = mean(proj_over_threshold), 
            mean_over_threshold_diff = mean(over_threshold_count_diff))

# add in era5 data 
era5_bind <- era5_temps %>%
  rename(over_threshold_count = mean_over_threshold_count_era5) %>%
  mutate(ssp = 0)

temps_bind <- temps_agg %>%
  select(x, y, ssp, future, over_threshold_count) %>%
  bind_rows(era5_bind)

# Raster Visualizations ---------------------------------

ggplot() + 
  geom_raster(data = temps_bind, aes(x = x, y = y, fill = over_threshold_count)) + 
  facet_wrap(~future+ssp) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
  scale_fill_continuous_sequential(pal = 'heat') + 
  labs(fill = 'number of days \nover threshold C', x = "", y = "") + 
  theme_bw()


ggplot() + 
  geom_raster(data = temps_agg, aes(x = x, y = y, fill = mean_over_threshold_diff)) + 
  facet_wrap(~future+ssp) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
  scale_fill_continuous_sequential(pal = 'heat') + 
  labs(fill = 'difference in \nnumber of days \nover threshold C', x = "", y = "") + 
  theme_bw()

# Boxplot Visualizations -------------------------------

cat_join <- temps_bind %>%
  left_join(cat.var, by = c('x', 'y')) %>%
  filter(!is.na(Koppen_Zones))#modify this to meet your need, what is your categorical variable?

#total values
ggplot() +
  geom_boxplot(data = cat_join, aes (x = as.factor(future), y = over_threshold_count, fill=Koppen_Zones)) +
  scale_fill_manual(values = c('#1D74B9', '#08BAD6', '#ECB67B'))  +
  labs(x ="Future", y="Days over thresholdC", fill = 'Koppen Zones') +
  theme_bw()

cat_join_agg <- temps_agg %>%
  left_join(cat.var, by = c('x', 'y'))

#differences
ggplot() +
  geom_boxplot(data = cat_join_agg, aes (x = as.factor(future), y = mean_over_threshold_diff, fill=Koppen_Zones)) +
  scale_fill_manual(values = c('#1D74B9', '#08BAD6', '#ECB67B'))  +
  labs(x ="Future", y="Difference in Days over thresholdC", fill = 'Koppen Zones') +
  theme_bw()

