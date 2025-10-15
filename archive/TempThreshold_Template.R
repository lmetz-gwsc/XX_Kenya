# Documentation ------------------------------------------------
#Templates
#Temperature Threshold Count
#Last Updated November 25, 2024

#This script generates rasters and boxplots of days over (or under) a temperature threshold
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of days over the threshold in tabular format 
# NEX_GDDP CMIP6 count of days over the threshold for historic, future, and the difference 
# both from notebook 11_TemperatureThresholds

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

project.folder='[insert project folder name]'
# example: project.folder='16_afghan_illicit_agriculture'

# Data Acquisition ---------------------------------------
cmip_temps <- tbl(sc, in_catalog("projects", project.folder, "maxtemp_threshold_cmip"))
era5_temps <- tbl(sc, in_catalog("projects", project.folder, "maxtemp_threshold_era5"))
cmip_temps <- collect(cmip_temps)
era5_temps <- collect(era5_temps)

cat.var <- tbl(sc, in_catalog('projects', project.folder,[INSERT CATEGORICAL SPARKTABLE NAME HERE])) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

# pull in vector file for graphing
shapefile <- vect(here("Datasets/[INSERT SHAPEFILE NAME HERE]"))
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable
cmip_temp_normals <- cmip_temp_normals %>%
  left_join(cat.var, by=c("x","y"))

cmip_precip_normals <- cmip_precip_normals%>%
  left_join(cat.var, by=c("x","y"))

era5_normals <- era5_normals %>%
  left_join(cat.var, by=c("x","y"))


# Final Step Aggregation and Analysis ------------------------
## 
cmip_temps <- cmip_temps %>%
  select(x,y,model, mean_over_40_count, future, mean_over_40_count_hist)%>%
  mutate(over_40_diff = mean_over_40_count - mean_over_40_count_hist)


# Look at distribution of models
ggplot() + 
  geom_boxplot(data = cmip_temps, aes(x = model, y = over_40_diff)) + 
  facet_wrap(~future)


# Join CMIP with ERA5 2000 data
era5_temps_2000 <- era5_temps %>%
  select(x,y,mean_over_40_count_era5) 

temps_join <- cmip_temps %>%
  left_join(era5_temps_2000, by = c('x', 'y')) %>%
  filter(!is.na(mean_over_40_count_era5)) %>%
  mutate(proj_over_40 = over_40_diff + mean_over_40_count_era5)

# Aggregate over models
temps_agg <- temps_join %>%
  group_by(x, y, future) %>%
  summarize(over_40_count = mean(proj_over_40), 
            mean_over_40_diff = mean(over_40_diff))

# add in era5 data 
era5_bind <- era5_temps %>%
  rename(over_40_count = mean_over_40_count_era5) %>%
  mutate(future=2000)

temps_bind <- temps_agg %>%
  select(x, y, future, over_40_count) %>%
  bind_rows(era5_bind)

# Raster Visualizations ---------------------------------

ggplot() + 
  geom_raster(data = temps_bind, aes(x = x, y = y, fill = over_40_count)) + 
  facet_wrap(~future) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
  scale_fill_continuous_sequential(pal = 'heat') + 
  labs(fill = 'number of days \nover 40 C', x = "", y = "") + 
  theme_bw()


ggplot() + 
  geom_raster(data = temps_agg, aes(x = x, y = y, fill = mean_over_40_diff)) + 
  facet_wrap(~future) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
  scale_fill_continuous_sequential(pal = 'heat') + 
  labs(fill = 'difference in \nnumber of days \nover 40 C', x = "", y = "") + 
  theme_bw()

# Boxplot Visualizations -------------------------------

cat_join <- temps_bind %>%
  left_join(cat.var, by = c('x', 'y')) %>%
  filter(!is.na(Koppen_Zones))#modify this to meet your need, what is your categorical variable?

#total values
ggplot() +
  geom_boxplot(data = cat_join, aes (x = as.factor(future), y = over_40_count, fill=Koppen_Zones)) +
  scale_fill_manual(values = c('#1D74B9', '#08BAD6', '#ECB67B'))  +
  labs(x ="Future", y="Days over 40C", fill = 'Koppen Zones') +
  theme_bw()

cat_join_agg <- temps_agg %>%
  left_join(cat.var, by = c('x', 'y'))

#differences
ggplot() +
  geom_boxplot(data = cat_join_agg, aes (x = as.factor(future), y = mean_over_40_diff, fill=Koppen_Zones)) +
  scale_fill_manual(values = c('#1D74B9', '#08BAD6', '#ECB67B'))  +
  labs(x ="Future", y="Difference in Days over 40C", fill = 'Koppen Zones') +
  theme_bw()

