#Templates
#Consecutive Dry Days
#Last Updated August 15, 2024

#This script generates rasters and boxplots of consecutive dry days
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of consecutive dry days  in tabular format 
# NEX_GDDP CMIP6 count of consecutive dry days historic, future, and the difference 
# both from notebook 13_Consecutive_Dry_Days

#Outputs: 
# rasters and boxplots of consecutive dry days 

#Project Specific Notes:
#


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

project.folder='16_afghan_illicit_agriculture'

#CDD Analysis
cmip_hist_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_cmip_hist"))
cmip_hist_cdd <- collect(cmip_hist_cdd)

cmip_fut_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_cmip_245_future"))
cmip_fut_cdd <- collect(cmip_fut_cdd)

era5_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_era5"))
era5_cdd <- collect(era5_cdd)

KZ <- tbl(sc, in_catalog('projects', project.folder,'koppen_zones'))
KZ <- collect(KZ)

# pull in vector file for graphing
shapefile <- vect("C:\\Users\\egmenziespluer\\Documents\\Quicklooks\\Afghanistan_IllicitAg\\Datasets\\helmand_combined.shp")
shapefile_proj <- project(shapefile,"EPSG:4326")

#merge KoppenZones to the cdd datasets
cmip_hist_cdd_merge <- cmip_hist_cdd %>%
  left_join(KZ, by=c("x","y"))

cmip_fut_cdd_merge <- cmip_fut_cdd %>%
  left_join(KZ, by=c("x","y"))

era5_cdd_merge <- era5_cdd %>% 
  left_join(KZ, by=c("x","y"))

###############################
# Take a mean value for each location, model, and year
#do it for the cmip historical data
cmip_hist_cdd_mean <- cmip_hist_cdd_merge %>%
  filter(!is.na(Koppen_Zones))%>%
  group_by(x, y, model, year) %>%
  summarize(mean_cdd = mean(count)) %>%
  group_by(x, y, model) %>%
  summarize(hist_mean_meancdd = mean(mean_cdd))

#do it for the projections
cmip_fut_cdd_mean <- cmip_fut_cdd_merge %>%
  filter(!is.na(Koppen_Zones))%>%
  group_by(x, y, model, year) %>%
  summarize(mean_cdd = mean(count))

#separate out 2035
cmip_2035_cdd <- cmip_fut_cdd_mean %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(x, y, model) %>%
  summarize(fut_mean_meancdd = mean(mean_cdd)) %>%
  mutate(future = 2035)

cmip_2050_cdd <- cmip_fut_cdd_mean %>%
   filter(year %in% c(2040:2060)) %>%
   group_by(x, y, model) %>%
   summarize(fut_mean_meancdd = mean(mean_cdd)) %>%
   mutate(future = 2050)

 cmip_cdd_fut <- cmip_2035_cdd %>%
   bind_rows(cmip_2050_cdd)


# Bind with historical Data
cmip_join_cdd_mean <- cmip_cdd_fut %>%
  left_join(cmip_hist_cdd_mean, by = c('x', 'y', 'model')) %>%
  mutate(mean_cdd_diff = fut_mean_meancdd - hist_mean_meancdd)

# Look at model variabilty

ggplot() +
  geom_boxplot(data = cmip_join_cdd_mean, aes(x = model, y = mean_cdd_diff)) + 
  facet_wrap (~future) + 
  theme_bw() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1)) 

# Lots of variability

# Group for mapping
cmip_cdd_agg_mean <- cmip_join_cdd_mean %>%
  group_by(x, y, future) %>%
  summarize(mean_meancdd_diff = mean(mean_cdd_diff), 
            range_maxcdd_diff = max(mean_cdd_diff) - min(mean_cdd_diff))

ggplot() + 
  geom_raster(data = cmip_cdd_agg_mean, aes (x = x, y = y, fill = mean_meancdd_diff)) +
  facet_wrap(~future) +
  scale_fill_continuous_sequential(pal = 'Oranges') + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  labs(x ="", y="", fill = 'Difference in \nConsecutive \nDry Days') +
  theme_bw()



ggplot() + 
  geom_raster(data = cmip_cdd_agg_mean, aes (x = x, y = y, fill = range_maxcdd_diff)) +
  facet_wrap(~future) +
  scale_fill_continuous_sequential(pal = 'Purples') + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  labs(x ="", y="", fill = 'Model Range in \nMean CDD \nDifference (days)') +
  theme_bw()

#### Projections

era5_cdd_mean <- era5_cdd_merge %>%
  filter(!is.na(Koppen_Zones))%>%
  group_by(x, y, year) %>%
  summarize(era5_meancdd = mean(count)) %>%
  group_by(x, y) %>%
  summarize(mean_era5_meancdd = mean(era5_meancdd))


# join with differences
diff_join_mean <- cmip_join_cdd_mean %>%
  left_join(era5_cdd_mean, by = c('x', 'y')) %>%
  mutate(mean_cdd_proj = mean_cdd_diff + mean_era5_meancdd) %>%
  group_by(x, y, future) %>%
  summarize(mean_cdd = mean(mean_cdd_proj))

ggplot() + 
  geom_raster(data = diff_join_mean, aes(x = x, y = y, fill = mean_cdd)) + 
  facet_wrap(~future) + 
  scale_fill_continuous_sequential(pal = 'heat2') +
  labs(x = "", y = "", fill = "Projected CDD") + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
  theme_bw()

#boxplots by Koppen Zone

cmip_cdd_agg_mean_merge <- cmip_cdd_agg_mean %>%
  left_join(KZ, by = c('x', 'y'))

ggplot() + 
  geom_boxplot(data = cmip_cdd_agg_mean_merge, aes (x = as.factor(future), y = mean_meancdd_diff, fill=Koppen_Zones)) +
  scale_fill_manual(values = c('#1d74b9', '#08bad6', '#ecb67b'))  + 
  labs(x ="Future", y="Difference in Consecutive Dry Days", fill = 'Koppen Zones') +
  theme_bw()


