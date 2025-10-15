#Templates
#Annual Temperature Normals
#Last Updated October 4, 2024

#This script plots annual normals for ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data. 

#Inputs: 
# ERA5 normals in tabular format 
# NEX_GDDP CMIP6 normal average temperature and precipitation data in tabular format 
# both from notebook XX_Normals_Calculations

#Outputs: 
# rasters and graphs of mean annual temperature and total annual precipitation comparing 
# the historical reference period to the future projections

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

project.folder=[INSERT PROJECT FOLDER HERE]
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_normals <- tbl(sc, in_catalog('projects', project.folder, 'normals_era5_historic'))
cmip_tempnormals <- tbl(sc, in_catalog('projects', project.folder, 'temperature_normals_cmip'))
cmip_precipnormals <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_normals_cmip'))

# Collect data into R Session
era5_normals <- collect(era5_normals)
cmip_temp_normals <- collect(cmip_tempnormals)
cmip_precip_normals <- collect(cmip_precipnormals)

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

# Raster Visualizations: Projected Future Normals and Differences  ---------------------------------

#### Data Aggregation -----
era5_normals_bind <- era5_normals %>%
  rename(mean_temp_proj = era5_mean_annual_temp,
         mean_precip_proj = era5_mean_annual_precip) %>%
  mutate(future = 2000)

#### TEMPERATURE -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_temp_normals, aes(x = model, y = cmip_temp_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

temp_proj <- cmip_temp_normals %>%
  left_join(era5_normals, by = c('x', 'y')) %>%
  mutate(temp_proj = cmip_temp_diff + era5_mean_annual_temp) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_temp_proj = mean(temp_proj), 
            mean_temp_diff = mean(cmip_temp_diff))

temp_bind <- temp_proj %>%
  select(x, y, future, ssp, mean_temp_proj) %>%
  bind_rows(era5_normals_bind) %>%
  mutate(future = factor(future, levels = c(2000, 2035, 2050)))

ggsave(here('Figures/MeanAnnualTempProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = temp_bind, aes(x = x, y = y, fill = mean_temp_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(fill = 'Mean Annual \nTemperature (C)', x = "", y = "") +
         theme_classic()
       )

ggsave(here('Figures/MeanAnnualTempDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = temp_proj, aes(x = x, y = y, fill = mean_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Blue-Red3') + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Annual \nTemperature \nDifference (C)', x = "", y = "") +
         theme_classic()
       )


#### PRECIPITATION #####
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_precip_normals, aes(x = model, y = cmip_precip_ratio)) + 
  facet_wrap(ssp~future) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
# no consistent pattern of direction - about half predicting less

# Join ERA5 data and aggregate over models
precip_proj <- cmip_precip_normals %>%
  left_join(era5_normals, by = c('x', 'y')) %>%
  mutate(precip_proj = cmip_precip_ratio * era5_mean_annual_precip) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_precip_proj = mean(precip_proj), 
            mean_precip_ratio = mean(cmip_precip_ratio))

precip_bind <- precip_proj %>%
  select(x, y, future, ssp, mean_precip_proj) %>%
  bind_rows(era5_normals_bind) %>%
  mutate(future = factor(future, levels = c(2000, 2035, 2050)))

ggplot() + 
  geom_histogram(data = precip_proj, aes(x = mean_precip_proj)) + 
  facet_wrap(~ssp)


ggsave(here('Figures/MeanAnnualPrecipProj_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = precip_bind, aes(x = x, y = y, fill = mean_precip_proj)) + 
         geom_spatvector(data = shapefile_proj , fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_sequential(pal = 'blues2') + 
         facet_wrap(ssp~future, nrow = 3) + 
         labs(fill = 'Mean Annual \nPrecipitation (mm)', x = "", y = "") +
         theme_classic()
       )

ggplot() + 
  geom_histogram(data = precip_proj, aes(x = mean_precip_ratio))

ggsave(here('Figures/MeanAnnualPrecipRatio_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = precip_proj, aes(x = x, y = y, fill = mean_precip_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_wrap(ssp~future, nrow = 2) + 
         labs(fill = 'Annual \nPrecipitation \nRatio', x = "", y = "") +
         theme_classic()
       )


# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_normals %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE)) %>% # example: filter(!is.na(Country))
  summarize(med_mat = mean(era5_mean_annual_temp), # finding median value over the class
            med_map = mean(era5_mean_annual_precip)) %>% # finding median value over class
  mutate(future = 2000, ssp = 0) # creating a future and ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precip_normals %>%
  left_join(cmip_temp_normals, by = c('x', 'y', 'model', 'future', 'ssp')) %>% #adding temperature normal
  left_join(era5_normals, by = c('x', 'y')) %>% # adding era5 normals to create projections
  mutate(cmip_precip_projs = cmip_precip_ratio * era5_mean_annual_precip, # calculate projection
         cmip_temp_projs = cmip_temp_diff + era5_mean_annual_temp) %>% # calculate projection
  group_by(INSERT YOUR CATEGORICAL VARIABLE, model, ssp, future) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cmip_precip_projs = mean(cmip_precip_projs), # find mean class projection by model, ssp, and future
            mean_cmip_temp_projs = mean(cmip_temp_projs)) %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE, future, ssp) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_cmip_temp_projs)) %>%
  filter(!is.na(mean_cmip_precip_projs)) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE)) %>%  # example: filter(!is.na(Country)) 
  summarize(med_mat = median(mean_cmip_temp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mat = quantile(mean_cmip_temp_projs, 0.025), 
            upr_mat = quantile(mean_cmip_temp_projs, 0.975), 
            med_map = median(mean_cmip_precip_projs), 
            lwr_map = quantile(mean_cmip_precip_projs, 0.025), 
            upr_map = quantile(mean_cmip_precip_projs, 0.975))

# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2000|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(2000, 2035, 2050))) # make time periods in right order
  

#### TEMPERATURE -----
ggsave(here('Figures/MeanAnnualTempClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_mat, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_mat,
                                             ymax = upr_mat, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         geom_vline(xintercept = c(1.5, 2.5), lwd = 0.5) + 
         labs(x = 'Time Period', y = 'Mean Annual Temperature (C)', color = 'Time Period') + 
         theme_classic() + 
           facet_wrap(IF DESIRED INSERT YOUR CATEGORICAL VARIABLE)+ #example: facet_wrap(Country~climate_zo)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
       )

#### PRECIPITATION -----
ggsave(here('Figures/MeanAnnualPrecipClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_map, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_map,
                                             ymax = upr_map, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         geom_vline(xintercept = c(1.5, 2.5), lwd = 0.5) + 
         labs(x = 'Time Period', y = 'Mean Annual Precipitation (mm)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(IF DESIRED INSERT YOUR CATEGORICAL VARIABLE)+ #example: facet_wrap(Country~climate_zo)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
       )


# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precip_normals %>%
  left_join(cmip_temp_normals, by = c('x', 'y', 'model', 'future', 'ssp', INSERT YOUR CATEGORICAL VARIABLE HERE)) %>% #example: 'Country'  #adding temperature normal
  group_by(INSERT YOUR CATEGORICAL VARIABLE HERE, model, ssp, future) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_cmip_precip_ratio = mean(cmip_precip_ratio), # find mean class projection by model, ssp, and future
            mean_cmip_temp_diff = mean(cmip_temp_diff)) %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE HERE, future, ssp) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_cmip_temp_diff)) %>%
  filter(!is.na(mean_cmip_precip_ratio)) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE HERE)) %>% #example: filter(!is.na(Country))
  summarize(med_mat = median(mean_cmip_temp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mat = quantile(mean_cmip_temp_diff, 0.025), 
            upr_mat = quantile(mean_cmip_temp_diff, 0.975), 
            med_map = median(mean_cmip_precip_ratio), 
            lwr_map = quantile(mean_cmip_precip_ratio, 0.025), 
            upr_map = quantile(mean_cmip_precip_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c( 245, 585)), #make ssps in right order
         future = factor(future, levels = c( 2035, 2050))) # make time periods in right order

#### TEMPERATURE -----
ggsave(here('Figures/MeanAnnualTempDifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_mat, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_mat,
                                             ymax = upr_mat, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         geom_vline(xintercept = c(1.5, 2.5), lwd = 0.5) + 
         labs(x = 'Time Period', y = 'Mean Annual Temperature Difference (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(IF DESIRED INSERT YOUR CATEGORICAL VARIABLE)+ #example: facet_wrap(Country~climate_zo)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### PRECIPITATION -----
ggsave(here('Figures/MeanAnnualPrecipDifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_map, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_map,
                                             ymax = upr_map, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c( '#08bad6', '#ecb67b')) + 
         geom_vline(xintercept = c(1.5, 2.5), lwd = 0.5) + 
         labs(x = 'Time Period', y = 'Mean Annual Precipitation Difference (ratio)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(IF DESIRED INSERT YOUR CATEGORICAL VARIABLE)+ #example: facet_wrap(Country~climate_zo)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
       )

