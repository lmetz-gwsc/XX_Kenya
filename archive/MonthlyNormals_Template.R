#Templates
#Monthly Temperature Normals
#Last Updated October 4, 2024

#This script plots  monthly normals for ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data. 

#Inputs: 
# ERA5 monthly normals in tabular format 
# NEX_GDDP CMIP6 monthly normal average temperature and precipitation data in tabular format 
# both from notebook XX_MonthlyNormals_Calculations

#Outputs: 
# rasters and boxplots of mean monthly temperature and total monthly precipitation comparing 
# the historical reference period to the future projections

#Project Specific Notes:
#

# Session Initialization -----------------------------------------
#load libraries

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

project.folder='22_jordan'
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_normals <- tbl(sc, in_catalog('projects', project.folder, 'monthlynormals_era5_historic'))
cmip_tempnormals <- tbl(sc, in_catalog('projects', project.folder, 'monthlytemperature_normals_cmip'))
cmip_precipnormals <- tbl(sc, in_catalog('projects', project.folder, 'monthlyprecipitation_normals_cmip'))

# Collect data into R Session
era5_normals <- collect(era5_normals)
cmip_temp_normals <- collect(cmip_tempnormals)
cmip_precip_normals <- collect(cmip_precipnormals)

cat.var <- tbl(sc, in_catalog('projects', project.folder,'koppen_zones'))
cat.var <- collect(cat.var)

# pull in vector file for graphing
shapefile <- vect(here("Datasets/[insertshapefilename].shp"))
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


# ERA5 Raster Visualizations ---------------------------------

## TEMPERATURE
templimits <- c(min(era5_normals$era5_min_monthly_temp) ,max(era5_normals$era5_max_monthly_temp))
#Mean
ggplot() + 
  geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_mean_monthly_temp)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(~month, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
  labs(title="Historic Normal Temp", fill = 'Mean Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()
#Max
#this is the mean of the daily max temps for each month
ggplot() + 
  geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_max_monthly_temp)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(~month, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
  labs(title="Historic Normal Temp", fill = 'Max Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

#Min
#this is the mean of the daily min temps for each month
ggplot() + 
  geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_min_monthly_temp)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(~month, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
  labs(title="Historic Normal Temp", fill = 'Min Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

## PRECIPITATION
ggplot() + 
  geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_mean_monthly_precip)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(~month, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'blues') + 
  labs(title="Historic Normal Precip", fill = 'Mean Monthly \nPrecipitation (mm)', x = "", y = "") +
  theme_bw()

# Final Step Aggregation and Analysis for Rasters ------------------------

## TEMPERATURE

# Join ERA5 and CMIP data
era5_normals_2000 <- era5_normals %>%
  select(x, y, month, era5_mean_monthly_temp, era5_max_monthly_temp, era5_min_monthly_temp)
temp_proj <- cmip_temp_normals %>%
  left_join(era5_normals_2000, by = c('x', 'y', 'month')) %>%
  mutate(meantemp_proj = cmip_meantemp_diff + era5_mean_monthly_temp,
         maxtemp_proj = cmip_maxtemp_diff + era5_max_monthly_temp,
         mintemp_proj = cmip_mintemp_diff + era5_min_monthly_temp)

era5_normals_2000_bind <- era5_normals_2000 %>%
  mutate(future=2000) %>%
  rename(meantemp = era5_mean_monthly_temp,
         maxtemp = era5_max_monthly_temp,
         mintemp = era5_min_monthly_temp)

temp_proj_bind<- temp_proj%>%
  select(x, y, month, ssp, model, future, meantemp_proj, maxtemp_proj, mintemp_proj)%>%
  rename(meantemp=meantemp_proj,
         maxtemp=maxtemp_proj,
         mintemp=mintemp_proj)%>%
  bind_rows(era5_normals_2000_bind)

# PRECIPITATION

# Join ERA5 data and aggregate over models
era5_precipnormals_2000 <- era5_normals %>%
  select(x, y, month, era5_mean_monthly_precip)
precip_proj <- cmip_precip_normals %>%
  left_join(era5_precipnormals_2000, by = c('x', 'y', 'month')) %>%
  mutate(precip_proj = cmip_precip_ratio * era5_mean_monthly_precip)

era5_precipnormals_2000_bind <- era5_precipnormals_2000 %>%
  mutate(future=2000) %>%
  rename(precip = era5_mean_monthly_precip)

precip_proj_bind<- precip_proj%>%
  select(x, y, month, ssp, model, future, precip_proj)%>%
  rename(precip=precip_proj)%>%
  bind_rows(era5_precipnormals_2000_bind)

# Visualizations - CMIP Rasters ----------------------------------------

#Mean Temp
ggplot() + 
  geom_raster(data = temp_proj, aes(x = x, y = y, fill = meantemp_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') + 
  labs(title='Projected Mean Monthly Temp',fill = 'Mean Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

#Mean Temp Difference
ggplot() + 
  geom_raster(data = temp_proj, aes(x = x, y = y, fill = cmip_meantemp_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') + 
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nTemperature \nDifference (C)', x = "", y = "") +
  theme_bw()


#Max Temp
ggplot() + 
  geom_raster(data = temp_proj, aes(x = x, y = y, fill = maxtemp_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') + 
  labs(title='Projected Max Monthly Temp',fill = 'Max Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

#Max Temp Difference
ggplot() + 
  geom_raster(data = temp_proj, aes(x = x, y = y, fill = cmip_maxtemp_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') + 
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nMax Temperature \nDifference (C)', x = "", y = "") +
  theme_bw()

#Min Temp
ggplot() + 
  geom_raster(data = temp_proj, aes(x = x, y = y, fill = mintemp_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') + 
  labs(title='Projected Min Monthly Temp',fill = 'Min Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

#Min Temp Difference
ggplot() + 
  geom_raster(data = temp_proj, aes(x = x, y = y, fill = cmip_mintemp_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') + 
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nMin Temperature \nDifference (C)', x = "", y = "") +
  theme_bw()

# Precipitation
# Monthly Precip
ggplot() + 
  geom_raster(data = precip_proj, aes(x = x, y = y, fill = precip_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'blues') + 
  labs(title='Projected Mean Monthly Precip',fill = 'Mean Monthly \nPrecip (mm)', x = "", y = "") +
  theme_bw()

# Precip Ratio
ggplot() + 
  geom_raster(data = precip_proj, aes(x = x, y = y, fill = cmip_precip_ratio)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'blues') + 
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nPrecip \nRatio', x = "", y = "") +
  theme_bw()

# Final Step Aggregation and Analysis for Graphs -----------------------

# Calculate ERA5 values by country
era5_proj_1 <- era5_normals %>%
  group_by(month) %>%
    summarize(med_meantemp = median(era5_mean_monthly_temp), # finding median value over the country
              med_maxtemp = median(era5_max_monthly_temp),
              med_mintemp = median(era5_min_monthly_temp),
            med_precip = median(era5_mean_monthly_precip)) %>% # finding median value over country
  mutate(future = 2000, ssp = 0) # creating a future and ssp column

# Aggregate CMIP Projections
cmip_projs <- cmip_precip_normals %>%
  left_join(cmip_temp_normals, by = c('x', 'y', 'month', 'model', 'future', 'ssp')) %>% #adding temperature normal
  left_join(era5_normals_2000, by = c('x', 'y', 'month')) %>% # adding era5 normals to create projections
  left_join(era5_precipnormals_2000, by = c('x', 'y', 'month')) %>%
  mutate(cmip_precip_projs = cmip_precip_ratio * era5_mean_monthly_precip, # calculate projection
         cmip_meantemp_projs = cmip_meantemp_diff + era5_mean_monthly_temp,
         cmip_maxtemp_projs = cmip_maxtemp_diff + era5_max_monthly_temp,
         cmip_mintemp_projs = cmip_mintemp_diff + era5_min_monthly_temp) %>% # calculate projection
  group_by(month, model, ssp, future) %>%
  summarize(mean_cmip_precip_projs = mean(cmip_precip_projs), # find mean country projection by model, ssp, and future
            mean_cmip_meantemp_projs = mean(cmip_meantemp_projs),
            mean_cmip_maxtemp_projs = mean(cmip_maxtemp_projs),
            mean_cmip_mintemp_projs = mean(cmip_mintemp_projs)) %>%
  group_by(month, future, ssp) %>%
  summarize(med_meantemp = median(mean_cmip_meantemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_meantemp = quantile(mean_cmip_meantemp_projs, 0.025), 
            upr_meantemp = quantile(mean_cmip_meantemp_projs, 0.975),
            med_maxtemp = median(mean_cmip_maxtemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_maxtemp = quantile(mean_cmip_maxtemp_projs, 0.025), 
            upr_maxtemp = quantile(mean_cmip_maxtemp_projs, 0.975),
            med_mintemp = median(mean_cmip_mintemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mintemp = quantile(mean_cmip_mintemp_projs, 0.025), 
            upr_mintemp = quantile(mean_cmip_mintemp_projs, 0.975),
            med_precip = median(mean_cmip_precip_projs), 
            lwr_precip = quantile(mean_cmip_precip_projs, 0.025), 
            upr_precip = quantile(mean_cmip_precip_projs, 0.975))

# Join Precip and Temp Projection data, add era5 data , and add country labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2000|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(2000, 2035, 2050)),  # make time periods in right order
         month = factor(month))
  
# Visualizations - Median model value and 95% CI ----------------------

## TEMPERATURE

# Mean Temp
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_meantemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_meantemp,
                                             ymax = upr_meantemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(x = 'Month', y = 'Monthly Mean Temperature (C)', color = 'Time Period') + 
         theme_bw() + 
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))

# Max Temp
ggplot() + 
  geom_point(data = comb_proj, aes(x = month, y = med_maxtemp, color = future, shape = ssp), 
             position = position_dodge(0.9), stat = 'identity', size = 3) +
  geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_maxtemp,
                                      ymax = upr_maxtemp, color = future, group = future_ssp), 
                position = position_dodge()) +
  scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
  labs(x = 'Month', y = 'Monthly Max Temperature (C)', color = 'Time Period') + 
  theme_bw() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
        panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))

# Min Temp
ggplot() + 
  geom_point(data = comb_proj, aes(x = month, y = med_mintemp, color = future, shape = ssp), 
             position = position_dodge(0.9), stat = 'identity', size = 3) +
  geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_mintemp,
                                      ymax = upr_mintemp, color = future, group = future_ssp), 
                position = position_dodge()) +
  scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
  labs(x = 'Month', y = 'Monthly Min Temperature (C)', color = 'Time Period') + 
  theme_bw() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
        panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))

# PRECIPITATION

       ggplot() + 
         geom_bar(data = comb_proj, aes(x = month, y = med_precip, fill = future), 
                  position = position_dodge(), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_precip,
                                             ymax = upr_precip, color = future, group = future_ssp), 
                       position = position_dodge(), alpha = 0.7, lwd = 0.3) +
         scale_fill_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(x = 'Month', y = 'Mean Monthly Precipitation (mm)', color = 'Time Period') + 
         theme_bw() + 
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
