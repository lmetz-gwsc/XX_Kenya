#Templates
#Precipitation Variability
#Last Updated October 15, 2024

#This script plots coefficient of variation in ERA5 data and daily NEX-GDDP CMIP6 future and historic annual precipitation data. 

#Inputs: 
# ERA5 precip normals in tabular format 
# NEX_GDDP CMIP6 normal precipitation data in tabular format 
# both from notebook XX_Normals_Calculations
# NEX_GDDP CMIP6 annual precip summaries
# from notebook XX_Precipitation_Variability

#Outputs: 
# rasters and graphs of precipitation variability (coefficient of variation) comparing 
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
library(tidyr)

# Create a Spark Connection
sc <- spark_connect(
  cluster_id = Sys.getenv("DATABRICKS_CLUSTER_ID"),
  method = "databricks_connect"
)


project.folder = [INSERT PROJECT FOLDER HERE]
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_precip_normals <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_normals_cmip'))
era5_precip_normals <- tbl(sc, in_catalog('projects', project.folder, 'normals_era5_historic'))
cmip_annual <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_variability_cmip'))


# Collect data into R Session
cmip_precip_normals <- collect(cmip_precip_normals)
era5_precip_normals <- collect(era5_precip_normals)
cmip_annual <- collect(cmip_annual)

cat.var <- tbl(sc, in_catalog('projects', project.folder,[INSERT CATEGORICAL SPARKTABLE NAME HERE])) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

# pull in vector file for graphing
shapefile <- vect(here("Datasets/[INSERT SHAPEFILE NAME HERE]"))
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable

cmip_precip_normals <- cmip_precip_normals%>%
  left_join(cat.var, by=c("x","y"))

era5_precip_normals <- era5_precip_normals %>%
  left_join(cat.var, by=c("x","y"))

cmip_annual <- cmip_annual %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future CV Difference  ---------------------------------

#### Data Aggregation -----

# Calculate ratio between future and historic
cmip_cv <- cmip_precip_normals %>%
  mutate(cv_ratio = future_cv_precip/hist_cv_precip)
# join with ERA5 and multiply CV by that ratio to get future CV

cv_join <- cmip_cv %>%
  left_join(era5_precip_normals, by = c('x', 'y', INSERT YOUR CATEGORICAL VARIABLE)) %>%
    #example: left_join(era5_precip_normals, by = c('x', 'y', 'Country', 'climate_zo')) %>%
  mutate(cv_proj = era5_cv_precip*cv_ratio)

cv_agg <- cv_join %>%
  group_by(x, y, future, ssp) %>%
  summarize(cv_precip = mean(cv_proj), 
            mean_cv_ratio = mean(cv_ratio))

#### Raster ---------------

ggsave(here('Figures/Jordan_CVRatioPrecipRaster.png'), height = 4, width = 7, units = 'in',
       ggplot() + 
         geom_raster(data = cv_agg, aes(x = x, y = y, fill = mean_cv_ratio)) +
         facet_wrap(~future+ssp) + 
         scale_fill_continuous_diverging(pal = 'berlin', mid = 1, limits = c(1, 1.3), rev = TRUE) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray') + 
         xlim(min(cv_agg$x), max(cv_agg$x))+ ylim(min(cv_agg$y), max(cv_agg$y))+
         labs(x = "", y = "", fill = "CV Ratio\nFuture:Historic")+
         theme_bw()
)


# Graph Visualizations: Projected Future CV Differences  ---------------------------------

#### Data Aggregation -----

cv_lab <- cv_join %>%
  #left_join(rm_df, by = c('x', 'y')) %>%
  group_by(future, ssp, model, INSERT YOUR CATEGORICAL VARIABLE)%>%    #example: group_by(future, ssp, model, climate_zo)
  summarize(mean_cv_precip = mean(cv_proj), 
            mean_cv_ratio = mean(cv_ratio)) %>%
  group_by(future, ssp,INSERT YOUR CATEGORICAL VARIABLE) %>%  #example: group_by(future, ssp, climate_zo)
  summarize(cv_precip = median(mean_cv_precip),
            cv_precip_lwr = quantile(mean_cv_precip, 0.025), 
            cv_precip_upr = quantile(mean_cv_precip, 0.975), 
            cv_ratio = median(mean_cv_ratio), 
            cv_ratio_lwr = quantile(mean_cv_ratio, 0.025), 
            cv_ratio_upr = quantile(mean_cv_ratio, 0.975)) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>%
  mutate(future = factor(future, levels = c(2000, 2035, 2050)), 
         ssp = factor(ssp, levels = c(245, 585)), 
         future_ssp = factor(future_ssp, levels = c('2035|245', '2035|585', '2050|245', '2050|585'))) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE))  # example: filter(!is.na(climate_zo)) 

#### Graph ---------------

ggsave(here('Figures/Jordan_CVRatioPrecip.png'), height = 4, width = 7, units = 'in',
       ggplot() + 
         geom_hline(yintercept = 1, color = 'black') +
         geom_point(data = cv_lab, aes(x = INSERT YOUR CATEGORICAL VARIABLE, y = cv_ratio, color = future, shape = ssp),  #example: x= climate_zo
                    position = position_dodge(0.9), size = 3) + 
         geom_errorbar(data = cv_lab, aes(x = INSERT YOUR CATEGORICAL VARIABLE, ymax = cv_ratio_upr, ymin = cv_ratio_lwr, color = future, group = future_ssp), 
                                         #example: x= climate_zo
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) +
         scale_y_continuous(breaks = c(0.6,0.8, 1, 1.2, 1.4, 1.6, 1.8))+
         labs(x = 'Region', y = 'Precipitation CV Ratio Future:Historic', fill = "Period") +
         theme_classic() + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
       )

# Graph Visualizations: KKH Plot Projected Future CV Differences  ---------------------------------

##### Graphs with annual precip as points, range of annual precip shaded, and normals ###

# Create dataframe with annual precipitation labeled by future
# use CMIP projection and ERA5 data 
annual <- cmip_annual %>%
  group_by(year, future, ssp, INSERT YOUR CATEGORICAL VARIABLE, model) %>%# Aggregate over class     #example: group_by(year, future, ssp, climate_zo, model)
  mutate(annual_precip_mean = ifelse(is.nan(future_annual_precip), mean(annual_precip), mean(future_annual_precip))) %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE, year, future, ssp) %>%          #example: group_by(climate_zo, year, future, ssp)
  summarize(annual_precip = median(annual_precip_mean))

##### Create table for bounding box
bound_box <- annual %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE, ssp, future) %>%  #group_by(climate_zo, ssp, future)
  summarize(min_val = min(annual_precip), 
            max_val = max(annual_precip))


normals_test <- annual %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE, future, ssp) %>%
  summarize(normal = mean(annual_precip))


#### Bind normals & box to annual values
cmip_graph <- annual%>%
  left_join(bound_box, by = c('INSERT YOUR CATEGORICAL VARIABLE', 'ssp', 'future')) %>%    #example: left_join(bound_box, by = c('climate_zo', 'ssp', 'future')) %>%
  left_join(normals_test, by = c('INSERT YOUR CATEGORICAL VARIABLE', 'ssp', 'future')) %>%  #example: left_join(normals_test, by = c('climate_zo', 'ssp', 'future'))
  mutate(future = factor(future, levels = c(2000, 2035, 2050)), 
         ssp = factor(ssp, levels = c(0, 245, 585))) %>%
  filter(!is.na(name)) #%>%



ggsave(here('Figures/PrecipitationVariability_245.pdf'), height = 4, width = 10, units = 'in',
       ggplot() + 
         geom_line(data = cmip_graph[cmip_graph$ssp != 585,], 
                   aes(x = year, y = normal, color = future), lwd = 2) +
         geom_ribbon(data = cmip_graph[cmip_graph$ssp != 585,], 
                     aes(x = year, ymin = min_val, ymax = max_val, fill = future), 
                     alpha = 0.5) + 
         geom_point(data = cmip_graph[cmip_graph$ssp != 585,], 
                    aes(x=year, y = annual_precip, color = future)) + 
         scale_color_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) +
         scale_fill_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) + 
         facet_wrap(~INSERT YOUR CATEGORICAL VARIABLE) +    #example:  facet_wrap(~climate_zo) +
         labs(x = 'Year', y = "Precipitation (mm)", title = "245") + 
         theme_classic() + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'), 
               panel.border = element_rect(fill = NA, color = 'black', linewidth = 1), 
               strip.background = element_rect(color = NA), 
               text = element_text(size = 14), 
               panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent'), 
               strip.background.x = element_rect(fill = 'transparent'), 
               strip.background.y = element_rect(fill = 'transparent'))
)


ggsave(here('Figures/PrecipitationVariability_585.pdf'), height = 4, width = 10, units = 'in',
       ggplot() + 
         geom_line(data = cmip_graph[cmip_graph$ssp != 245,], 
                   aes(x = year, y = normal, color = future), lwd = 2) +
         geom_ribbon(data = cmip_graph[cmip_graph$ssp != 245,], 
                     aes(x = year, ymin = min_val, ymax = max_val, fill = future), 
                     alpha = 0.5) + 
         geom_point(data = cmip_graph[cmip_graph$ssp != 245,], 
                    aes(x=year, y = annual_precip, color = future)) + 
         scale_color_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) +
         scale_fill_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) + 
         facet_wrap(~INSERT YOUR CATEGORICAL VARIABLE) +                    #example:  facet_wrap(~climate_zo) +
         labs(x = 'Year', y = "Precipitation (mm)", title = "585") + 
         theme_classic() + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'), 
               panel.border = element_rect(fill = 'transparent', color = 'black', linewidth = 1), 
               strip.background = element_rect(color = NA, fill = 'transparent'), 
               text = element_text(size = 14), 
               panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent'),
               strip.background.x = element_rect(fill = 'transparent'), 
               strip.background.y = element_rect(fill = 'transparent'))
)

