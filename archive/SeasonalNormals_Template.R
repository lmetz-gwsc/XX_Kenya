#Templates
#Seasonal sea_norms
#Last Updated March 5, 2025

#This script plots seasonal sea_norms for ERA5 data and NEX-GDDP CMIP6 future and historic temperature and precipitation data. 

#Inputs: 
# ERA5 seasonal sea_norms in tabular format 
# NEX_GDDP CMIP6 seasonal normal max and min temperature and precipitation data in tabular format 
# both from notebook XX_Seasonal_sea_norms_Calculations
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of seaonsal temperature (min, max) and seasonal precipitation comparing 
# the historical reference period to the future projections

#Project Specific Notes:
#

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_sea_norms <- tbl(sc, in_catalog('projects', project.folder, 'seasonal_normals_era5_historic'))
cmip_sea_norms <- tbl(sc, in_catalog('projects', project.folder, 'seasonal_normals_cmip'))

# Collect data into R Session
era5_sea_norms <- collect(era5_sea_norms)
cmip_sea_norms <- collect(cmip_sea_norms)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_sea_norms %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

## Shapefile ---------------------------------------
# pull in vector file for graphing
shapefile <- vect(here("Datasets/shapefiles/[FILL THIS IN].shp"))
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")


## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_sea_norms <- cmip_sea_norms %>%
  left_join(cat.var, by=c("x","y"))

era5_sea_norms <- era5_sea_norms %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future sea_norms and Differences  ---------------------------------

#### Data Aggregation -----
era5_sea_norms_bind <- era5_sea_norms %>%
  rename(min_temp_proj = era5_seasonal_min_temp,
         max_temp_proj = era5_seasonal_max_temp,
         mean_precip_proj = era5_mean_seasonal_precip)

era5_sea_norms_2010 <- era5_sea_norms %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_sea_norms %>%
  left_join(era5_sea_norms_2010, by = c('x', 'y', 'season')) %>%
  mutate(mintemp_proj = cmip_seasonal_mintemp_diff + era5_seasonal_min_temp,
         maxtemp_proj = cmip_seasonal_maxtemp_diff + era5_seasonal_max_temp,
         precip_proj = cmip_seasonal_precip_ratio * era5_mean_seasonal_precip) %>%
  group_by(season,x, y, future, ssp) %>%
  summarize(min_temp_proj = mean(mintemp_proj), 
            min_temp_diff = mean(cmip_seasonal_mintemp_diff),
            max_temp_proj = mean(maxtemp_proj), 
            max_temp_diff = mean(cmip_seasonal_maxtemp_diff),
            mean_precip_proj = mean(precip_proj), 
            mean_precip_ratio = mean(cmip_seasonal_precip_ratio))

bind <- proj %>%
  select(x, y, future, ssp, season, min_temp_proj, max_temp_proj,mean_precip_proj) %>%
  bind_rows(era5_sea_norms_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### MIN TEMPERATURE -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_sea_norms, aes(x = model, y = cmip_seasonal_mintemp_diff)) + 
  facet_wrap(season ~ ssp + future)  +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

ggsave(here('Figures/SeasonalMinimumTempProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = min_temp_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(season ~ ssp + future)  +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(fill = 'Seasonal Min \nTemperature (C)', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/SeasonalMinimumTempDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = min_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Blue-Red3') + 
         facet_wrap(season ~ ssp + future)  +
         labs(fill = 'Seasonal Min \nTemperature \nDifference (C)', x = "", y = "") +
         theme_classic()
)

#### MAX TEMPERATURE -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_sea_norms, aes(x = model, y = cmip_seasonal_maxtemp_diff)) + 
  facet_wrap(season ~ ssp + future)  +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

ggsave(here('Figures/SeasonalMaximumTempProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = max_temp_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(season ~ ssp + future)  +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(fill = 'Seasonal Max \nTemperature (C)', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/SeasonalMaximumTempDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = max_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Blue-Red3') + 
         facet_wrap(season ~ ssp + future)  +
         labs(fill = 'Seasonal Max \nTemperature \nDifference (C)', x = "", y = "") +
         theme_classic()
)

#### PRECIPITATION --------
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_sea_norms, aes(x = model, y = cmip_seasonal_precip_ratio)) + 
  facet_wrap(season ~ ssp + future)  + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
# INSERT NOTES ON WHAT YOU SEE HERE
# example: no consistent pattern of direction - about half predicting less

ggplot() + 
  geom_histogram(data = proj, aes(x = mean_precip_proj)) + 
  facet_wrap(~ssp)
#INSERT NOTES ON WHAT YOU SEE HERE

ggsave(here('Figures/MeanAnnualPrecipProj_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_precip_proj)) + 
         geom_spatvector(data = shapefile_proj , fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_sequential(pal = 'blues2') + 
         facet_wrap(season ~ ssp + future) + 
         labs(fill = 'Mean Seasonal \nPrecipitation (mm)', x = "", y = "") +
         theme_classic()
)


#look at the distribution of ratios
ggplot() + 
  geom_histogram(data = proj, aes(x = mean_precip_ratio))
#INSERT NOTES ON WHAT YOU SEE HERE

ggsave(here('Figures/MeanAnnualPrecipRatio_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_wrap(season ~ ssp + future) + 
         labs(fill = 'Annual \nPrecipitation \nRatio', x = "", y = "") +
         theme_classic()
)


# Graph Visualizations: Projected Future Seasonal Normals ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_sea_norms %>%
  group_by(season, .data[[category_name]], future) %>% #example: group_by(seasonCountry, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_mintemp= mean(era5_seasonal_min_temp),
            med_maxtemp= mean(era5_seasonal_max_temp),# finding median value over the class
            med_precip = mean(era5_mean_seasonal_precip)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_sea_norms %>%
  left_join(era5_sea_norms_2010, by = c('x', 'y', 'season', category_name)) %>% # adding era5 sea_norms to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(cmip_seasonal_precip_projs = cmip_seasonal_precip_ratio * era5_mean_seasonal_precip, # calculate projection
         cmip_mintemp_projs = cmip_seasonal_mintemp_diff + era5_seasonal_min_temp,
         cmip_maxtemp_projs = cmip_seasonal_maxtemp_diff + era5_seasonal_max_temp) %>% # calculate projection
  group_by(season, model, ssp, future, .data[[category_name]]) %>% #example: group_by(seasonCountry, model, ssp, future)
  summarize(mean_cmip_seasonal_precip_projs = mean(cmip_seasonal_precip_projs), # find mean class projection by model, ssp, and future
            mean_cmip_mintemp_projs = mean(cmip_mintemp_projs),
            mean_cmip_maxtemp_projs = mean(cmip_maxtemp_projs)) %>%
  group_by(season, future, ssp, .data[[category_name]]) %>% #example:  group_by(seasonCountry, future, ssp)
  filter(!is.na(mean_cmip_mintemp_projs)) %>%
  filter(!is.na(mean_cmip_seasonal_precip_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
  summarize(med_mintemp= median(mean_cmip_mintemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mintemp = quantile(mean_cmip_mintemp_projs, 0.025), 
            upr_mintemp = quantile(mean_cmip_mintemp_projs, 0.975), 
            med_maxtemp= median(mean_cmip_maxtemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_maxtemp = quantile(mean_cmip_maxtemp_projs, 0.025), 
            upr_maxtemp = quantile(mean_cmip_maxtemp_projs, 0.975),
            med_precip = median(mean_cmip_seasonal_precip_projs), 
            lwr_precip = quantile(mean_cmip_seasonal_precip_projs, 0.025), 
            upr_precip = quantile(mean_cmip_seasonal_precip_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### MIN TEMPERATURE -----
ggsave(here('Figures/MinSeasonalTemp.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_mintemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_mintemp,
                                             ymax = upr_mintemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Minimum Seasonal Temperature (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(season~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### MAX TEMPERATURE -----
ggsave(here('Figures/MaxSeasonalTemp.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_maxtemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_maxtemp,
                                             ymax = upr_maxtemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Maximum Seasonal Temperature (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(season~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### PRECIPITATION -----
ggsave(here('Figures/SeasonalPrecip.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_precip, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_precip,
                                             ymax = upr_precip, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Seasonal Precipitation (mm)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(season~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_sea_norms %>%
  group_by(season, model, ssp, future, .data[[category_name]]) %>% # example: group_by(seasonCountry, climate_zo, model, ssp, future)
  summarize(mean_cmip_seasonal_precip_ratio = mean(cmip_seasonal_precip_ratio), # find mean class projection by model, ssp, and future
            mean_cmip_seasonal_mintemp_diff = mean(cmip_seasonal_mintemp_diff),
            mean_cmip_seasonal_maxtemp_diff = mean(cmip_seasonal_maxtemp_diff)) %>%
  group_by(season, future, ssp, .data[[category_name]]) %>% #example: group_by(seasonCountry, future, ssp) %>%
  filter(!is.na(mean_cmip_seasonal_mintemp_diff)) %>%
  filter(!is.na(mean_cmip_seasonal_precip_ratio)) %>%
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  summarize(med_mintemp= median(mean_cmip_seasonal_mintemp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mintemp = quantile(mean_cmip_seasonal_mintemp_diff, 0.025), 
            upr_mintemp = quantile(mean_cmip_seasonal_mintemp_diff, 0.975), 
            med_maxtemp= median(mean_cmip_seasonal_maxtemp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_maxtemp = quantile(mean_cmip_seasonal_maxtemp_diff, 0.025), 
            upr_maxtemp = quantile(mean_cmip_seasonal_maxtemp_diff, 0.975),
            med_precip = median(mean_cmip_seasonal_precip_ratio), 
            lwr_precip = quantile(mean_cmip_seasonal_precip_ratio, 0.025), 
            upr_precip = quantile(mean_cmip_seasonal_precip_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c( 245, 585)), #make ssps in right order
         future = factor(future, levels = c( 2035, 2060))) # make time periods in right order

#### MIN TEMPERATURE -----
ggsave(here('Figures/MinSeasonalTempDifference.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_mintemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_mintemp,
                                             ymax = upr_mintemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Minimum Seasonal Temperature Difference (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(season~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### MAX TEMPERATURE -----
ggsave(here('Figures/MaxSeasonalTempDifference.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_maxtemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_maxtemp,
                                             ymax = upr_maxtemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Maximum Seasonal Temperature Difference (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(season~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### PRECIPITATION -----
ggsave(here('Figures/SeasonalPrecipDifference.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_precip, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_precip,
                                             ymax = upr_precip, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c( '#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Seasonal Precipitation Difference (ratio)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(season~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)
