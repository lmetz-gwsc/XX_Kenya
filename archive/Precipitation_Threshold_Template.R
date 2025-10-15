#Templates
#Precipitation Threshold Daily Count
#Last Updated March 4, 2025

#This script plots the number of days reaching or exceeding a predefined daily precipitation threshold
#for ERA5 data and daily NEX-GDDP CMIP6 future and historic precipitation data. 

#Inputs: 
# ERA5 Precipitation Threshold Count in tabular format 
# NEX_GDDP CMIP6 Precipitation Threshold Count in tabular format 
# both from notebook XX_Precipitation_Threshold
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of the number of days reaching or exceeding a given precipiation
# threshold comparing the historical reference period to the future projections

#Project Specific Notes:
#


# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_precipthresh <- tbl(sc, in_catalog('projects', project.folder, 'wet_day_volume_era5'))
cmip_precipthresh <- tbl(sc, in_catalog('projects', project.folder, 'wet_day_volume_cmip'))

# Collect data into R Session
era5_precipthresh <- collect(era5_precipthresh)
cmip_precipthresh <- collect(cmip_precipthresh)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)


#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_precipthresh %>%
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
cmip_precipthresh <- cmip_precipthresh %>%
  left_join(cat.var, by=c("x","y"))

era5_precipthresh <- era5_precipthresh %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future precipthresh and Differences  ---------------------------------

#### Data Aggregation -----
era5_precipthresh_bind <- era5_precipthresh %>%
  rename(mean_precipthresh_proj = thresh_count_era5)

era5_precipthresh_2010 <- era5_precipthresh %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_precipthresh %>%
  left_join(era5_precipthresh_2010, by = c('x', 'y')) %>%
  mutate(precipthresh_proj = thresh_ratio * thresh_count_era5) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_precipthresh_proj = mean(precipthresh_proj), 
            mean_thresh_ratio = mean(thresh_ratio))

bind <- proj %>%
  select(x, y, future, ssp, mean_precipthresh_proj) %>%
  bind_rows(era5_precipthresh_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### Heavy Precipitation Days Count (precipthresh) -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_precipthresh, aes(x = model, y = thresh_ratio)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

ggsave(here('Figures/PrecipitationThresholdProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_precipthresh_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = 'Days\nAbove\nPrecip\nThreshold', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/PrecipitationThresholdDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_thresh_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Precip\nThreshold\nDays\nRatio', x = "", y = "") +
         theme_classic()
)



# Graph Visualizations: Projected Future Precipitation Threshold Count --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_precipthresh %>%
  group_by(.data[[category_name]], future) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_precipthresh = mean(thresh_count_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precipthresh %>%
  left_join(era5_precipthresh_2010, by = c('x', 'y', category_name)) %>% # adding era5 precipthresh to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(precipthresh_proj = thresh_ratio * thresh_count_era5) %>% # calculate projection
  group_by(model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_precipthresh_projs = mean(precipthresh_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_precipthresh_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
  summarize(med_precipthresh = median(mean_precipthresh_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precipthresh = quantile(mean_precipthresh_projs, 0.025), 
            upr_precipthresh = quantile(mean_precipthresh_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### Precipitation Threshold Count -----
ggsave(here('Figures/PrecipitationThreshold_Class.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_precipthresh, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_precipthresh,
                                             ymax = upr_precipthresh, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Days Above Precip Threshold', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precipthresh %>%
  group_by(model, ssp, future, .data[[category_name]]) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_thresh_ratio= mean(thresh_ratio))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, .data[[category_name]]) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_thresh_ratio)) %>%
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  summarize(med_precipthresh = median(mean_thresh_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precipthresh = quantile(mean_thresh_ratio, 0.025), 
            upr_precipthresh = quantile(mean_thresh_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### PrecipitationThreshold Count -----
ggsave(here('Figures/PrecipitationThreshold_DifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_hline(yintercept = 1) + 
         geom_point(data = comb_diff, aes(x = future, y = med_precipthresh, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_precipthresh,
                                             ymax = upr_precipthresh, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Days Above Precip Threshold \nFuture:Historic Ratio', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

