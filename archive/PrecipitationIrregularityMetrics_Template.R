#Templates
# Precipitation Irregularity
#Last Updated February 13, 2025

#This script plots precipitation irregulariry, 95th percentile change, and total precipitation
#from heavy events for ERA5 data and daily NEX-GDDP CMIP6 future and historic average precipitation data. 

#Inputs: 
# ERA5 precipitation irregularity metrics in tabular format 
# NEX_GDDP CMIP6 precipitation irregularity metrics in tabular format 
# both from notebook XX_Precipitation_Irregularity_Metrics
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of precipitation irregularity, 95th percentile change, and total
# precipitation from heavy events comparing  the historical reference period to the 
# future projections

#Project Specific Notes:
#

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_precipirr <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_irregularity_metrics_era5'))
cmip_precipirr <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_irregularity_metrics_cmip'))

# Collect data into R Session
era5_precipirr <- collect(era5_precipirr)
cmip_precipirr <- collect(cmip_precipirr)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_precipirr %>%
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
cmip_precipirr <- cmip_precipirr %>%
  left_join(cat.var, by=c("x","y"))

era5_precipirr <- era5_precipirr %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future precipirr and Differences  ---------------------------------

#### Data Aggregation -----
era5_precipirr_bind <- era5_precipirr %>%
  rename(mean_p95tot_proj = mean_p95tot_era5,
         mean_p95_proj = mean_p95_era5, 
         mean_threshold_proj = mean_threshold_era5)

era5_precipirr_2010 <- era5_precipirr %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_precipirr %>%
  left_join(era5_precipirr_2010, by = c('x', 'y')) %>%
  mutate(p95tot_proj = p95tot_diff + mean_p95tot_era5,
         p95_proj = p95_diff+ mean_p95_era5, 
         threshold_proj = threshold_diff + mean_threshold_era5) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_p95tot_proj = mean(p95tot_proj), 
            mean_p95tot_diff = mean(p95tot_diff),
            mean_p95_proj = mean(p95_proj), 
            mean_p95_diff = mean(p95_diff), 
            mean_threshold_proj = mean(threshold_proj), 
            mean_threshold_diff = mean(threshold_diff))

bind <- proj %>%
  select(x, y, future, ssp, mean_p95tot_proj,mean_p95_proj, mean_threshold_proj) %>%
  bind_rows(era5_precipirr_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### Precipitation Irregularity (P95Tot) -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_precipirr, aes(x = model, y = p95tot_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

ggsave(here('Figures/PrecipitationIrrProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_p95tot_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = 'Precipitation Irregularity\n(Prop of precip from heavy events)', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/PrecipitationIrrDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_p95tot_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'broc') + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Precipitation \nIrregularity\n(Prop of precip \nfrom heavy events)\nDifference', x = "", y = "") +
         theme_classic()
)

#### Precipitation from Heavy Events (P95) -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_precipirr, aes(x = model, y = p95_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

ggsave(here('Figures/PrecipFromHeavyEventsProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_p95_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = 'Precipitation from\nHeavy Events', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/PrecipFromHeavyEventsDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_p95_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'broc') + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Precipitation from \nHeavy Events\nDifference', x = "", y = "") +
         theme_classic()
)

#### Heavy Event Threshold (threshold) -----
# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_precipirr, aes(x = model, y = threshold_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

ggsave(here('Figures/HeavyEventThresholdProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_threshold_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = '95th Percentile \nDaily Precipitation (mm)', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/HeavyEventThresholdDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_threshold_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'broc') + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = '95th Percentile\nDaily Precipitation\nDifference', x = "", y = "") +
         theme_classic()
)

# Graph Visualizations: Projected Future Precipitation Irregularity Metrics --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_precipirr %>%
  group_by(.data[[category_name]], future) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_p95tot = mean(mean_p95tot_era5), # finding median value over the class
            med_p95 = mean(mean_p95_era5), 
            med_threshold = mean(mean_threshold_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precipirr %>%
  left_join(era5_precipirr_2010, by = c('x', 'y', category_name)) %>% # adding era5 precipirr to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(p95tot_proj = p95tot_diff + mean_p95tot_era5,
         p95_proj = p95_diff+ mean_p95_era5, 
         threshold_proj = threshold_diff + mean_threshold_era5) %>% # calculate projection
  group_by(model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_p95tot_projs = mean(p95tot_proj), # find mean class projection by model, ssp, and future
            mean_p95_projs = mean(p95_projs), 
            mean_threshold_projs = mean(threshold_proj)) %>%
  group_by(future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_p95tot_projs)) %>%
  filter(!is.na(mean_p95_projs)) %>%
  filter(!is.na(mean_threshold_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
  summarize(med_p95tot = median(mean_p95tot_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_p95tot = quantile(mean_p95tot_projs, 0.025), 
            upr_p95tot = quantile(mean_p95tot_projs, 0.975), 
            med_p95 = median(mean_p95_projs), 
            lwr_p95 = quantile(mean_p95_projs, 0.025), 
            upr_p95 = quantile(mean_p95_projs, 0.975),
            med_threshold = median(mean_threshold_projs), 
            lwr_threshold = quantile(mean_threshold_projs, 0.025), 
            upr_threshold = quantile(mean_threshold_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### Precipitation Irregularity -----
ggsave(here('Figures/PrecipitationIrregularity_Class.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_p95tot, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_p95tot,
                                             ymax = upr_p95tot, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Precipitation Irregularity \n(Proportion of precip from heavy events)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### Precip from Heavy Events -----
ggsave(here('Figures/PrecipFromHeavyEvents_Class.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_p95, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_p95,
                                             ymax = upr_p95, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Precipitation from Heavy Events (mm)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


#### Heavy Event Threshold -----
ggsave(here('Figures/HeavyEventThreshold_Class.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_threshold, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_threshold,
                                             ymax = upr_threshold, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = '95th Percentile Daily Event Threshold (mm)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted')))

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precipirr %>%
  group_by(model, ssp, future, .data[[category_name]]) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_p95tot_diff= mean(p95tot_diff), # find mean class projection by model, ssp, and future
            mean_p95_diff = mean(p95_diff), 
            mean_threshold_diff = mean(threshold_diff)) %>%
  group_by( future, ssp, .data[[category_name]]) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_p95tot_diff)) %>%
  filter(!is.na(mean_p95_diff)) %>%
  filter(!is.na(mean_threshold_diff)) %>%
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  summarize(med_p95tot = median(mean_p95tot_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_p95tot = quantile(mean_p95tot_diff, 0.025), 
            upr_p95tot = quantile(mean_p95tot_diff, 0.975), 
            med_p95 = median(mean_p95_diff), 
            lwr_p95 = quantile(mean_p95_diff, 0.025), 
            upr_p95 = quantile(mean_p95_diff, 0.975), 
            med_threshold = median(mean_threshold_diff), 
            lwr_threshold = quantile(mean_threshold_diff, 0.025), 
            upr_threshold = quantile(mean_threshold_diff, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### Precipitation Irregularity -----
ggsave(here('Figures/PrecipitationIrregularity_DifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_p95tot, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_p95tot,
                                             ymax = upr_p95tot, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Precipitation Irregularity Difference', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### Precipitation from Heavy Events -----
ggsave(here('Figures/PrecipfromHeavyEvents_DifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_p95, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_p95,
                                             ymax = upr_p95, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c( '#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Precipitation from Heavy Events Difference (mm)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### Heavy Event Threshold -----
ggsave(here('Figures/HeavyEventThreshold_DifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_threshold, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_threshold,
                                             ymax = upr_threshold, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c( '#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = '95th Percentile Daily Event Threshold Difference (mm)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)
