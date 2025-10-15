#Templates
# Precipitation Irregularity
#Last Updated February 13, 2025

#This script plots precipitation irregularity, 95th percentile change, and total precipitation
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
dir.create(here("Figures/PrecipitationIrregularityMetrics/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/PrecipitationIrregularityMetrics/PDF"),recursive = TRUE)
dir.create(here("Figures/PrecipitationIrregularityMetrics/Rasters"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_precipirr <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_irregularity_metrics_era5'))
cmip_precipirr <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_irregularity_metrics_cmip'))

# Collect data into R Session
era5_precipirr <- collect(era5_precipirr)
cmip_precipirr <- collect(cmip_precipirr)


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
ggsave(here('Figures/PrecipitationIrregularityMetrics/ModelCheck/PrecipitationIrregularityDiffDistribution.png'), height = 9, width =7, units = 'in',
ggplot() + 
  geom_boxplot(data = cmip_precipirr, aes(x = model, y = p95tot_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

PrecipIrrProj <- ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_p95tot_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'greens') + 
  labs(fill = 'Precipitation Irregularity\n(Prop of precip from heavy events)', x = "", y = "") +
  theme_classic()
       
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_ProjMap.pdf'), PrecipIrrProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_p95tot_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipitationIrregularityMetrics/Rasters/PrecipitationIrregularity_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

PrecipIrrDiff_Map <- ggplot() + 
  geom_raster(data = proj, aes(x = x, y = y, fill = mean_p95tot_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_diverging(pal = 'broc') + 
  facet_wrap(ssp~future, nrow = 2) +
  labs(fill = 'Precipitation \nIrregularity\n(Prop of precip \nfrom heavy events)\nDifference', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_DiffMap.pdf'), PrecipIrrDiff_Map, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_p95tot_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipitationIrregularityMetrics/Rasters/PrecipitationIrregularity_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Precipitation from Heavy Events (P95) -----
# Look at distribution of differences
ggsave(here('Figures/PrecipitationIrregularityMetrics/ModelCheck/PrecipHeavyEventsDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_precipirr, aes(x = model, y = p95_diff)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

HeavyEventsProj <-ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_p95_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = 'Precipitation from\nHeavy Events', x = "", y = "") +
         theme_classic()
       
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipHeavyEvents_ProjMap.pdf'), HeavyEventsProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_p95_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipitationIrregularityMetrics/Rasters/HeavyEvents_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Difference Map ----

HeavyEvents_DiffMap <- ggplot() + 
  geom_raster(data = proj, aes(x = x, y = y, fill = mean_p95_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_diverging(pal = 'broc') + 
  facet_wrap(ssp~future, nrow = 2) +
  labs(fill = 'Precipitation from \nHeavy Events\nDifference', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyEvents_DiffMap.pdf'), HeavyEvents_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_p95_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipitationIrregularityMetrics/Rasters/HeavyEvents_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Heavy Event Threshold (threshold) -----
# Look at distribution of differences
ggsave(here('Figures/PrecipitationIrregularityMetrics/ModelCheck/HeavyEventThreshDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_precipirr, aes(x = model, y = threshold_diff)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

HeavyEventThreshProj <-ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_threshold_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'greens') + 
  labs(fill = '95th Percentile \nDaily Precipitation (mm)', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyEventThresh_ProjMap.pdf'), HeavyEventThreshProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_threshold_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipitationIrregularityMetrics/Rasters/HeavyEventThresh_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


#### Difference Map ----

HeavyEventThresh_DiffMap <-ggplot() + 
  geom_raster(data = proj, aes(x = x, y = y, fill = mean_threshold_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_diverging(pal = 'broc') + 
  facet_wrap(ssp~future, nrow = 2) +
  labs(fill = '95th Percentile\nDaily Precipitation\nDifference', x = "", y = "") +
  theme_classic()


ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyEventThresh_DiffMap.pdf'), HeavyEventThresh_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_threshold_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipitationIrregularityMetrics/Rasters/PrecipitationIrregularity_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}
# Graph Visualizations: Projected Future Precipitation Irregularity Metrics --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_precipirr %>%
  group_by(across(all_of(category_names)), future) %>% #example: group_by(Country, climate_zo)
  drop_na()%>%
  summarize(med_p95tot = mean(mean_p95tot_era5), # finding median value over the class
            med_p95 = mean(mean_p95_era5), 
            med_threshold = mean(mean_threshold_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precipirr %>%
  left_join(era5_precipirr_2010, by = c('x', 'y', category_name)) %>% # adding era5 precipirr to create projections
  drop_na()%>%
  mutate(p95tot_proj = p95tot_diff + mean_p95tot_era5,
         p95_proj = p95_diff+ mean_p95_era5, 
         threshold_proj = threshold_diff + mean_threshold_era5) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_p95tot_projs = mean(p95tot_proj), # find mean class projection by model, ssp, and future
            mean_p95_projs = mean(p95_proj), 
            mean_threshold_projs = mean(threshold_proj)) %>%
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na()%>% 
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
#determine the limits of the y axis
PrecipIrr_max <- max(comb_proj[, c("med_p95tot", "upr_p95tot")], na.rm = TRUE)
PrecipIrr_min <- min(comb_proj[, c("med_p95tot", "lwr_p95tot")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
PrecipIrrProj_graph <- projection_graph(y_val = med_p95tot, y_min = lwr_p95tot, y_max = upr_p95tot, 
                                        y_lab = "Precipitation Irregularity \n(Prop precip from heavy events)", 
                                        y_lab_type = "", lim_min = PrecipIrr_max, lim_max = PrecipIrr_max, 
                                        color_pal = precip_colors_discrete)

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_ProjGraph.pdf'), PrecipIrrProj_graph, height = 5, width =7, units = 'in', bg = "transparent")

#### Precip from Heavy Events -----
#determine the limits of the y axis
heavy_max <- max(comb_proj[, c("med_p95", "upr_p95")], na.rm = TRUE)
heavy_min <- min(comb_proj[, c("med_p95", "lwr_p95")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
PrecipHeavyEventsProj_graph <- projection_graph(y_val = med_p95, y_min = lwr_p95, y_max = upr_p95, 
                                                y_lab = "Total Precipitation from Heavy Events (mm)", 
                                                y_lab_type = "", lim_min = heavy_max, lim_max = heavy_max, 
                                                color_pal = precip_colors_discrete)
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipHeavyEvents_ProjGraph.pdf'), PrecipHeavyEventsProj_graph, height = 5, width =7, units = 'in', bg = "transparent")

#### Heavy Event Threshold -----
#determine the limits of the y axis
thresh_max <- max(comb_proj[, c("med_threshold", "upr_threshold")], na.rm = TRUE)
thresh_min <- min(comb_proj[, c("med_threshold", "lwr_threshold")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
HeavyThreshProj_graph <- projection_graph(y_val = med_threshold, y_min = lwr_threshold, y_max = upr_threshold, 
                                          y_lab = "95th Percentile Precipitation Event Threshold (mm)", 
                                          y_lab_type = "", lim_min = thresh_max, lim_max = thresh_max, 
                                          color_pal = precip_colors_discrete)

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyThresh_ProjGraph.pdf'), HeavyThreshProj_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_proj, here("Figures/PrecipiationIrregularityMetrics/Tables/PrecipitationIrregularity_Projections.csv"), row.names = FALSE)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precipirr %>%
  group_by(model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_p95tot_diff= mean(p95tot_diff), # find mean class projection by model, ssp, and future
            mean_p95_diff = mean(p95_diff), 
            mean_threshold_diff = mean(threshold_diff)) %>%
  group_by( future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na()%>%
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
#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_p95tot", "upr_p95tot")], na.rm = TRUE)
Diff_min <- if_else(min(comb_diff[, c("med_p95tot", "lwr_p95tot")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_p95tot", "lwr_p95tot")]))

#y limits are set with these values plus 10% more on the max value

PrecipIrrDiff_graph <- difference_graph(yint = 0, y_val = med_p95tot, y_min = lwr_p95tot, 
                                        y_max = upr_percent, 
                                        y_lab = 'Difference in Precipitation Irregularity', 
                                        y_lab_type = "", lim_min = Diff_min, lim_max = Diff_max, 
                                        color_pal = precip_colors_discrete)

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_DiffGraph.pdf'), PrecipIrrDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")
#### Precipitation from Heavy Events -----
#determine the limits of the y axis
p95_max <- max(comb_diff[, c("med_p95", "upr_p95")], na.rm = TRUE)
p95_min <- if_else(min(comb_diff[, c("med_p95", "lwr_p95")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_p95", "lwr_p95")]))

#y limits are set with these values plus 10% more on the max value

HeavyEventsDiff_graph <- difference_graph(yint = 0, y_val = med_p95, y_min = lwr_p95, 
                                          y_max = upr_percent, 
                                          y_lab = 'Difference in Total Precipitation from Heavy Events (mm)', 
                                          y_lab_type = "", lim_min = p95_min, lim_max = p95_max, 
                                          color_pal = precip_colors_discrete)

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipHeavyEvents_DiffGraph.pdf'), HeavyEventsDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")

#### Heavy Event Threshold -----
#determine the limits of the y axis
thresh_max_diff <- max(comb_diff[, c("med_threshold", "upr_threshold")], na.rm = TRUE)
thresh_min_diff <- if_else(min(comb_diff[, c("med_threshold", "lwr_threshold")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_threshold", "lwr_threshold")]))

#y limits are set with these values plus 10% more on the max value

HeavyThreshDiff_graph <- difference_graph(yint = 0, y_val = med_threshold, y_min = lwr_threshold, 
                                          y_max = upr_threshold, 
                                          y_lab = 'Difference in 95th Percentile Precipitation Event Threshold (mm)', 
                                          y_lab_type = "", lim_min = thresh_max_diff, lim_max = thresh_max_diff, 
                                          color_pal = precip_colors_discrete)

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyThresh_DiffGraph.pdf'), HeavyThreshDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")

write.csv(comb_diff, here('Figures/PrecipitationIrregularityMetrics/Tables/PrecipitationIrregularityDifferences.csv'), row.names = FALSE)


##### MODEL AGREEMENT MAPS -----
# Precip Irregularity
precipirr_agr <- model_agreement_direction(cmip_normals, p95tot_diff, 0, "Difference in Precipitation Irregularity")
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_ModelAgreementMap.pdf'), precipirr_agr, height = 8, width =7, units = 'in', bg = "transparent")

precipirr_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = p95tot_diff, 
                                                color = 'darkblue', title = "Range of Difference in Precipitation Irregularity") 
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_ModelRangeMap.pdf'), precipirr_range, height = 8, width =7, units = 'in', bg = "transparent")

# Total Precipitation from Heavy Events
HeavyEvents_agr <- model_agreement_direction(cmip_normals, p95_diff, 0, "Difference in Total Precipitation from Heavy Events (mm)")
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyEvents_ModelAgreementMap.pdf'), HeavyEvents_agr, height = 5, width =8, units = 'in', bg = "transparent")

HeavyEvents_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = p95_diff, 
                                                color = 'darkblue', title = "Range of Difference in Total Precipitation from Heavy Events (mm)") 
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyEvents_ModelRangeMap.pdf'), HeavyEvents_range, height = 5, width =8, units = 'in', bg = "transparent")

# Heavy Event Threshold
HeavyThresh_agr <- model_agreement_direction(cmip_normals, threshold_diff, 0, "Difference in 95th Percentile Precipitation Event Threshold (mm)")
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyThresh_ModelAgreementMap.pdf'), HeavyThresh_agr, height = 5, width =8, units = 'in', bg = "transparent")

HeavyThresh_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = threshold_diff, 
                                                color = 'darkblue', title = "Range of Difference in 95th Percentile Precipitation Event Threshold (mm)") 
ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyThresh_ModelRangeMap.pdf'), HeavyThresh_range, height = 5, width =8, units = 'in', bg = "transparent")
##### DISTRIBUTION PLOTS ----
# Precipitation Irregularity
precipirr_dist <- distribution_graph(xint = 0, dataframe = cmip_normals, metric = p95tot_diff, 
                                        color = "#73d5d8", xlab = "Difference in Precipitation Irregularity", x_lab_type = "")

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/PrecipitationIrregularity_DistributionGraph.pdf'), precipirr_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(precipirr_dist$table, here('Figures/PrecipitationIrregularityMetrics/Tables/PrecipIrregularity_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(precipirr_dist$table_qs, here('Figures/PrecipitationIrregularityMetrics/Tables/PrecipIrregularity_Quantiles_summary.csv'), row.names = FALSE)

# Precipitation from Heavy Events
HeavyEvents_dist <- distribution_graph(xint = 0, dataframe = cmip_normals, metric = p95_diff, 
                                      color = "#73d5d8", xlab = "Difference in Total Precipitation from Heavy Events (mm)",
                                      x_lab_type = "")

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyEvents_DistributionGraph.pdf'), HeavyEvents_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(HeavyEvents_dist$table, here('Figures/PrecipitationIrregularityMetrics/Tables/HeavyEventsModelDistribution_summary.csv'), row.names = FALSE)
write.csv(HeavyEvents_dist$table_qs, here('Figures/PrecipitationIrregularityMetrics/Tables/HeavyEventsQuantiles_summary.csv'), row.names = FALSE)


# Heavy Event Threshold
HeavyThresh_dist <- distribution_graph(xint = 1, dataframe = cmip_normals, metric = threshold_diff, 
                                        color = "#73d5d8", xlab = "Difference in 95th Percentile Precipitation Event Threshold (mm)", x_lab_type = "")

ggsave(here('Figures/PrecipitationIrregularityMetrics/PDF/HeavyThresh_DistributionGraph.pdf'), HeavyThresh_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(HeavyThresh_dist$table, here('Figures/PrecipitationIrregularityMetrics/Tables/HeavyThreshModelDistribution_summary.csv'), row.names = FALSE)
write.csv(HeavyThresh_dist$table_qs, here('Figures/PrecipitationIrregularityMetrics/Tables/HeavyThreshQuantiles_summary.csv'), row.names = FALSE)