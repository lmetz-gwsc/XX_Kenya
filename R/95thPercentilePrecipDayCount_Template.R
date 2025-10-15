#Templates
# 95th Percentile Precipitation Day Count
#Last Updated February 13, 2025

#This script plots the number of days reaching the historic 95th percentile daily precipitation
#event for ERA5 data and daily NEX-GDDP CMIP6 future and historic precipitation data. 

#Inputs: 
# ERA5 Heavy Precipitation Days Count metrics in tabular format 
# NEX_GDDP CMIP6 Heavy Precipitation Days Count metrics in tabular format 
# both from notebook XX_95thPercentile_Precipitation_Day_Count
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of Heavy Precipitation Days Count comparing  
# the historical reference period to the future projections

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/95thPercentilePrecipDayCount/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/95thPercentilePrecipDayCount/PDF"),recursive = TRUE)
dir.create(here("Figures/95thPercentilePrecipDayCount/Rasters"),recursive = TRUE)
dir.create(here("Figures/95thPercentilePrecipDayCount/Tables"), recursive = TRUE)
# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_precipdays <- tbl(sc, in_catalog('projects', project.folder, 'extreme_precip_days_era5'))
cmip_precipdays <- tbl(sc, in_catalog('projects', project.folder, 'extreme_precip_days_cmip'))
era5_precipthresh <- tbl(sc, in_catalog('projects', project.folder, 'extreme_precip_days_thresh_era5'))

# Collect data into R Session
era5_precipdays <- collect(era5_precipdays)
cmip_precipdays <- collect(cmip_precipdays)
era5_precipthresh <- collect(era5_precipthresh)


## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_precipdays <- cmip_precipdays %>%
  left_join(cat.var, by=c("x","y"))

era5_precipdays <- era5_precipdays %>%
  left_join(cat.var, by=c("x","y"))

era5_precipthresh <- era5_precipthresh %>%
  left_join(cat.var, by=c("x","y"))

# Calculate historic 95th percentile cut-off -------
precipthresh_sum <- era5_precipthresh %>%
  group_by(across(all_of(category_names))) %>%
  summarize(historic_thresh = mean(ext_precip_thresh))

write.csv(precipthresh_sum, here("Figures/95thPercentilePrecipDayCount/Tables/HistoricHeavyPrecipitationThreshold.csv"), row.names = FALSE)

# Raster Visualizations: Projected Future precipdays and Differences  ---------------------------------

#### Data Aggregation -----
era5_precipdays_bind <- era5_precipdays %>%
  rename(mean_precip95_proj = mean_precip95_era5)

era5_precipdays_2010 <- era5_precipdays %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_precipdays %>%
  left_join(era5_precipdays_2010, by = c('x', 'y')) %>%
  mutate(precip95_proj = precip95_ratio * mean_precip95_era5) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_precip95_proj = mean(precip95_proj), 
            mean_precip95_ratio = mean(precip95_ratio))

bind <- proj %>%
  select(x, y, future, ssp, mean_precip95_proj) %>%
  bind_rows(era5_precipdays_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### Heavy Precipitation Days Count (precip95) -----
# Look at distribution of differences
ggsave(here('Figures/95thPercentilePrecipDayCount/ModelCheck/95thPercentilePrecipDayCountDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_precipdays, aes(x = model, y = precip95_ratio)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

heavyraincountProj <-ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_precip95_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = 'Days \nReaching \n95th \n Percentile\nPrecip\nEvent', x = "", y = "") +
         theme_classic()
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_ProjMap.pdf'), heavyraincountProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_precip95_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/95thPercentilePrecipDayCount/Rasters/95thPercentilePrecipDayCount_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Difference Map ----

heavyraincount_DiffMap <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip95_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'tropic', rev = TRUE) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Difference \nin Days \nReaching \n95th \n Percentile\nPrecip\nEvent\n(Ratio)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_DiffMap.pdf'), heavyraincount_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
proj <- proj %>%
  mutate(mean_precip95_pdiff = (mean_precip95_ratio - 1)*100)

for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_precip95_pdiff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/95thPercentilePrecipDayCount/Rasters/95thPercentilePrecipDayCount_PDiff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


# Graph Visualizations: Projected Future Heavy Precipitation Days Count Metrics --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_precipdays %>%
  group_by(across(all_of(category_names)), future) %>%
  drop_na() %>%
  summarize(med_precip95 = mean(mean_precip95_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precipdays %>%
  left_join(era5_precipdays_2010, by = c('x', 'y', category_names)) %>% # adding era5 precipdays to create projections
  drop_na() %>%
  mutate(precip95_proj = precip95_ratio * mean_precip95_era5) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_precip95_projs = mean(precip95_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na() %>% 
  summarize(med_precip95 = median(mean_precip95_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precip95 = quantile(mean_precip95_projs, 0.025), 
            upr_precip95 = quantile(mean_precip95_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### Heavy Precip Days Count -----
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_precip95", "upr_precip95")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_precip95", "lwr_precip95")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
heavyraincountProj_graph <- projection_graph(y_val = med_precip95, y_min = lwr_precip95, y_max = upr_precip95, 
                                             y_lab = "Number of Days Reaching Historic \n95th Percentile Rain Day", 
                                             y_lab_type = "", lim_min = Proj_min, lim_max = Proj_max, 
                                             color_pal = precip_colors_discrete)
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_ProjGraph.pdf'), heavyraincountProj_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_proj, here('Figures/95thPercentilePrecipDayCount/Tables/95thPercentilePrecipDayCount_ProjTable.csv'), row.names = FALSE)
# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precipdays %>%
  group_by(model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_precip95_ratio= mean(precip95_ratio))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na() %>%
  summarize(med_precip95 = median(mean_precip95_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precip95 = quantile(mean_precip95_ratio, 0.025), 
            upr_precip95 = quantile(mean_precip95_ratio, 0.975)) %>%
  mutate(med_percent = (med_precip95 - 1)*100, 
         lwr_percent = (lwr_precip95 - 1)*100, 
         upr_percent = (upr_precip95 - 1)*100)

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### Heavy Precipitation Days Count -----
#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_percent", "upr_percent")], na.rm = TRUE)
Diff_min <- if_else(min(comb_diff[, c("med_percent", "lwr_percent")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_percent", "lwr_percent")]))

#y limits are set with these values plus 10% more on the max value

heavyraincountDiff_graph <- difference_graph(yint = 0, y_val = med_percent, y_min = lwr_percent, 
                                             y_max = upr_percent, y_lab = "Percent Change in Number of Days \nReaching Historic 5% Wettest Days", 
                                             y_lab_type = "%", lim_min = Diff_min, lim_max = Diff_max, 
                                             color_pal = precip_colors_discrete)

ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_DiffGraph.pdf'), heavyraincountDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_diff, here('Figures/95thPercentilePrecipDayCount/Tables/95thPercentilePrecipDayCount_DiffTable.csv'), row.names = FALSE)


##### MODEL AGREEMENT MAPS -----
precip95_agr <- model_agreement_direction(cmip_normals, precip95_ratio, 1, '95th Percentile Precip Ratio')
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_ModelAgreementMap.pdf'), precip95_agr, height = 5, width =7, units = 'in', bg = "transparent")

precip95_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = precip95_ratio, 
                                          color = 'darkred', title = '95th Percentile Precip Ratio Range') 
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_ModelRangeMap.pdf'), precip95_range, height = 5, width =7, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----
precip95_dist <- distribution_graph(xint = 1 , dataframe = cmip_normals, metric = precip95_ratio, 
                                  color = "#73d5d8", xlab = "95th Percentile Precip Ratio", x_lab_type = "")

ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_DistributionGraph.pdf'), precip95_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(heat95_dist$table, here('Figures/95thPercentilePrecipDayCount/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(heat95_dist$table_qs, here('Figures/95thPercentilePrecipDayCount/Tables/Quantiles_summary.csv'), row.names = FALSE)
