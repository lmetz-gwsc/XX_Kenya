#Templates
#Mean Wet Day Volume
#Last Updated February 13, 2025

#This script plots the mean wet day volume (total annual precipitation/number of days it rained)
#for ERA5 data and daily NEX-GDDP CMIP6 future and historic precipitation data. 

#Inputs: 
# ERA5 Mean Wet Day Volume in tabular format 
# NEX_GDDP CMIP6 Mean Wet Day Volume in tabular format 
# both from notebook XX_MeanWetDayVolume
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of mean wet day volume comparing the historical reference period 
# to the future projections

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/MeanWetDayVolume/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/MeanWetDayVolume/PDF"),recursive = TRUE)
dir.create(here("Figures/MeanWetDayVolume/Rasters"),recursive = TRUE)
dir.create(here("Figures/MeanWetDayVolume/Tables"),recursive = TRUE)
# Session Initialization -----------------------------------------

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_wdv <- tbl(sc, in_catalog('projects', project.folder, 'wet_day_volume_era5'))
cmip_wdv <- tbl(sc, in_catalog('projects', project.folder, 'wet_day_volume_cmip'))

# Collect data into R Session
era5_wdv <- collect(era5_wdv)
cmip_wdv <- collect(cmip_wdv)


## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_wdv <- cmip_wdv %>%
  left_join(cat.var, by=c("x","y"))

era5_wdv <- era5_wdv %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future wdv and Differences  ---------------------------------

#### Data Aggregation -----
era5_wdv_bind <- era5_wdv %>%
  rename(mean_wdv_proj = mean_wdv_era5)

era5_wdv_2010 <- era5_wdv %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_wdv %>%
  left_join(era5_wdv_2010, by = c('x', 'y')) %>%
  mutate(wdv_proj = wdv_diff + mean_wdv_era5) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_wdv_proj = mean(wdv_proj), 
            mean_wdv_diff = mean(wdv_diff))

bind <- proj %>%
  select(x, y, future, ssp, mean_wdv_proj) %>%
  bind_rows(era5_wdv_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### Model Check -----
# Look at distribution of differences
ggsave(here('Figures/MeanWetDayVolume/ModelCheck/MeanWetDayVolumeDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_wdv, aes(x = model, y = wdv_diff)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

#### Projection Map ----
MeanWetDayVolumeProj<- ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_wdv_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'greens') + 
  labs(fill = 'Mean \nWet\nDay\nVolume\n(mm/day)', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_ProjMap.pdf'), MeanWetDayVolumeProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_wdv_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/MeanWetDayVolume/Rasters/MeanWetDayVolume_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Difference Map ----

MeanWetDayVolume_DiffMap <- ggplot() + 
  geom_raster(data = proj, aes(x = x, y = y, fill = mean_wdv_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_diverging(pal = 'tropic', rev = TRUE) + 
  facet_wrap(ssp~future, nrow = 2) +
  labs(fill = 'Difference\nin Mean \nWet\nDay\nVolume\n(mm/day)', x = "", y = "") +
  theme_classic()


ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_DiffMap.pdf'), MeanWetDayVolume_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_wdv_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/MeanWetDayVolume/Rasters/MeanWetDayVolume_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

# Graph Visualizations: Projected Future Mean Wet Day Volume --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_wdv %>%
  group_by(across(all_of(category_names)), future) %>% #example: group_by(Country, climate_zo)
  drop_na() %>%
  summarize(med_wdv = mean(mean_wdv_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_wdv %>%
  left_join(era5_wdv_2010, by = c('x', 'y', category_name)) %>% # adding era5 wdv to create projections
  drop_na()%>%
  mutate(wdv_proj = wdv_diff + mean_wdv_era5) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_wdv_projs = mean(wdv_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na()%>%
  summarize(med_wdv = median(mean_wdv_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_wdv = quantile(mean_wdv_projs, 0.025), 
            upr_wdv = quantile(mean_wdv_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### Mean Wet Day Volume -----
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_wdv", "upr_wdv")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_wdv", "lwr_wdv")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
WetDayVolumeProj_graph <- projection_graph(y_val = med_wdv, y_min = lwr_wdv, y_max = upr_wdv, 
                                           y_lab = "Mean Wet Day Volume (mm/day)", 
                                           y_lab_type = "", lim_min = Proj_min, lim_max = Proj_max, 
                                           color_pal = precip_colors_discrete)
ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_ProjGraph.pdf'), WetDayVolumeProj_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_proj, here('Figures/MeanWetDayVolume/Tables/MeanWetDayVolume_ProjTable.csv'), row.names = FALSE)
# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_wdv %>%
  group_by(model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_wdv_diff= mean(wdv_diff))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na()%>%
  summarize(med_wdv = median(mean_wdv_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_wdv = quantile(mean_wdv_diff, 0.025), 
            upr_wdv = quantile(mean_wdv_diff, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_wdv", "upr_wdv")], na.rm = TRUE)
Diff_min <- if_else(min(comb_diff[, c("med_wdv", "lwr_wdv")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_wdv", "lwr_wdv")]))

#y limits are set with these values plus 10% more on the max value

MeanWetDayVolumeDiff_graph <- difference_graph(yint = 0, y_val = med_wdv, y_min = lwr_wdv, 
                                               y_max = upr_wdv, y_lab = 'Mean Wet Day Volume Difference (mm/day)', 
                                               y_lab_type = "", lim_min = Diff_min, lim_max = Diff_max, 
                                               color_pal = precip_colors_discrete)

ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_DiffGraph.pdf'), MeanWetDayVolumeDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_diff, here('Figures/MeanWetDayVolume/Tables/MeanWetDayVolume_DiffTable.csv'), row.names = FALSE)

##### MODEL AGREEMENT MAPS -----
wdv_agr <- model_agreement_direction(cmip_normals, wdv_diff, 0, 'Mean Wet Day Volume Difference (mm/day)')
ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_ModelAgreementMap.pdf'), wdv_agr, height = 5, width =8, units = 'in', bg = "transparent")

wdv_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = wdv_diff, 
                                          color = 'darkblue', title = 'Mean Wet Day Volume Difference (mm/day) Range') 
ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_ModelRangeMap.pdf'), wdv_range, height = 5, width =8, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----
wdv_dist <- distribution_graph(xint = 0 , dataframe = cmip_normals, metric = wdv_diff, 
                                  color = "#73d5d8", xlab = "Mean Wet Day Volume Difference (mm/day)", x_lab_type = "")

ggsave(here('Figures/MeanWetDayVolume/PDF/MeanWetDayVolume_DistributionGraph.pdf'), wdv_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(wdv_dist$table, here('Figures/MeanWetDayVolume/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(wdv_dist$table_qs, here('Figures/MeanWetDayVolume/Tables/Quantiles_summary.csv'), row.names = FALSE)
