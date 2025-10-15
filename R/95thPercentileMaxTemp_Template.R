#Templates
#95th Percentile Heat Days
#Last Updated February 13, 2025

#This script plots the 95th Percentile Heat Days (total annual precipitation/number of days it rained)
#for ERA5 data and daily NEX-GDDP CMIP6 future and historic precipitation data. 

#Inputs: 
# ERA5 95th Percentile Heat Days in tabular format 
# NEX_GDDP CMIP6 95th Percentile Heat Days in tabular format 
# both from notebook XX_95thPercentileHeat
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of 95th Percentile Heat Days comparing the historical reference period 
# to the future projections

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/95thPercentileMaxTemp/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/95thPercentileMaxTemp/PDF"),recursive = TRUE)
dir.create(here("Figures/95thPercentileMaxTemp/Rasters"),recursive = TRUE)
dir.create(here("Figures/95thPercentileMaxTemp/Tables"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_heat95 <- tbl(sc, in_catalog('projects', project.folder, '95thpercentile_heat_era5'))
cmip_heat95 <- tbl(sc, in_catalog('projects', project.folder, '95thpercentile_heat_cmip'))
era5_thresh <- tbl(sc, in_catalog('projects', project.folder, "95thpercentile_heat_thresh_era5"))
# Collect data into R Session
era5_heat95 <- collect(era5_heat95)
cmip_heat95 <- collect(cmip_heat95)
era5_thresh <- collect(era5_thresh)

## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_heat95 <- cmip_heat95 %>%
  left_join(cat.var, by=c("x","y"))

era5_heat95 <- era5_heat95 %>%
  left_join(cat.var, by=c("x","y"))

era5_thresh <- era5_thresh %>%
  left_join(cat.var, by = c("x", "y"))

# Calculate historic 95th percentile cut-off -------
thresh_sum <- era5_thresh %>%
  group_by(across(all_of(category_names))) %>%
  summarize(historic_thresh = mean(ext_heat_thresh))

write.csv(thresh_sum, here("Figures/95thPercentileMaxTemp/Tables/HistoricHighHeatThreshold.csv"), row.names = FALSE)
# Raster Visualizations: Projected Future heat95 and Differences  ---------------------------------

#### Data Aggregation -----
era5_heat95_bind <- era5_heat95 %>%
  rename(mean_heat95_proj = mean_heat95_era5)

era5_heat95_2010 <- era5_heat95 %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_heat95 %>%
  left_join(era5_heat95_2010, by = c('x', 'y')) %>%
  mutate(heat95_proj = heat95_diff + mean_heat95_era5) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_heat95_proj = mean(heat95_proj), 
            mean_heat95_diff = mean(heat95_diff))

bind <- proj %>%
  select(x, y, future, ssp, mean_heat95_proj) %>%
  bind_rows(era5_heat95_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### 95th Percentile Heat Days -----
# Look at distribution of differences
ggsave(here('Figures/95thPercentileMaxTemp/ModelCheck/95thPercentileMaxTempDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_heat95, aes(x = model, y = heat95_diff)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

#### PROJECTION MAP ----
MaxTempProj <- ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_heat95_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'SunsetDark') + 
  labs(fill = 'Count of Days \nReaching \nHottest 5% of \nHistoric \nDays', x = "", y = "") +
  theme_classic()
       
ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_ProjMap.pdf'), MaxTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_heat95_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/95thPercentileMaxTemp/Rasters/95thPercentileMaxTemp_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### DIFFERENCE MAP ----
MaxTemp_DiffMap <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_heat95_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'blue-yellow', rev = TRUE) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Difference\nin Count of Days \nReaching \nHottest 5% of \nHistoric \nDays', x = "", y = "") +
         theme_classic()
ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_DiffMap.pdf'), MaxTemp_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_heat95_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/95thPercentileMaxTemp/Rasters/95thPercentileMaxTemp_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}




# Graph Visualizations: Projected Future 95th Percentile Heat Days --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_heat95 %>%
  group_by(across(all_of(category_names)), future) %>% #example: group_by(Country, climate_zo)
  drop_na() %>% 
  summarize(med_heat95 = mean(mean_heat95_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_heat95 %>%
  left_join(era5_heat95_2010, by = c('x', 'y', category_name)) %>% # adding era5 heat95 to create projections
  drop_na() %>%
  mutate(heat95_proj = heat95_diff + mean_heat95_era5) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_heat95_projs = mean(heat95_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na() %>% 
  summarize(med_heat95 = median(mean_heat95_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_heat95 = quantile(mean_heat95_projs, 0.025), 
            upr_heat95 = quantile(mean_heat95_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### 95th Percentile Heat Days Projection -----
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_heat95", "upr_heat95")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_heat95", "lwr_heat95")], na.rm = TRUE)
MaxTempProj_graph <- projection_graph(y_val = med_heat95, y_min = lwr_heat95, y_max = upr_heat95, 
                                      y_lab = "Number of Days Reaching Historic \n95th Percentile Max Temp", 
                                      y_lab_type = "", lim_min = Proj_min, lim_max = Proj_max, 
                                      color_pal = temp_colors_discrete)

ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_ProjGraph.pdf'), MaxTempProj_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_proj, here('Figures/95thPercentileMaxTemp/Tables/95thPercentileMaxTemp_ProjTable.csv'), row.names = FALSE)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_heat95 %>%
  group_by(model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_heat95_diff= mean(heat95_diff))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na() %>% 
  summarize(med_heat95 = median(mean_heat95_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_heat95 = quantile(mean_heat95_diff, 0.025), 
            upr_heat95 = quantile(mean_heat95_diff, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### 95th Percentile Heat Days Difference-----

#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_heat95", "upr_heat95")], na.rm = TRUE)
Diff_min <- if_else(min(comb_diff[, c("med_heat95", "lwr_heat95")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_heat95", "lwr_heat95")]))

#y limits are set with these values plus 10% more on the max value

MaxTempDiff_graph <- difference_graph(yint = 0, y_val = med_heat95, y_min = lwr_heat95, 
                                      y_max = upr_heat95, y_lab = "Difference in Number of Days \nReaching Historic 5% Hottest Days", 
                                      y_lab_type = "", lim_min = Diff_min, lim_max = Diff_max, 
                                      color_pal = temp_colors_discrete)

ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_DiffGraph.pdf'), MaxTempDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_diff, here('Figures/95thPercentileMaxTemp/Tables/95thPercentileMaxTemp_DiffTable.csv'), row.names = FALSE)

##### MODEL AGREEMENT MAPS -----
heat95_agr <- model_agreement_direction(cmip_normals, heat95_diff, 0, '95th Percentile Heat Difference')
ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_ModelAgreementMap.pdf'), heat95_agr, height = 5, width =7, units = 'in', bg = "transparent")

heat95_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = heat95_diff, 
                                          color = 'darkred', title = '95th Percentile Heat Difference Range') 
ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_ModelRangeMap.pdf'), heat95_range, height = 5, width =7, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----
heat95_dist <- distribution_graph(xint = 0 , dataframe = cmip_normals, metric = cmip_temp_diff, 
                                color = "#ff9331", xlab = "95th Percentile Heat Difference", x_lab_type = "°")

ggsave(here('Figures/95thPercentileMaxTemp/PDF/95thPercentileMaxTemp_DistributionGraph.pdf'), heat95_dist$graph, height = 10, width = 14, units = 'in', bg = "transparent")
write.csv(heat95_dist$table, here('Figures/95thPercentileMaxTemp/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(heat95_dist$table_qs, here('Figures/95thPercentileMaxTemp/Tables/Quantiles_summary.csv'), row.names = FALSE)
