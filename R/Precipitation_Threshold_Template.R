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

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/PrecipThreshold/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/PrecipThreshold/PDF"),recursive = TRUE)
dir.create(here("Figures/PrecipThreshold/Rasters"),recursive = TRUE)
dir.create(here("Figures/PrecipThreshold/Tables"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_precipthresh <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_thresh_era5'))
cmip_precipthresh <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_thresh_cmip'))

# Collect data into R Session
era5_precipthresh <- collect(era5_precipthresh)
cmip_precipthresh <- collect(cmip_precipthresh)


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
ggsave(here('Figures/PrecipThreshold/ModelCheck/PrecipThresholdDiffDistribution.png'), height = 9, width =7, units = 'in',
ggplot() + 
  geom_boxplot(data = cmip_precipthresh, aes(x = model, y = thresh_ratio)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

PrecipThresholdProj<-ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_precipthresh_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'greens') + 
  labs(fill = 'Days\nAbove\nPrecip\nThreshold', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_ProjMap.pdf'), PrecipThresholdProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_precipthresh_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipThreshold/Rasters/PrecipThreshold_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Difference Map ----

PrecipThreshold_DiffMap <-ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_thresh_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Precip\nThreshold\nDays\nRatio', x = "", y = "") +
         theme_classic()
ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_DiffMap.pdf'), PrecipThreshold_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
proj <- proj %>%
  mutate(mean_thresh_pdiff = (mean_thresh_ratio - 1)*100)

for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_thresh_pdiff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipThreshold/Rasters/PrecipThreshold_PDiff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}




# Graph Visualizations: Projected Future Precipitation Threshold Count --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_precipthresh %>%
  group_by(across(all_of(category_names)), future) %>% #example: group_by(Country, climate_zo)
  drop_na()%>%
  summarize(med_precipthresh = mean(thresh_count_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precipthresh %>%
  left_join(era5_precipthresh_2010, by = c('x', 'y', category_name)) %>% # adding era5 precipthresh to create projections
  drop_na()%>%
  mutate(precipthresh_proj = thresh_ratio * thresh_count_era5) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_precipthresh_projs = mean(precipthresh_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na()%>%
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
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_precipthresh", "upr_precipthresh")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_precipthresh", "lwr_precipthresh")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
PrecipThresholdProj_graph <- projection_graph(y_val = med_precipthresh, y_min = lwr_precipthresh, y_max = upr_precipthresh, 
                                              y_lab = paste("Days over", precip.thresh, "mm", sep = " "), 
                                              y_lab_type = "", lim_min = Proj_min, lim_max = Proj_max, 
                                              color_pal = precip_colors_discrete)
ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_ProjGraph.pdf'), PrecipThresholdProj_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_proj, here('Figures/PrecipThreshold/Tables/PrecipThreshold_ProjTable.csv'), row.names = FALSE)
# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precipthresh %>%
  group_by(model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_thresh_ratio= mean(thresh_ratio))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na()%>%
  summarize(med_precipthresh = median(mean_thresh_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precipthresh = quantile(mean_thresh_ratio, 0.025), 
            upr_precipthresh = quantile(mean_thresh_ratio, 0.975)) %>%
  mutate(med_percent = (med_precipthresh - 1)*100, 
         lwr_percent = (lwr_precipthresh - 1)*100, 
         upr_percent = (upr_precipthresh - 1)*100)

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### Precipitation Threshold Count -----
#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_percent", "upr_percent")], na.rm = TRUE)
Diff_min <- if_else(min(comb_dif[, c("med_percent", "lwr_percent")], na.rm = TRUE)>0,0,min(comb_dif[, c("med_percent", "lwr_percent")]))

#y limits are set with these values plus 10% more on the max value

PrecipThresholdDiff_graph <- difference_graph(yint = 0, y_val = med_percent, y_min = lwr_percent, 
                                              y_max = upr_percent, 
                                              y_lab = paste('Percent difference in Number of Days Over', precip.thresh, 'mm', sep = " "), 
                                              y_lab_type = "%", lim_min = Diff_min, lim_max = Diff_max, 
                                              color_pal = precip_colors_discrete)

ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_DiffGraph.pdf'), PrecipThresholdDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_diff, here('Figures/PrecipThreshold/Tables/PrecipThreshold_DiffTable.csv'), row.names = FALSE)

##### MODEL AGREEMENT MAPS -----
precipthresh_agr <- model_agreement_direction(cmip_normals, mean_thresh_ratio, 1, paste('Future:Historic Ratio in Number of Days Over', precip.thresh, 'mm', sep = " "))
ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_ModelAgreementMap.pdf'), precipthresh_agr, height = 5, width =8, units = 'in', bg = "transparent")

precipthresh_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = mean_thresh_ratio, 
                                       color = 'darkblue', title = paste('Range in Future:Historic Ratio in Number of Days Over', precip.thresh, 'mm', sep = " ")) 
ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_ModelRangeMap.pdf'), precipthresh_range, height = 5, width =8, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----
precipthresh_dist <- distribution_graph(xint = 1, dataframe = cmip_normals, metric = mean_thresh_ratio, 
                               color = "#73d5d8", xlab = paste('Future:Historic Ratio in Number of Days Over', precip.thresh, 'mm', sep = " "), x_lab_type = "")

ggsave(here('Figures/PrecipThreshold/PDF/PrecipThreshold_DistributionGraph.pdf'), precipthresh_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(precipthresh_dist$table, here('Figures/PrecipThreshold/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(precipthresh_dist$table_qs, here('Figures/PrecipThreshold/Tables/Quantiles_summary.csv'), row.names = FALSE)

