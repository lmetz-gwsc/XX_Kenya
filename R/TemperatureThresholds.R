# Documentation ------------------------------------------------
#Templates
#Over Temperature Threshold Count
#Last Updated May 7, 2025

#This script generates rasters and boxplots of days over a temperature threshold
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of days over the threshold in tabular format 
# NEX_GDDP CMIP6 count of days over the threshold for historic, future, and the difference 
# both from notebook XX_TemperatureThreshold
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and boxplots of days above a temperature threshold

#Project Specific Notes:
#

#use inputs to determine file names and folder names
cmip_filename = paste(temperature_metric,"_", threshold,"_threshold_cmip", sep = "")
era5_filename = paste(temperature_metric,"_", threshold,"_threshold_era5", sep = "")
foldername = paste("Figures/TemperatureThresholds_",threshold,temperature_metric,sep='')

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here(paste(foldername,"/ModelCheck",sep='')),recursive = TRUE)
dir.create(here(paste(foldername,"/PDF",sep='')),recursive = TRUE)
dir.create(here(paste(foldername,"/Rasters",sep='')),recursive = TRUE)
dir.create(here(paste(foldername,"/Tables",sep='')),recursive = TRUE)
# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_temps <- tbl(sc, in_catalog("projects", project.folder, cmip_filename))
era5_temps <- tbl(sc, in_catalog("projects", project.folder, era5_filename))


# Collect data into R Session
cmip_temps <- collect(cmip_temps)
era5_temps <- collect(era5_temps)


# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable
cmip_temps <- cmip_temps %>%
  left_join(cat.var, by=c("x","y"))

era5_temps <- era5_temps %>%
  left_join(cat.var, by=c("x","y"))


# Final Step Aggregation and Analysis ------------------------

# Look at distribution of models
# Look at distribution of models
ggsave(here(paste(foldername,'/ModelCheck/TempDiffDistribution.png',sep='')), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_temps, aes(x = model, y = over_threshold_count_diff)) + 
         facet_wrap(ssp~future)
)
# NOTES: 

# Join CMIP with ERA5 2000 data
era5_temps_2010 <- era5_temps%>%  
  filter(future == 2010) %>%
  select(x,y,mean_over_threshold_count_era5) 


temps_join <- cmip_temps %>%
  left_join(era5_temps_2010, by = c('x', 'y')) %>%
  filter(!is.na(mean_over_threshold_count_era5)) %>%
  mutate(proj_over_threshold = over_threshold_count_diff + mean_over_threshold_count_era5)

# Aggregate over models
temps_agg <- temps_join %>%
  group_by(x, y, ssp, future) %>%
  summarize(over_threshold_count = mean(proj_over_threshold), 
            mean_over_threshold_count_diff = mean(over_threshold_count_diff))

# add in era5 data 
era5_bind <- era5_temps%>%
  rename(over_threshold_count = mean_over_threshold_count_era5) %>%
  mutate(ssp = 0)

temps_bind <- temps_agg %>%
  select(x, y, ssp, future, over_threshold_count) %>%
  bind_rows(era5_bind)

# Raster Visualizations ---------------------------------

ThresholdProj <- ggplot() + 
  geom_raster(data = temps_bind, aes(x = x, y = y, fill = over_threshold_count)) + 
  facet_wrap(ssp~future, nrow=3) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
  scale_fill_continuous_sequential(pal = 'heat') + 
  labs(fill = paste('Number of days \nover ',threshold,'°C',sep=''), x = "", y = "") + 
  theme_classic()

ggsave(here(paste(foldername,'/PDF/Threshold_ProjMap.pdf',sep='')), ThresholdProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 1:6){
  Raster <- temps_bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, over_threshold_count), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste(foldername,'/Rasters/','TempThreshold_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#Difference in Projected Days over the threshold

ThresholdDiff <- ggplot() + 
  geom_raster(data = temps_agg, aes(x = x, y = y, fill = mean_over_threshold_count_diff)) + 
  facet_wrap(ssp~future) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
  scale_fill_continuous_sequential(pal = 'heat') + 
  labs(fill = paste('Difference in \nnumber of days \nover ',threshold,'°C',sep=''), x = "", y = "") + 
  theme_classic()


ggsave(here(paste(foldername,'/PDF/Threshold_DiffMap.pdf',sep='')), ThresholdDiff, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- temps_agg %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_over_threshold_count_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste(foldername,'/Rasters/','TempThreshold_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_temps %>%
  group_by(across(all_of(category_names)), future) %>% 
  drop_na()%>%
  summarize(med_overthreshold_count = mean(mean_over_threshold_count_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_temps %>%
  left_join(era5_temps_2010, by = c('x', 'y')) %>% # adding era5 normals to create projections
  drop_na()%>%
  mutate(cmip_overthreshold_count_projs = over_threshold_count_diff + mean_over_threshold_count_era5) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cmip_overthreshold_count_projs = mean(cmip_overthreshold_count_projs)) %>%
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na()%>%
  summarize(med_overthreshold_count = median(mean_cmip_overthreshold_count_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_overthreshold_count = quantile(mean_cmip_overthreshold_count_projs, 0.025), 
            upr_overthreshold_count = quantile(mean_cmip_overthreshold_count_projs, 0.975))


# Join Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060)))  # make time periods in right order


#### Over threshold -----
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_overthreshold_count", "upr_overthreshold_count")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_overthreshold_count", "lwr_overthreshold_count")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value

ThresholdProj_graph <- projection_graph(y_val = med_overthreshold_count, y_min = lwr_overthreshold_count,
                                        y_max = upr_overthreshold_count, 
                                        y_lab = paste('Number of Days ',threshold, '°C or Hotter',sep =''), 
                                        y_lab_type = "", 
                                        lim_min = Proj_min, lim_max = Proj_max, 
                                        color_pal = temp_colors_discrete)
ggsave(here(paste(foldername,'/PDF/Threshold_ProjGraph.pdf',sep='')), ThresholdProj_graph, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(comb_proj, here(paste(foldername,'/Tables/Threshold_ProjTable.csv',sep='')), row.names = FALSE)

# Table of median values
# overthreshold_count_meds <- comb_proj %>%
#   select(across(all_of(category_names)), ssp, future, med_overthreshold_count) %>%
#   mutate(overthreshold = threshold)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_temps %>%
  group_by( model, ssp, future, across(all_of(category_names))) %>% 
  summarize(mean_cmip_overthreshold_count_diff = mean(over_threshold_count_diff)) %>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>%
  drop_na()%>%
  summarize(med_overthreshold_count = median(mean_cmip_overthreshold_count_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_overthreshold_count = quantile(mean_cmip_overthreshold_count_diff, 0.025), 
            upr_overthreshold_count = quantile(mean_cmip_overthreshold_count_diff, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c( 245, 585)), #make ssps in right order
         future = factor(future, levels = c( 2035, 2060)))  # make time periods in right order

#### Threshold Differences  -----
#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_overthreshold_count", "upr_overthreshold_count")], na.rm = TRUE)
Diff_min <- min(comb_diff[, c("med_overthreshold_count", "lwr_overthreshold_count")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value

ThresholdDiff_graph <- difference_graph(yint = 0, y_val = med_overthreshold_count, y_min = lwr_overthreshold_count, 
                                        y_max = upr_overthreshold_count, 
                                        y_lab = paste('Difference in No. of Days Over ', threshold,'°C',sep=''), 
                                        y_lab_type = "", lim_min = Diff_min, lim_max = Diff_max, 
                                        color_pal = temp_colors_discrete) 

ggsave(here(paste(foldername,'/PDF/Threshold_DiffGraph.pdf',sep='')), ThresholdDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")


# Table of differences
overthreshold_count_diffs <- comb_diff %>%
  select(across(all_of(category_names)), ssp, future, med_overthreshold_count) %>%
  mutate(overthreshold = threshold)
write.csv(overthreshold_count_diffs, here(paste(foldername,'/Tables/Threshold_DiffTable.csv',sep='')), row.names = FALSE)

##### MODEL AGREEMENT MAPS -----
thresh_agr <- model_agreement_direction(cmip_temps, over_threshold_count_diff, 0, paste('Difference in No. of Days Over ', threshold,'°C',sep=''))
ggsave(here(paste(foldername,'/PDF/Threshold_ModelAgreementMap.pdf',sep='')), thresh_agr, height = 5, width =8, units = 'in', bg = "transparent")

thresh_range <- model_agreement_magnitude(dataframe = cmip_temps, metric = over_threshold_count_diff, 
                                          color = 'darkred', title = paste('Difference in No. of Days Over ', threshold,'°C Range',sep='')) 
ggsave(here(paste(foldername,'/PDF/Threshold_ModelRangeMap.pdf',sep='')), thresh_range, height = 5, width =8, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----
thresh_dist <- distribution_graph(xint = 0 , dataframe = cmip_temps, metric = over_threshold_count_diff, 
                                   xlab = paste('Difference in No. of Days Over ', threshold,'°C',sep=''), x_lab_type = "")

ggsave(here(paste(foldername,'/PDf/Threshold_DistributionGraph.pdf',sep='')), thresh_dist$graph, height = 10, width =15, units = 'in', bg = "transparent")
write.csv(thresh_dist$table, here(paste(foldername, '/Tables/ModelDistribution_summary.csv', sep = '')), row.names = FALSE)
write.csv(thresh_dist$table_qs, here(paste(foldername, '/Tables/Quantiles_summary.csv', sep = '')), row.names = FALSE)

