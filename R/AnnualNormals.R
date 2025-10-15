#Templates
#Annual Temperature Normals
#Last Updated April 28, 2025

#This script plots annual normals for ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data. 

#Inputs: 
# ERA5 normals in tabular format 
# NEX_GDDP CMIP6 normal average temperature and precipitation data in tabular format 
# both from notebook 01_Normals_Calculations
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of mean annual temperature and total annual precipitation comparing 
# the historical reference period to the future projections

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/AnnualTempNormals/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/AnnualTempNormals/PDF"),recursive = TRUE)
dir.create(here("Figures/AnnualTempNormals/Rasters"),recursive = TRUE)
dir.create(here("Figures/AnnualTempNormals/Tables"),recursive = TRUE)
dir.create(here("Figures/AnnualPrecipNormals/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/AnnualPrecipNormals/PDF"),recursive = TRUE)
dir.create(here("Figures/AnnualPrecipNormals/Rasters"),recursive = TRUE)
dir.create(here("Figures/AnnualPrecipNormals/Tables"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_normals <- tbl(sc, in_catalog('projects', project.folder, 'normals_era5_historic'))
cmip_normals <- tbl(sc, in_catalog('projects', project.folder, 'annual_normals_cmip'))

# Collect data into R Session
era5_normals <- collect(era5_normals)
cmip_normals <- collect(cmip_normals)
## Categorical Variables --------------------------------------
#join the temp and precip data to the categorical variable
cmip_normals <- cmip_normals %>%
  left_join(cat.var, by=c("x","y"))

era5_normals <- era5_normals %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future Normals and Differences  ---------------------------------

#### Data Aggregation -----
era5_normals_bind <- era5_normals %>%
  rename(mean_temp_proj = era5_mean_annual_temp,
         mean_precip_proj = era5_mean_annual_precip)


era5_normals_2010 <- era5_normals %>%
  filter(future == 2010) %>%
  select(-future)


#Precip Normals for 2010
#calculate the 95th percentile
p95 <- quantile(era5_normals_2010$era5_mean_annual_precip, 0.95, na.rm = TRUE)

AnnualPrecipNormals<- ggplot() + 
  geom_raster(data = era5_normals_2010, aes(x = x, y = y, fill = era5_mean_annual_precip)) + 
  geom_spatvector(data = shapefile_proj , fill = 'transparent', color = 'gray20') +
  geom_text(data = era5_normals_2010, x = min(era5_normals_2010$x)+1, y = min(era5_normals_2010$y), label = paste("min value = ",round(min(era5_normals_2010$era5_mean_annual_precip)), "mm", sep = ""),size=3)+
  geom_text(data = era5_normals_2010, x = min(era5_normals_2010$x)+1, y = min(era5_normals_2010$y)+0.5, label = paste("max value = ",round(max(era5_normals_2010$era5_mean_annual_precip)), "mm", sep = ""),size=3)+
  scale_fill_continuous_sequential(pal = "Blues 2",limits = c(0, p95),   # Cap upper limit; lower limit is inferred
                                   oob = scales::squish) + 
  labs(fill = 'Mean Annual \nPrecipitation (mm)', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/AnnualPrecipNormals/PDF/AnnualPrecip_2010Map.pdf'), AnnualPrecipNormals, height = 9, width =7, units = 'in', bg = "transparent")


#######################################################################################################

proj <- cmip_normals %>%
  left_join(era5_normals_2010, by = c('x', 'y')) %>%
  mutate(temp_proj = cmip_temp_diff + era5_mean_annual_temp,
         precip_proj = cmip_precip_ratio * era5_mean_annual_precip) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_temp_proj = mean(temp_proj), 
            mean_temp_diff = mean(cmip_temp_diff),
            mean_precip_proj = mean(precip_proj), 
            mean_precip_ratio = mean(cmip_precip_ratio))

bind <- proj %>%
  select(x, y, future, ssp, mean_temp_proj,mean_precip_proj) %>%
  bind_rows(era5_normals_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### TEMPERATURE -----
# Look at distribution of differences
ggsave(here('Figures/AnnualTempNormals/ModelCheck/TempDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_normals, aes(x = model, y = cmip_temp_diff)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

#Temp Projections
MeanAnnualTempProj <- ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_temp_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'heat2') + 
  labs(fill = 'Mean Annual \nTemperature (C)', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_ProjMap.pdf'), MeanAnnualTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_temp_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/AnnualTempNormals/Rasters/','MeanAnnualTemp_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
  }

#Temp Differences
MeanAnnualTempDiff <-  ggplot() + 
  geom_raster(data = proj, aes(x = x, y = y, fill = mean_temp_diff)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_diverging(pal = 'Blue-Red3') + 
  facet_wrap(ssp~future, nrow = 2) +
  labs(fill = 'Annual \nTemperature \nDifference (C)', x = "", y = "") +
  theme_classic()


ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_DiffMap.pdf'), MeanAnnualTempDiff, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% 
                          ungroup() %>%
                          select(x, y, mean_temp_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/AnnualTempNormals/Rasters/','MeanAnnualTemp_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


#### PRECIPITATION --------
# Look at distribution of differences
ggsave(here('Figures/AnnualPrecipNormals/ModelCheck/PrecipDiffDistribution.png'), height = 9, width =9, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_normals, aes(x = model, y = cmip_precip_ratio)) + 
         facet_wrap(ssp~future) + 
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
# INSERT NOTES ON WHAT YOU SEE HERE
# example: no consistent pattern of direction - about half predicting less

ggsave(here('Figures/AnnualPrecipNormals/ModelCheck/PrecipProjectionHistogram.png'), height = 7, width =12, units = 'in',
       ggplot() + 
         geom_histogram(data = proj, aes(x = mean_precip_proj)) + 
         facet_wrap(~ssp)
)

#INSERT NOTES ON WHAT YOU SEE HERE

#Precip Projections

#calculate the 95th percentile
p95_proj <- quantile(bind$mean_precip_proj, 0.95, na.rm = TRUE)

AnnualPrecipProj <- ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_precip_proj)) + 
  geom_spatvector(data = shapefile_proj , fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = "blues2",limits = c(0, p95_proj),   # Cap upper limit; lower limit is inferred
                                   oob = scales::squish) + 
  facet_wrap(ssp~future, nrow = 3) + 
  labs(fill = 'Mean Annual \nPrecipitation (mm)', x = "", y = "") +
  theme_classic()

ggsave(here('Figures/AnnualPrecipNormals/PDF/AnnualPrecip_ProjMap.pdf'), AnnualPrecipProj, height = 9, width =7, units = 'in', bg = "transparent")

for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% 
                          ungroup() %>%
                          select(x, y, mean_precip_proj), 
                        crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/AnnualPrecipNormals/Rasters/','AnnualPrecip_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


#look at the distribution of ratios
ggsave(here('Figures/AnnualPrecipNormals/ModelCheck/PrecipRatioHistogram.png'), height = 9, width =9, units = 'in',
       ggplot() + 
         geom_histogram(data = proj, aes(x = mean_precip_ratio))
       )
#INSERT NOTES ON WHAT YOU SEE HERE

#Precip Ratio
AnnualPrecipRatio <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_wrap(ssp~future, nrow = 2) + 
         labs(fill = 'Annual \nPrecipitation \nRatio', x = "", y = "") +
         theme_classic()


ggsave(here('Figures/AnnualPrecipNormals/PDF/AnnualPrecip_RatioMap.pdf'), AnnualPrecipRatio, height = 9, width =7, units = 'in', bg = "transparent")



for(i in 3:6){
  Raster <- proj %>%
    mutate(cmip_precip_percentchange= (mean_precip_ratio-1)*100) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, cmip_precip_percentchange), 
                        crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/AnnualPrecipNormals/Rasters/','AnnualPrecip_PercentChange_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_normals %>%
  group_by(across(all_of(category_names)), future) %>% #example: group_by(Country, climate_zo)
  drop_na() %>%
  summarize(med_mat = mean(era5_mean_annual_temp), # finding median value over the class
            med_map = mean(era5_mean_annual_precip)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_normals %>%
  left_join(era5_normals_2010, by = c('x', 'y', category_name)) %>% # adding era5 normals to create projections
  drop_na() %>%
  mutate(cmip_precip_projs = cmip_precip_ratio * era5_mean_annual_precip, # calculate projection
         cmip_temp_projs = cmip_temp_diff + era5_mean_annual_temp) %>% # calculate projection
  #mutate(ssp= if_else(ssp=='ssp585', 585,245)) %>%
  group_by( model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cmip_precip_projs = mean(cmip_precip_projs), # find mean class projection by model, ssp, and future
            mean_cmip_temp_projs = mean(cmip_temp_projs)) %>%
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na() %>%
  summarize(med_mat = median(mean_cmip_temp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mat = quantile(mean_cmip_temp_projs, 0.025), 
            upr_mat = quantile(mean_cmip_temp_projs, 0.975), 
            med_map = median(mean_cmip_precip_projs), 
            lwr_map = quantile(mean_cmip_precip_projs, 0.025), 
            upr_map = quantile(mean_cmip_precip_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order
  

#### TEMPERATURE -----

#determine the limits of the y axis
MAT_max <- max(comb_proj[, c("med_mat", "upr_mat")], na.rm = TRUE)
MAT_min <- min(comb_proj[, c("med_mat", "lwr_mat")], na.rm = TRUE)
#y limits are set with these values plus and minus one degree
MAT <- projection_graph(y_val = med_mat, y_min = lwr_mat, y_max = upr_mat, 
                        y_lab = 'Mean Annual Temperature (°C)', 
                        y_lab_type = "°", lim_min = MAT_min, 
                        lim_max = MAT_max, color_pal = temp_colors_discrete)

MAT
temp_tab <- comb_proj %>% 
  select(med_mat, lwr_mat, upr_mat, all_of(category_name), ssp, future)

ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_ProjGraph.pdf'), MAT, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(temp_tab, here('Figures/AnnualTempNormals/Tables/Temp_ProjTable.csv'), row.names = FALSE)


#### PRECIPITATION -----

#determine the limits of the y axis
MAP_max <- max(comb_proj[, c("med_map", "upr_map")], na.rm = TRUE)
MAP_min <- min(comb_proj[, c("med_map", "lwr_map")], na.rm = TRUE)
#y limits are set with these values plus and minus 10% of the value
MAP <- projection_graph(y_val = med_map, y_min = lwr_map, y_max = upr_map, 
                        y_lab = 'Mean Annual Precipitation (mm)', 
                        y_lab_type = "", lim_min = MAP_min, 
                        lim_max = MAP_max, color_pal = precip_colors_discrete)

MAP
precip_tab <- comb_proj %>% 
  select(med_map, lwr_map, upr_map, all_of(category_name), ssp, future)
ggsave(here('Figures/AnnualPrecipNormals/PDF/MeanAnnualPrecip_ProjGraph.pdf'), MAP, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(precip_tab, here('Figures/AnnualPrecipNormals/Tables/Precip_ProjTable.csv'), row.names = FALSE)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_normals %>%
  group_by( model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_cmip_precip_ratio = mean(cmip_precip_ratio), # find mean class projection by model, ssp, and future
            mean_cmip_temp_diff = mean(cmip_temp_diff)) %>%
  group_by( future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na() %>%
  summarize(med_mat = median(mean_cmip_temp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mat = quantile(mean_cmip_temp_diff, 0.025), 
            upr_mat = quantile(mean_cmip_temp_diff, 0.975), 
            med_map = median(mean_cmip_precip_ratio), 
            lwr_map = quantile(mean_cmip_precip_ratio, 0.025), 
            upr_map = quantile(mean_cmip_precip_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c( 245, 585)), #make ssps in right order
         future = factor(future, levels = c( 2035, 2060))) # make time periods in right order

#### TEMPERATURE -----

MATdiff_max <- max(comb_diff[, c("med_mat", "upr_mat")], na.rm = TRUE)
MATdiff_min <- if_else(min(comb_diff[, c("med_mat", "lwr_mat")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_mat", "lwr_mat")]))

MAT_diff <- difference_graph(yint = 0, y_val = med_mat, y_min = lwr_mat, y_max = upr_mat, 
                            y_lab = 'Difference in Temperature from 2010 (°C)',
                            y_lab_type = "°",
                            lim_min = MATdiff_min, lim_max = MATdiff_max,
                            color_pal = temp_colors_discrete)

MAT_diff

temp_diff <- comb_diff %>%
  select(future, med_mat, upr_mat, lwr_mat, all_of(category_name), ssp, future)
ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_DiffGraph.pdf'), MAT_diff, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(temp_diff, here('Figures/AnnualTempNormals/Tables/MeanAnnualTemp_DiffTab.csv'), row.names = FALSE)



#### PRECIPITATION -----

#covert from a ratio to a percent change
comb_diff <- comb_diff %>%
  mutate(med_map = (med_map-1)*100, upr_map = (upr_map-1)*100, lwr_map = (lwr_map-1)*100) %>%
  select(med_map, upr_map, lwr_map, all_of(category_name), future, future_ssp, ssp)

MAPdiff_max <- max(comb_diff[, c("med_map", "upr_map")], na.rm = TRUE)
MAPdiff_min <- if_else(min(comb_diff[, c("med_map", "lwr_map")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_map", "lwr_map")]))

MAP_diff <- difference_graph(yint = 0, y_val = med_map, y_min = lwr_map, y_max = upr_map, 
                             y_lab = 'Percent Change in Precipitation from 2010 (%)', 
                             y_lab_type = "%", 
                             lim_min = MAPdiff_min, lim_max = MAPdiff_max, 
                             color_pal = precip_colors_discrete)


MAP_diff

precip_diff <- comb_diff %>%
  select(all_of(category_name), future, ssp, med_map, lwr_map, upr_map)
ggsave(here('Figures/AnnualPrecipNormals/PDF/MeanAnnualPrecip_DiffGraph.pdf'), MAP_diff, height = 5, width =7, units = 'in', bg = "transparent")
write.csv(precip_diff, here('Figures/AnnualPrecipNormals/Tables/MeanAnnualPrecip_DiffTab.csv'), row.names = FALSE)


##### MODEL AGREEMENT MAPS -----
# Direction
temp_agr <- model_agreement_direction(cmip_normals, cmip_temp_diff, 0, 'annual temp difference')
ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_ModelAgreementMap.pdf'), temp_agr, height = 5, width =7, units = 'in', bg = "transparent")

precip_agr <- model_agreement_direction(cmip_normals, cmip_precip_ratio, 1, 'precipitation ratio')
ggsave(here('Figures/AnnualPrecipNormals/PDF/MeanAnnualPrecip_ModelAgreementMap.pdf'), precip_agr, height = 5, width =7, units = 'in', bg = "transparent")

# Range
temp_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = cmip_temp_diff, 
                                        color = 'darkred', title = 'annual temperature difference range') 
ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_ModelRangeMap.pdf'), temp_range, height = 5, width =7, units = 'in', bg = "transparent")

precip_range <- model_agreement_magnitude(dataframe = cmip_normals, metric = cmip_precip_ratio, 
                                        color = 'darkblue', title = 'annual precipitation ratio range') 
ggsave(here('Figures/AnnualPrecipNormals/PDF/MeanAnnualPrecip_ModelRangeMap.pdf'), precip_range, height = 5, width =7, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----
temp_dist <- distribution_graph(xint = 0 , dataframe = cmip_normals, metric = cmip_temp_diff, 
                   xlab = "Mean Annual Temperature Difference", x_lab_type = "°")

ggsave(here('Figures/AnnualTempNormals/PDF/MeanAnnualTemp_DistributionGraph.pdf'), temp_dist$graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(temp_dist$table, here('Figures/AnnualTempNormals/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(temp_dist$table_qs, here('Figures/AnnualTempNormals/Tables/Quantiles_summary.csv'), row.names = FALSE)

precip_dist <- distribution_graph(xint = 1 , dataframe = cmip_normals, metric = cmip_precip_ratio, 
                                xlab = "Mean Annual Precip Ratio", x_lab_type = "")

ggsave(here('Figures/AnnualPrecipNormals/PDF/MeanAnnualPrecip_DistributionGraph.pdf'), precip_dist$graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(precip_dist$table, here('Figures/AnnualPrecipNormals/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(precip_dist$table_qs, here('Figures/AnnualPrecipNormals/Tables/Quantiles_summary.csv'), row.names = FALSE)

