#Templates
#Seasonal Normals
#Last Updated May 5, 2025

#This script plots seasonal normals for ERA5 data and NEX-GDDP CMIP6 future and historic temperature and precipitation data. 

#Inputs: 
# ERA5 seasonal normals in tabular format 
# NEX_GDDP CMIP6 seasonal normal max and min temperature and precipitation data in tabular format 
# both from notebook XX_Seasonal_Normals_Calculations
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of seasonal temperature (min, max) and seasonal precipitation comparing 
# the historical reference period to the future projections

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/SeasonalTempNormals/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/SeasonalTempNormals/PDF"),recursive = TRUE)
dir.create(here("Figures/SeasonalTempNormals/Rasters"),recursive = TRUE)
dir.create(here("Figures/SeasonalTempNormals/Tables"),recursive = TRUE)
dir.create(here("Figures/SeasonalPrecipNormals/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/SeasonalPrecipNormals/PDF"),recursive = TRUE)
dir.create(here("Figures/SeasonalPrecipNormals/Rasters"),recursive = TRUE)
dir.create(here("Figures/SeasonalPrecipNormals/Tables"),recursive = TRUE)
# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_sea_norms <- tbl(sc, in_catalog('projects', project.folder, 'seasonal_normals_era5_historic'))
cmip_sea_norms <- tbl(sc, in_catalog('projects', project.folder, 'seasonal_normals_cmip'))

# Collect data into R Session
era5_sea_norms <- collect(era5_sea_norms)
cmip_sea_norms <- collect(cmip_sea_norms)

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
  group_by(x, y, future, ssp, season) %>%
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
ggsave(here('Figures/SeasonalTempNormals/ModelCheck/MinTempDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_sea_norms, aes(x = model, y = cmip_seasonal_mintemp_diff)) + 
         facet_wrap(season ~ ssp + future)  +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)

#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

#Minimum Temp Projections
MinTempProj<-ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = min_temp_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(season ~ ssp + future)  +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(fill = 'Seasonal Min \nTemperature (C)', x = "", y = "") +
         theme_classic()
       

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMinTemp_ProjMap.pdf'), MinTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
seasons_out = unique(bind$season)
for(i in 1:6){
  for(j in 1:length(seasons_out)){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i] & season == seasons_out[j])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, min_temp_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/SeasonalTempNormals/Rasters/',
                                        'SeasonalMinTemp_Proj_',seasons_out[j], 
                                        '_', futures$Time[i],'_',futures$ssp[i],
                                        '.tif',sep="")), overwrite=TRUE)
}}

#Min Temp Differences
MinTempDiff<- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = min_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Blue-Red3') + 
         facet_wrap(season ~ ssp + future)  +
         labs(fill = 'Seasonal Min \nTemperature \nDifference (C)', x = "", y = "") +
         theme_classic()


ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMinTemp_DiffMap.pdf'), MinTempDiff, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  for(j in 1:length(seasons_out)){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i] & season == seasons_out[j])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, min_temp_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/SeasonalTempNormals/Rasters/',
                                        'SeasonalMinTemp_Diff_', seasons_out[j], 
                                        '_', futures$Time[i],'_',futures$ssp[i],
                                        '.tif',sep="")), overwrite=TRUE)
}}

#### MAX TEMPERATURE -----
# Look at distribution of differences
ggsave(here('Figures/SeasonalTempNormals/ModelCheck/MaxTempDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_sea_norms, aes(x = model, y = cmip_seasonal_maxtemp_diff)) + 
         facet_wrap(season ~ ssp + future)  +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)

#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

MaxTempProj<-ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = max_temp_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(season ~ ssp + future)  +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(fill = 'Seasonal Max \nTemperature (C)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMaxTemp_ProjMap.pdf'), MaxTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 1:6){
  for(j in 1:length(seasons_out)){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i] & season == seasons_out[j])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, max_temp_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/SeasonalTempNormals/Rasters/',
                                        'SeasonalMaxTemp_Proj_',seasons_out[j], 
                                        '_', futures$Time[i],'_',futures$ssp[i],
                                        '.tif',sep="")), overwrite=TRUE)
}}


# Max Temp Differences
MaxTempDiff <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = max_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Blue-Red3') + 
         facet_wrap(season ~ ssp + future)  +
         labs(fill = 'Seasonal Max \nTemperature \nDifference (C)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMaxTemp_DiffMap.pdf'), MaxTempDiff, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  for (j in 1:length(seasons_out)){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i] & season == seasons_out[j])
  
  Raster_export <- rast(Raster %>% 
                          ungroup() %>%
                          select(x, y, max_temp_diff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/SeasonalTempNormals/Rasters/',
                                        'SeasonalMaxTemp_Diff_',seasons_out[j], 
                                        '_', futures$Time[i],'_',futures$ssp[i],
                                        '.tif',sep="")), overwrite=TRUE)
}}

#### PRECIPITATION --------
# Look at distribution of differences
ggsave(here('Figures/SeasonalPrecipNormals/ModelCheck/PrecipRatioDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_sea_norms, aes(x = model, y = cmip_seasonal_precip_ratio)) + 
         facet_wrap(season ~ ssp + future)  + 
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)

# INSERT NOTES ON WHAT YOU SEE HERE
# example: no consistent pattern of direction - about half predicting less

ggsave(here('Figures/SeasonalPrecipNormals/ModelCheck/Precip_ProjHist.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_histogram(data = proj, aes(x = mean_precip_proj)) + 
         facet_wrap(season~ssp+future)
)

#INSERT NOTES ON WHAT YOU SEE HERE

#Seasonal Precip
SeasonalPrecipProj<-ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_precip_proj)) + 
         geom_spatvector(data = shapefile_proj , fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_sequential(pal = 'blues2') + 
         facet_wrap(season ~ ssp + future) + 
         labs(fill = 'Mean Seasonal \nPrecipitation (mm)', x = "", y = "") +
         theme_classic()       

ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_ProjMap.pdf'), SeasonalPrecipProj, height = 9, width =7, units = 'in', bg = "transparent")

for(i in 1:6){
  for(j in 1:length(seasons_out)){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i] & season == seasons_out[j])
  
  Raster_export <- rast(Raster %>% ungroup %>%
                          select(x, y, mean_precip_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/SeasonalPrecipNormals/Rasters/',
                                        'SeasonalPrecip_Proj_',seasons_out[j], 
                                        '_', futures$Time[i],'_',futures$ssp[i],
                                        '.tif',sep="")), overwrite=TRUE)
}}

#Precipitation Ratio

#look at the distribution of ratios
ggsave(here('Figures/SeasonalPrecipNormals/ModelCheck/Precip_RatioHist.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_histogram(data = proj, aes(x = mean_precip_ratio))+ 
         facet_wrap(season~ssp+future)
)

#INSERT NOTES ON WHAT YOU SEE HERE

SeasonalPrecipRatio<-ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_wrap(season ~ ssp + future) + 
         labs(fill = 'Annual \nPrecipitation \nRatio', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_RatioMap.pdf'), SeasonalPrecipRatio, height = 9, width =7, units = 'in', bg = "transparent")

for(i in 3:6){
  for(j in 1:length(seasons_out)){
  Raster <- proj %>%
    mutate(cmip_precip_percentchange= (mean_precip_ratio-1)*100) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i] & season == seasons_out[j])
  
  Raster_export <- rast(Raster %>% ungroup %>%
                          select(x, y, cmip_precip_percentchange), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/SeasonalPrecipNormals/Rasters/',
                                        'SeasonalPrecip_PercentChange_',seasons_out[j], 
                                        '_', futures$Time[i],'_',futures$ssp[i],
                                        '.tif',sep="")), overwrite=TRUE)
}}




# Graph Visualizations: Projected Future Seasonal Normals ---------------------------------

#### Data Aggregation  -----
# Determine if one or two categorical variables for faceting of graphs
facet1 <- sym(category_name)
facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
# Calculate ERA5 values by class
era5_proj_1 <- era5_sea_norms %>%
  group_by(season, across(all_of(category_names)), future) %>% #example: group_by(seasonCountry, climate_zo)
  drop_na()%>%
  summarize(med_mintemp= mean(era5_seasonal_min_temp),
            med_maxtemp= mean(era5_seasonal_max_temp),# finding median value over the class
            med_precip = mean(era5_mean_seasonal_precip)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_sea_norms %>%
  left_join(era5_sea_norms_2010, by = c('x', 'y', 'season', category_name)) %>% # adding era5 sea_norms to create projections
  drop_na()%>%
  mutate(cmip_seasonal_precip_projs = cmip_seasonal_precip_ratio * era5_mean_seasonal_precip, # calculate projection
         cmip_mintemp_projs = cmip_seasonal_mintemp_diff + era5_seasonal_min_temp,
         cmip_maxtemp_projs = cmip_seasonal_maxtemp_diff + era5_seasonal_max_temp) %>% # calculate projection
  group_by(season, model, ssp, future, across(all_of(category_names))) %>% #example: group_by(seasonCountry, model, ssp, future)
  summarize(mean_cmip_seasonal_precip_projs = mean(cmip_seasonal_precip_projs), # find mean class projection by model, ssp, and future
            mean_cmip_mintemp_projs = mean(cmip_mintemp_projs),
            mean_cmip_maxtemp_projs = mean(cmip_maxtemp_projs)) %>%
  group_by(season, future, ssp, across(all_of(category_names))) %>% #example:  group_by(seasonCountry, future, ssp)
  drop_na()%>%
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

#determine the limits of the y axis
MinTemp_max <- max(comb_proj[, c("med_mintemp", "upr_mintemp")], na.rm = TRUE)
MinTemp_min <- min(comb_proj[, c("med_mintemp", "lwr_mintemp")], na.rm = TRUE)
#y limits are set with these values plus and minus one degree

MinTemp_graph_hold <- ggplot() +  
  geom_point(data = comb_proj[which(comb_proj$ssp==0),], aes(x = future, y = med_mintemp, color = future_ssp),  
             position = position_dodge(0.9), stat = 'identity', size = 5) +
  geom_crossbar(data = comb_proj, aes(x = future, y= med_mintemp, ymin = lwr_mintemp,
                                      ymax = upr_mintemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_mintemp, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_mintemp, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  geom_text(data = comb_proj[which(comb_proj$ssp==0),], 
            aes(x = future, y = med_mintemp, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1, family = "mono") +
  scale_color_manual(values = temp_colors_discrete) + scale_fill_manual(values = temp_colors_discrete) +  
  labs(x = 'Time Period', y = 'Minimum Seasonal Temperature (°C)', color = 'Time Period') +
  scale_y_continuous(labels = ~ paste0(.x, "°"), limits = c(MinTemp_min, MinTemp_max+10))+
  theme_classic() + 
  theme(text = element_text(family = "sans", size =10),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text(family ="mono", size=11,  color ="#000000", face = 'bold'),
        axis.text = element_text(size=10, color = "#636363"),
        legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))

# Create graph with facets
if (is.null(facet2)) {
  MinTemp_graph <- MinTemp_graph_hold +
    facet_wrap(vars(season, !!facet1), ncol = cat.no)
} else {
  MinTemp_graph <- MinTemp_graph_hold + 
    facet_grid(rows = vars(season, !!facet1), # NB. Change this if more divisions in facet1 than 2
               cols = vars(!!facet2)) }

mintemp_tab <- comb_proj %>%
  select(season, med_mintemp, lwr_mintemp, upr_mintemp, future, ssp, all_of(category_name)) %>%
  ungroup()
ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMinTemp_ProjGraph.pdf'), MinTemp_graph, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(mintemp_tab, here('Figures/SeasonalTempNormals/Tables/SeasonalMinTemp_ProjTable.csv'), row.names = FALSE)

#### MAX TEMPERATURE -----

#determine the limits of the y axis
MaxTemp_max <- max(comb_proj[, c("med_maxtemp", "upr_maxtemp")], na.rm = TRUE)
MaxTemp_min <- min(comb_proj[, c("med_maxtemp", "lwr_maxtemp")], na.rm = TRUE)
#y limits are set with these values plus and minus one degree

MaxTemp_graph_hold <- ggplot() +  
  geom_point(data = comb_proj[which(comb_proj$ssp==0),], aes(x = future, y = med_maxtemp, color = future_ssp),  
             position = position_dodge(0.9), stat = 'identity', size = 5) +
  geom_crossbar(data = comb_proj, aes(x = future, y= med_maxtemp, ymin = lwr_maxtemp,
                                      ymax = upr_maxtemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_maxtemp, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_maxtemp, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  geom_text(data = comb_proj[which(comb_proj$ssp==0),], 
            aes(x = future, y = med_maxtemp, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1, family = "mono") +
  scale_color_manual(values = temp_colors_discrete) + scale_fill_manual(values = temp_colors_discrete) +  
  labs(x = 'Time Period', y = 'Maximum Seasonal Temperature (°C)', color = 'Time Period') +
  scale_y_continuous(labels = ~ paste0(.x, "°"), limits = c(MaxTemp_min, MaxTemp_max+10))+
  theme_classic() + 
  theme(text = element_text(family = "sans", size =10),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text(family ="mono", size=11,  color ="#000000", face = 'bold'),
        axis.text = element_text(size=10, color = "#636363"),
        legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))

# Create graph with facets
if (is.null(facet2)) {
  MaxTemp_graph <- MaxTemp_graph_hold +
    facet_wrap(vars(season, !!facet1), ncol = cat.no)
} else {
  MaxTemp_graph <- MaxTemp_graph_hold + 
    facet_grid(rows = vars(season, !!facet1),
               cols = vars(!!facet2)) }

maxtemp_tab <- comb_proj %>%
  select(season, med_maxtemp, lwr_maxtemp, upr_maxtemp, future, ssp, all_of(category_name)) %>%
  ungroup()
ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMaxTemp_ProjGraph.pdf'), MaxTemp_graph, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(maxtemp_tab, here('Figures/SeasonalTempNormals/Tables/SeasonalMaxTemp_ProjTable.csv'), row.names = FALSE)
#### PRECIPITATION -----

#determine the limits of the y axis
Precip_max <- max(comb_proj[, c("med_precip", "upr_precip")], na.rm = TRUE)
Precip_min <- min(comb_proj[, c("med_precip", "lwr_precip")], na.rm = TRUE)
#y limits are set with these values plus and minus 10% of the value

SeasonalPrecip_graph_hold <-  ggplot() + 
  geom_point(data = comb_proj[which(comb_proj$ssp==0),], aes(x = future, y = med_precip, color = future_ssp),  
             position = position_dodge(0.9), stat = 'identity', size = 5) +
  geom_crossbar(data = comb_proj, aes(x = future, y= med_precip, ymin = lwr_precip,
                                      ymax = upr_precip, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_precip, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_precip, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  geom_text(data = comb_proj[which(comb_proj$ssp==0),], 
            aes(x = future, y = med_precip, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1, family = "mono") +
  scale_color_manual(values = precip_colors_discrete) + scale_fill_manual(values = precip_colors_discrete) +  
  labs(x = 'Time Period', y = 'Seasonal Precipitation (mm)', color = 'Time Period') + 
  ylim(Precip_min, Precip_max*1.1)+
  theme_classic() + 
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text( family = "mono" ,  color ="#000000", face = 'bold'),
        axis.text = element_text( color = "#636363"),
        legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))

# Create graph with facets
if (is.null(facet2)) {
  SeasonalPrecip_graph <- SeasonalPrecip_graph_hold +
    facet_wrap(vars(season, !!facet1), ncol = cat.no)
} else {
  SeasonalPrecip_graph <- SeasonalPrecip_graph_hold + 
    facet_grid(rows = vars(season, !!facet1),
               cols = vars(!!facet2)) }

precip_tab <- comb_proj %>%
  select(season, med_precip, lwr_precip, upr_precip, future, ssp, all_of(category_name)) %>%
  ungroup()
ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_ProjGraph.pdf'), SeasonalPrecip_graph, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(precip_tab, here('Figures/SeasonalPrecipNormals/Tables/SeasonalPrecip_ProjTable.csv'), row.names = FALSE)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_sea_norms %>%
  group_by( model, ssp, future,season, across(all_of(category_names))) %>% # example: group_by(seasonCountry, climate_zo, model, ssp, future)
  summarize(mean_cmip_seasonal_precip_ratio = mean(cmip_seasonal_precip_ratio), # find mean class projection by model, ssp, and future
            mean_cmip_seasonal_mintemp_diff = mean(cmip_seasonal_mintemp_diff),
            mean_cmip_seasonal_maxtemp_diff = mean(cmip_seasonal_maxtemp_diff)) %>%
  group_by( future, ssp, season,across(all_of(category_names))) %>% #example: group_by(seasonCountry, future, ssp) %>%
  drop_na()%>%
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
Mindiff_max <- max(comb_diff[, c("med_mintemp", "upr_mintemp")], na.rm = TRUE)
Mindiff_min <- if_else(min(comb_diff[, c("med_mintemp", "lwr_mintemp")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_mintemp", "lwr_mintemp")]))

Min_diff_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = future, y= med_mintemp, ymin = lwr_mintemp,
                                      ymax = upr_mintemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_diff, 
            aes(x = future, y = upr_mintemp, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_diff, 
            aes(x = future, y = upr_mintemp, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Time Period', y = 'Difference in Minimum Temperature from 2010 (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"), limits=c(Mindiff_min, Mindiff_max*1.1))+
  theme_classic() + 
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text(family="mono" , color ="#000000", face = 'bold'),
        axis.text = element_text( color = "#636363"),
        legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))

# Create graph with facets
if (is.null(facet2)) {
  Min_diff  <- Min_diff_hold +
    facet_wrap(vars(season, !!facet1), ncol = cat.no)
} else {
  Min_diff <- Min_diff_hold + 
    facet_grid(rows = vars(season, !!facet1),
               cols = vars(!!facet2)) }

mintemp_diff <- comb_diff %>%
  select(season, med_mintemp, lwr_mintemp, upr_mintemp, future, ssp, all_of(category_name)) %>%
  ungroup()
ggsave(here('Figures/SeasonalTempNormals/PDF/MinTemp_DiffGraph.pdf'), Min_diff, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(mintemp_diff, here('Figures/SeasonalTempNormals/Tables/MinTemp_DiffTable.csv'), row.names = FALSE)


#### MAX TEMPERATURE -----
Maxdiff_max <- max(comb_diff[, c("med_maxtemp", "upr_maxtemp")], na.rm = TRUE)
Maxdiff_min <- if_else(min(comb_diff[, c("med_maxtemp", "lwr_maxtemp")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_maxtemp", "lwr_maxtemp")]))

Max_diff_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = future, y= med_maxtemp, ymin = lwr_maxtemp,
                                      ymax = upr_maxtemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_diff, 
            aes(x = future, y = upr_maxtemp, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_diff, 
            aes(x = future, y = upr_maxtemp, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Time Period', y = 'Difference in Maximum Temperature from 2010 (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"), limits=c(Maxdiff_min, Maxdiff_max*1.1))+
  theme_classic() + 
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text(family="mono" , color ="#000000", face = 'bold'),
        axis.text = element_text( color = "#636363"),
        legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))

if (is.null(facet2)) {
  Max_diff  <- Max_diff_hold +
    facet_wrap(vars(season, !!facet1), ncol = cat.no)
} else {
  Max_diff <- Max_diff_hold + 
    facet_grid(rows = vars(season, !!facet1),
               cols = vars(!!facet2)) }

maxtemp_diff <- comb_diff %>%
  select(season, med_maxtemp, lwr_maxtemp, upr_maxtemp, future, ssp, all_of(category_name)) %>%
  ungroup()
ggsave(here('Figures/SeasonalTempNormals/PDF/MaxTemp_DiffGraph.pdf'), Max_diff, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(maxtemp_diff, here('Figures/SeasonalTempNormals/Tables/MaxTemp_DiffTable.csv'), row.names = FALSE)
#### PRECIPITATION -----
#covert from a ratio to a percent change
precip_diff <- comb_diff %>%
  mutate(med_precip = (med_precip-1)*100, upr_precip = (upr_precip-1)*100, lwr_precip = (lwr_precip-1)*100)

Precipdiff_max <- max(precip_diff[, c("med_precip", "upr_precip")], na.rm = TRUE)
Precipdiff_min <- if_else(min(precip_diff[, c("med_precip", "lwr_precip")], na.rm = TRUE)>0,0,min(precip_diff[, c("med_precip", "lwr_precip")]))

PrecipDiff_graph_hold <- ggplot() +
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = precip_diff, aes(x = future, y= med_precip, ymin = lwr_precip,
                                        ymax = upr_precip, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = precip_diff, 
            aes(x = future, y = upr_precip, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = precip_diff, 
            aes(x = future, y = upr_precip, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = precip_colors_discrete[3:6]) + scale_fill_manual(values = precip_colors_discrete[3:6]) +  
  labs(x = 'Time Period', y = 'Percent Change in Precipitation from 2010 (%)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "%"), limits = c(Precipdiff_min, Precipdiff_max*1.1))+
  theme_classic() + 
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text( family = "mono", color ="#000000", face = 'bold'),
        axis.text = element_text( color = "#636363"),
        legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))
if (is.null(facet2)) {
  PrecipDiff_graph <- PrecipDiff_graph_hold +
    facet_wrap(vars(season, !!facet1), ncol = cat.no)
} else {
  PrecipDiff_graph<- PrecipDiff_graph_hold + 
    facet_grid(rows = vars(season, !!facet1),
               cols = vars(!!facet2)) }

precip_diff <- comb_diff %>%
  select(season, med_precip, lwr_precip, upr_precip, future, ssp, all_of(category_name)) %>%
  ungroup()
ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_DiffGraph.pdf'), PrecipDiff_graph, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(precip_diff, here('Figures/SeasonalPrecipNormals/Tables/SeasonalPrecip_DiffTable.csv'), row.names = FALSE)



##### MODEL AGREEMENT MAPS -----
# Direction
maxtemp_mod_agr_direction <- seasonal_normals_cmip %>%
  mutate(increase = ifelse(cmip_seasonal_maxtemp_diff > 0, 1, 0)) %>%
  group_by(x, y, ssp, season, future, !!facet1, !!!facet2) %>%
  summarize(model_pos = sum(increase)) %>%
  mutate(bins = ifelse(model_pos %in% c(0,1), "All Agree - Decrease",
                       ifelse(model_pos %in% c(2:4), "Most Agree - Decrease",
                              ifelse(model_pos %in% c(5:7), "Slightly more indicate decrease",
                                     ifelse(model_pos %in% c(8,9), "50-50",
                                            ifelse(model_pos %in% c(10:12), "Slightly more indicate increase",
                                                   ifelse(model_pos %in% c(13:15), "Most Agree - Increase", "All Agree - Increase"))))))) %>%
  mutate(bins = factor(bins, levels = c("All Agree - Increase", "Most Agree - Increase", "Slightly more indicate increase", "50-50",
                                        "Slightly more indicate decrease","Most Agree - Decrease","All Agree - Decrease")))

maxtemp_graph <- ggplot(maxtemp_mod_agr_direction)+
  geom_raster(aes(x = x , y = y, fill = bins), show.legend = TRUE) +
  scale_fill_manual(values = c("All Agree - Decrease" = "#BB0103","Most Agree - Decrease" = "#ff5e3f","Slightly more indicate decrease" = "#ffa47d",
                               "50-50" = "#FFFFFF","Slightly more indicate increase" = "#E7F9FF","Most Agree - Increase" = "#8F88D2","All Agree - Increase" = "#1207A3"), 
                    limits = c( "All Agree - Decrease", "Most Agree - Decrease", "Slightly more indicate decrease", 
                                "50-50", "Slightly more indicate increase", "Most Agree - Increase", "All Agree - Increase"), 
                    drop=FALSE) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Model \nAgreement', title = 'Seasonal max temp difference')+
  facet_grid(future+ssp ~ season) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMaxTemp_ModelAgreementMap.pdf'), maxtemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

mintemp_mod_agr_direction <- seasonal_normals_cmip %>%
  mutate(increase = ifelse(cmip_seasonal_mintemp_diff > 0, 1, 0)) %>%
  group_by(x, y, ssp, season, future, !!facet1, !!!facet2) %>%
  summarize(model_pos = sum(increase)) %>%
  mutate(bins = ifelse(model_pos %in% c(0,1), "All Agree - Decrease",
                       ifelse(model_pos %in% c(2:4), "Most Agree - Decrease",
                              ifelse(model_pos %in% c(5:7), "Slightly more indicate decrease",
                                     ifelse(model_pos %in% c(8,9), "50-50",
                                            ifelse(model_pos %in% c(10:12), "Slightly more indicate increase",
                                                   ifelse(model_pos %in% c(13:15), "Most Agree - Increase", "All Agree - Increase"))))))) %>%
  mutate(bins = factor(bins, levels = c("All Agree - Increase", "Most Agree - Increase", "Slightly more indicate increase", "50-50",
                                        "Slightly more indicate decrease","Most Agree - Decrease","All Agree - Decrease")))

mintemp_graph <- ggplot(mintemp_mod_agr_direction)+
  geom_raster(aes(x = x , y = y, fill = bins), show.legend = TRUE) +
  scale_fill_manual(values = c("All Agree - Decrease" = "#BB0103","Most Agree - Decrease" = "#ff5e3f","Slightly more indicate decrease" = "#ffa47d",
                               "50-50" = "#FFFFFF","Slightly more indicate increase" = "#E7F9FF","Most Agree - Increase" = "#8F88D2","All Agree - Increase" = "#1207A3"), 
                    limits = c( "All Agree - Decrease", "Most Agree - Decrease", "Slightly more indicate decrease", 
                                "50-50", "Slightly more indicate increase", "Most Agree - Increase", "All Agree - Increase"), 
                    drop=FALSE) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Model \nAgreement', title = 'seasonal min temp difference')+
  facet_grid(future+ssp ~ season) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMinTemp_ModelAgreementMap.pdf'), mintemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

precip_mod_agr_direction <- seasonal_normals_cmip %>%
  mutate(increase = ifelse(cmip_seasonal_precip_ratio > 1, 1, 0)) %>%
  group_by(x, y, ssp,season, future, !!facet1, !!!facet2) %>%
  summarize(model_pos = sum(increase)) %>%
  mutate(bins = ifelse(model_pos %in% c(0,1), "All Agree - Decrease",
                       ifelse(model_pos %in% c(2:4), "Most Agree - Decrease",
                              ifelse(model_pos %in% c(5:7), "Slightly more indicate decrease",
                                     ifelse(model_pos %in% c(8,9), "50-50",
                                            ifelse(model_pos %in% c(10:12), "Slightly more indicate increase",
                                                   ifelse(model_pos %in% c(13:15), "Most Agree - Increase", "All Agree - Increase"))))))) %>%
  mutate(bins = factor(bins, levels = c("All Agree - Increase", "Most Agree - Increase", "Slightly more indicate increase", "50-50",
                                        "Slightly more indicate decrease","Most Agree - Decrease","All Agree - Decrease")))

precip_graph <- ggplot(precip_mod_agr_direction)+
  geom_raster(aes(x = x , y = y, fill = bins), show.legend = TRUE) +
  scale_fill_manual(values = c("All Agree - Decrease" = "#BB0103","Most Agree - Decrease" = "#ff5e3f","Slightly more indicate decrease" = "#ffa47d",
                               "50-50" = "#FFFFFF","Slightly more indicate increase" = "#E7F9FF","Most Agree - Increase" = "#8F88D2","All Agree - Increase" = "#1207A3"), 
                    limits = c( "All Agree - Decrease", "Most Agree - Decrease", "Slightly more indicate decrease", 
                                "50-50", "Slightly more indicate increase", "Most Agree - Increase", "All Agree - Increase"), 
                    drop=FALSE) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Model \nAgreement', title = 'Seasonal Precipitation Ratio')+
  facet_grid(future+ssp ~ seasonal) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_ModelAgreementMap.pdf'), precip_graph, height = 5, width =7, units = 'in', bg = "transparent")

# Range
maxtemp_mod_agr_mag <- seasonal_normals_cmip %>%
  group_by(x,y,ssp,season, future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_seasonal_maxtemp_diff)- abs(min(cmip_seasonal_maxtemp_diff)))

maxtemp_graph <- ggplot(maxtemp_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkred')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Seasonal max temp difference range')+
  facet_grid(future+ssp ~ season) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMaxTemp_ModelRangeMap.pdf'), maxtemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

mintemp_mod_agr_mag <- seasonal_normals_cmip %>%
  group_by(x,y,ssp,season, future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_seasonal_mintemp_diff)- abs(min(cmip_seasonal_mintemp_diff)))

mintemp_graph <- ggplot(mintemp_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkred')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Seasonal Min temp difference range')+
  facet_grid(future+ssp ~ season) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMinTemp_ModelRangeMap.pdf'), mintemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

precip_mod_agr_mag <- seasonal_normals_cmip %>%
  group_by(x,y,ssp,season, future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_seasonal_precip_ratio)- abs(min(cmip_seasonal_precip_ratio)))

precip_graph <- ggplot(precip_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkblue')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Seasonal precipitation ratio range')+
  facet_grid(future+ssp ~ seasonal) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_ModelRangeMap.pdf'), precip_graph, height = 5, width =7, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----

#aggregate to be able to display by model
count <- seasonal_normals_cmip %>%
  mutate(bin_maxtemp = round(cmip_seasonal_maxtemp_diff, 2),
         bin_mintemp = round(cmip_seasonal_mintemp_diff, 2),
         bin_precip = round(cmip_seasonal_precip_ratio)) 
#Max temp
count_maxtemp <- count %>%
  group_by(ssp, future, model, season, !!facet1, !!facet2) %>%
  count(bin_maxtemp)

count_maxtemp_summary <- count_maxtemp %>%
  group_by(ssp, future, model, season, !!facet1, !!facet2) %>%
  summarize(min = min(bin_maxtemp),max = max(bin_maxtemp))

maxtemp_probs <- seasonal_normals_cmip %>%
  group_by(ssp, future, season, !!facet1, !!facet2) %>%
  summarize(
    q90 = quantile(cmip_maxtemp_diff, 0.90, na.rm = TRUE),
    q80 = quantile(cmip_maxtemp_diff, 0.80, na.rm = TRUE),
    q70 = quantile(cmip_maxtemp_diff, 0.70, na.rm = TRUE),
    q60 = quantile(cmip_maxtemp_diff, 0.60, na.rm = TRUE),
    q50 = quantile(cmip_maxtemp_diff, 0.50, na.rm = TRUE),
    q40 = quantile(cmip_maxtemp_diff, 0.40, na.rm = TRUE),
    q30 = quantile(cmip_maxtemp_diff, 0.30, na.rm = TRUE),
    q20 = quantile(cmip_maxtemp_diff, 0.20, na.rm = TRUE),
    q10 = quantile(cmip_maxtemp_diff, 0.10, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = starts_with("q"),
    names_to = "quantile",
    values_to = "value"
  ) %>%
  mutate(
    quantile = as.numeric(sub("q", "0.", quantile))  # convert q90 → 0.90, etc.
  )

maxtemp_graph_hold <- ggplot() +
  geom_bar(data = count_maxtemp, aes(x = bin_maxtemp, y =n, fill = model),stat = "identity")+
  geom_vline(data = maxtemp_probs, aes(xintercept = value),
             color = "#8e908f", linetype = "dashed") +
  geom_vline(xintercept = 0, color = "#636363") +
  labs(x = 'Seasonal Max Temp Difference', y = "Occurrence") +
  scale_x_continuous(labels = ~ paste0(.x, "°"))+
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color = alpha("#8e908f", 0.7), linetype = '15', size = 1),
        axis.title = element_text(family = "mono", color = "#000000", face = 'bold'),
        axis.text = element_text(color = "#636363"),
        legend.position = "none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color = "#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank()) +
  theme(panel.background = element_rect(fill = 'transparent'),
        plot.background = element_rect(fill = 'transparent', color = NA),
        legend.background = element_rect(fill = 'transparent'))

maxtemp_graph <- maxtemp_graph_hold + 
  if (is.null(facet2)) {
    maxtemp_graph <- maxtemp_graph_hold + 
      facet_grid(cols = vars(season, !!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    maxtemp_graph <- maxtemp_graph_hold + 
      facet_grid(cols = vars(season, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMaxTemp_DistributionGraph.pdf'), maxtemp_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_maxtemp_summary, here('Figures/SeasonalTempNormals/Tables/SeasonalMaxtemp_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(maxtemp_probs, here('Figures/SeasonalTempNormals/Tables/SeasonalMaxtemp_Quantiles_summary.csv'), row.names = FALSE)

#Min Temp
count_mintemp <- count %>%
  group_by(ssp, future, model, season, !!facet1, !!facet2) %>%
  count(bin_mintemp)

count_mintemp_summary <- count_mintemp %>%
  group_by(ssp, future, model, season, !!facet1, !!facet2) %>%
  summarize(min = min(bin_mintemp),max = max(bin_mintemp))

mintemp_probs <- seasonal_normals_cmip %>%
  group_by(ssp, future, season, !!facet1, !!facet2) %>%
  summarize(
    q90 = quantile(cmip_mintemp_diff, 0.90, na.rm = TRUE),
    q80 = quantile(cmip_mintemp_diff, 0.80, na.rm = TRUE),
    q70 = quantile(cmip_mintemp_diff, 0.70, na.rm = TRUE),
    q60 = quantile(cmip_mintemp_diff, 0.60, na.rm = TRUE),
    q50 = quantile(cmip_mintemp_diff, 0.50, na.rm = TRUE),
    q40 = quantile(cmip_mintemp_diff, 0.40, na.rm = TRUE),
    q30 = quantile(cmip_mintemp_diff, 0.30, na.rm = TRUE),
    q20 = quantile(cmip_mintemp_diff, 0.20, na.rm = TRUE),
    q10 = quantile(cmip_mintemp_diff, 0.10, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = starts_with("q"),
    names_to = "quantile",
    values_to = "value"
  ) %>%
  mutate(
    quantile = as.numeric(sub("q", "0.", quantile))  # convert q90 → 0.90, etc.
  )

mintemp_graph_hold <- ggplot() +
  geom_bar(data = count_mintemp, aes(x = bin_mintemp, y =n, fill = model),stat = "identity")+
  geom_vline(data = mintemp_probs, aes(xintercept = value),
             color = "#8e908f", linetype = "dashed") +
  geom_vline(xintercept = 0, color = "#636363") +
  labs(x = 'Seasonal Min Temp Difference', y = "Occurrence") +
  scale_x_continuous(labels = ~ paste0(.x, "°"))+
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color = alpha("#8e908f", 0.7), linetype = '15', size = 1),
        axis.title = element_text(family = "mono", color = "#000000", face = 'bold'),
        axis.text = element_text(color = "#636363"),
        legend.position = "none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color = "#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank()) +
  theme(panel.background = element_rect(fill = 'transparent'),
        plot.background = element_rect(fill = 'transparent', color = NA),
        legend.background = element_rect(fill = 'transparent'))

mintemp_graph <- mintemp_graph_hold + 
  if (is.null(facet2)) {
    mintemp_graph <- mintemp_graph_hold + 
      facet_grid(cols = vars(season, !!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    mintemp_graph <- mintemp_graph_hold + 
      facet_grid(cols = vars(season, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }

ggsave(here('Figures/SeasonalTempNormals/PDF/SeasonalMinTemp_DistributionGraph.pdf'), mintemp_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_mintemp_summary, here('Figures/SeasonalTempNormals/Tables/SeasonalMintemp_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(mintemp_probs, here('Figures/SeasonalTempNormals/Tables/SeasonalMintemp_Quantiles_summary.csv'), row.names = FALSE)

#precip
count_precip <- count %>%
  group_by(ssp, future, model, season, !!facet1, !!facet2) %>%
  count(bin_precip)

count_precip_summary <- count_precip %>%
  group_by(ssp, future, model, season, !!facet1, !!facet2) %>%
  summarize(min = min(bin_precip),max = max(bin_precip))

precip_probs <- seasonal_normals_cmip %>%
  group_by(ssp, future, season, !!facet1, !!facet2) %>%
  summarize(
    q90 = quantile(cmip_precip_ratio, 0.90, na.rm = TRUE),
    q80 = quantile(cmip_precip_ratio, 0.80, na.rm = TRUE),
    q70 = quantile(cmip_precip_ratio, 0.70, na.rm = TRUE),
    q60 = quantile(cmip_precip_ratio, 0.60, na.rm = TRUE),
    q50 = quantile(cmip_precip_ratio, 0.50, na.rm = TRUE),
    q40 = quantile(cmip_precip_ratio, 0.40, na.rm = TRUE),
    q30 = quantile(cmip_precip_ratio, 0.30, na.rm = TRUE),
    q20 = quantile(cmip_precip_ratio, 0.20, na.rm = TRUE),
    q10 = quantile(cmip_precip_ratio, 0.10, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = starts_with("q"),
    names_to = "quantile",
    values_to = "value"
  ) %>%
  mutate(
    quantile = as.numeric(sub("q", "0.", quantile))  # convert q90 → 0.90, etc.
  )

precip_graph_hold <- ggplot() +
  geom_bar(data = count_precip, aes(x = bin_precip, y =n, fill = model),stat = "identity")+
  geom_vline(data = precip_probs, aes(xintercept = value),
             color = "#8e908f", linetype = "dashed") +
  geom_vline(xintercept = 1, color = "#636363") +
  labs(x = 'Seasonal Precip Ratio', y = "Occurrence") +
  scale_x_continuous(labels = ~ paste0(.x, ""))+
  theme(text = element_text(family = "sans"),
        panel.grid.major.y = element_line(color = alpha("#8e908f", 0.7), linetype = '15', size = 1),
        axis.title = element_text(family = "mono", color = "#000000", face = 'bold'),
        axis.text = element_text(color = "#636363"),
        legend.position = "none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color = "#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank()) +
  theme(panel.background = element_rect(fill = 'transparent'),
        plot.background = element_rect(fill = 'transparent', color = NA),
        legend.background = element_rect(fill = 'transparent'))

precip_graph <- precip_graph_hold + 
  if (is.null(facet2)) {
    precip_graph <- precip_graph_hold + 
      facet_grid(cols = vars(season, !!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    precip_graph <- precip_graph_hold + 
      facet_grid(cols = vars(season, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }

ggsave(here('Figures/SeasonalPrecipNormals/PDF/SeasonalPrecip_DistributionGraph.pdf'), precip_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_precip_summary, here('Figures/SeasonalPrecipNormals/Tables/SeasonalPrecip_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(precip_probs, here('Figures/SeasonalPrecipNormals/Tables/SeasonalPrecip_Quantiles_summary.csv'), row.names = FALSE)






