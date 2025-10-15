#Templates
#Monthly Temperature and Precipitation Normals
#Last Updated June 11, 2025

#This script plots  monthly normals for ERA5 data and daily NEX-GDDP CMIP6 future and historic min, max, mean temperature and precipitation data. 

#Inputs: 
# ERA5 monthly normals in tabular format 
# NEX_GDDP CMIP6 monthly normal average temperature and precipitation data in tabular format 
# both from notebook XX_MonthlyNormals
# insert your project information where you see [FILL THIS IN]


#Outputs: 
# rasters and graphs of mean monthly temperature and total monthly precipitation comparing 
# the historical reference period to the future projections

#Project Specific Notes:
#


#create a data frame to convert between numerical months and 3 letter months
months_tab <- data.frame(month = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12), 
                         month_nam = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", 
                                       "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/MonthlyNormals/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Temp/PDF"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Temp/Rasters"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Temp/Tables"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Precip/Tables"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Precip/PDF"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Precip/Rasters"),recursive = TRUE)
dir.create(here("Figures/MonthlyNormals/Precip/Tables"),recursive = TRUE)


# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_normals <- tbl(sc, in_catalog('projects', project.folder, 'monthlynormals_era5_historic'))
cmip_normals <- tbl(sc, in_catalog('projects', project.folder, 'monthlynormals_cmip'))

# Collect data into R Session
era5_normals <- collect(era5_normals)
cmip_normals <- collect(cmip_normals)


# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_normals <- cmip_normals %>%
  left_join(cat.var, by=c("x","y"))

era5_normals <- era5_normals %>%
  left_join(cat.var, by=c("x","y"))


# ERA5 Raster Visualizations ---------------------------------

#### Temperature -----
templimits <- c(min(era5_normals$era5_min_monthly_temp) ,max(era5_normals$era5_max_monthly_temp))

#Mean
ERA5Mean <- ggplot() + 
  geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_mean_monthly_temp)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future) +
  scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
  labs(title="Historic Normal Temp", fill = 'Mean Monthly \nTemperature (C)', x = "", y = "")+ 
  theme_classic()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/Historic_MeanTemp_Map.pdf'), ERA5Mean, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 1:2){
  for(j in 1:12){
    Raster <- era5_normals %>%
      #mutate(ssp = replace_na(ssp, 0)) %>%
      filter(future== futures$Time[i] & month == j) %>%
      ungroup() %>%
      select(x, y, era5_mean_monthly_temp)
    
    Raster_export <- rast(Raster, crs = "EPSG:4326")
    writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMean_Hist_',futures$Time[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
  }}

#Max
#this is the mean of the daily max temps for each month
ERA5Max <- ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_max_monthly_temp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
         labs(title="Historic Normal Temp", fill = 'Max Monthly \nTemperature (C)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/Historic_MaxTemp_Map.pdf'), ERA5Max, height = 9, width =7, units = 'in', bg = "transparent")

# # export map figure as rasters
# for(i in 1:2){
#   for(j in 1:12){
#     Raster <-  era5_normals %>%
#       #mutate(ssp = replace_na(ssp, 0)) %>%
#       filter(future== futures$Time[i] & month == j) %>%
#       ungroup() %>%
#       select(x, y, era5_max_monthly_temp)
#     
#     Raster_export <- rast(Raster, crs = "EPSG:4326")
#     writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMax_Hist_',futures$Time[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
#   }}

#Min
#this is the mean of the daily min temps for each month
ERA5Min <- ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_min_monthly_temp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
         labs(title="Historic Normal Temp", fill = 'Min Monthly \nTemperature (C)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/Historic_MinTemp_Map.pdf'), ERA5Min, height = 9, width =7, units = 'in', bg = "transparent")

# # export map figure as rasters
# for(i in 1:2){
#   for(j in 1:12){
#     Raster <-  era5_normals %>%
#       #mutate(ssp = replace_na(ssp, 0)) %>%
#       filter(future== futures$Time[i] & month == j) %>%
#       ungroup() %>%
#       select(x, y, era5_min_monthly_temp)
#     
#     Raster_export <- rast(Raster, crs = "EPSG:4326")
#     writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMin_Hist_',futures$Time[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
#   }}

#### Precipitation  -----
ERA5Precip <-ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_mean_monthly_precip)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'blues') + 
         labs(title="Historic Normal Precip", fill = 'Mean Monthly \nPrecipitation (mm)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/MonthlyNormals/Precip/PDF/Historic_Precip_Map.pdf'), ERA5Precip, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 1:2){
  for(j in 1:12){
    Raster <-  era5_normals %>%
      #mutate(ssp = replace_na(ssp, 0)) %>%
      filter(future== futures$Time[i] & month == j) %>%
      ungroup() %>%
      select(x, y, era5_mean_monthly_precip)
    
    Raster_export <- rast(Raster, crs = "EPSG:4326")
    writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Precip/Rasters/','MonthlyPrecip_Hist_',futures$Time[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
  }}

# Raster Visualizations: Projected Future Normals and Differences  ---------------------------------


#### Data Aggregation -----
era5_normals_2010 <- era5_normals %>%
  select(x, y, month, future, era5_mean_monthly_temp, era5_max_monthly_temp, era5_min_monthly_temp, era5_mean_monthly_precip) %>%
  filter(future == 2010)%>%
  select(-future)

proj <- cmip_normals %>%
  left_join(era5_normals_2010, by = c('x', 'y', 'month')) %>%
  mutate(meantemp_proj = cmip_meantemp_diff + era5_mean_monthly_temp,
         maxtemp_proj = cmip_maxtemp_diff + era5_max_monthly_temp,
         mintemp_proj = cmip_mintemp_diff + era5_min_monthly_temp, 
         precip_proj = cmip_precip_ratio * era5_mean_monthly_precip)%>%
  group_by(x, y, month, future, ssp) %>%
  summarize(mean_temp_proj = mean(meantemp_proj), 
            mean_temp_diff = mean(cmip_meantemp_diff),
            max_temp_proj = mean(maxtemp_proj), 
            max_temp_diff = mean(cmip_maxtemp_diff),
            min_temp_proj = mean(mintemp_proj), 
            min_temp_diff = mean(cmip_mintemp_diff),
            mean_precip_proj = mean(precip_proj), 
            mean_precip_ratio = mean(cmip_precip_ratio))

era5_normals_bind <- era5_normals %>%
  select(x, y, month, future, era5_mean_monthly_temp, era5_max_monthly_temp, era5_min_monthly_temp, era5_mean_monthly_precip)%>%
  mutate(ssp=0) %>%
  rename(meantemp = era5_mean_monthly_temp,
         maxtemp = era5_max_monthly_temp,
         mintemp = era5_min_monthly_temp,
         precip = era5_mean_monthly_precip)

proj_bind<- proj%>%
  select(x, y, month, ssp, future, mean_temp_proj, max_temp_proj, min_temp_proj,mean_precip_proj)%>%
  rename(meantemp=mean_temp_proj,
         maxtemp=max_temp_proj,
         mintemp=min_temp_proj, 
         precip = mean_precip_proj)%>%
  bind_rows(era5_normals_bind)


#### Temperature -----

#Mean Temp
MeanTempProj <- ggplot()+
         geom_raster(data = proj_bind, aes(x = x, y = y, fill = meantemp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future + ssp) +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(title='Projected Mean Monthly Temp',fill = 'Mean Monthly \nTemperature (C)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MeanTemp_ProjMap.pdf'), MeanTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  for(j in 1:12){
    Raster <- proj_bind %>%
      mutate(ssp = replace_na(ssp, 0)) %>%
      filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
      ungroup() %>%
      select(x, y, meantemp)
    
    Raster_export <- rast(Raster, crs = "EPSG:4326")
    writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMean_Proj_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
  }}


#Mean Temp Difference
MeanTempDiff <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_sequential(pal = 'heat') + 
         facet_grid(month ~ future + ssp) +
         labs(fill = 'Monthly \nTemperature \nDifference (C)', x = "", y = "") +
         theme_bw()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MeanTemp_DiffMap.pdf'), MeanTempDiff, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  for(j in 1:12){
    Raster <- proj %>%
      mutate(ssp = replace_na(ssp, 0)) %>%
      filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
      ungroup() %>%
      select(x, y, mean_temp_diff)
    
    Raster_export <- rast(Raster, crs = "EPSG:4326")
    writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMean_Diff_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
  }}


#Max Temp
MaxTempProj <- ggplot() +
  geom_raster(data = proj_bind, aes(x = x, y = y, fill = maxtemp)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') +
  labs(title='Projected Max Monthly Temp',fill = 'Max Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_ProjMap.pdf'), MaxTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# # export map figure as rasters
# for(i in 3:6){
#   for(j in 1:12){
#     Raster <- proj_bind %>%
#       mutate(ssp = replace_na(ssp, 0)) %>%
#       filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
#       ungroup() %>%
#       select(x, y, maxtemp)
#     
#     Raster_export <- rast(Raster, crs = "EPSG:4326")
#     writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMax_Proj_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
#   }}

#Max Temp Difference
MaxTempDiff <- ggplot() +
  geom_raster(data = proj, aes(x = x, y = y, fill = max_temp_diff)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') +
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nMax Temperature \nDifference (C)', x = "", y = "") +
  theme_bw()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_DiffMap.pdf'), MaxTempDiff, height = 9, width =7, units = 'in', bg = "transparent")

# # export map figure as rasters
# for(i in 3:6){
#   for(j in 1:12){
#     Raster <- proj %>%
#       mutate(ssp = replace_na(ssp, 0)) %>%
#       filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
#       ungroup() %>%
#       select(x, y, max_temp_diff)
#     
#     Raster_export <- rast(Raster, crs = "EPSG:4326")
#     writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMax_Diff_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
#   }}

#Min Temp
MinTempProj <- ggplot() +
  geom_raster(data = proj_bind, aes(x = x, y = y, fill = mintemp)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') +
  labs(title='Projected Min Monthly Temp',fill = 'Min Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MinTemp_ProjMap.pdf'), MinTempProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
# for(i in 3:6){
#   for(j in 1:12){
#     Raster <- proj_bind %>%
#       mutate(ssp = replace_na(ssp, 0)) %>%
#       filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
#       ungroup() %>%
#       select(x, y, mintemp)
#     
#     Raster_export <- rast(Raster, crs = "EPSG:4326")
#     writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMin_Proj_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
#   }}

#Min Temp Difference
MinTempDiff <- ggplot() +
  geom_raster(data = proj, aes(x = x, y = y, fill = min_temp_diff)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') +
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nMin Temperature \nDifference (C)', x = "", y = "") +
  theme_bw()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MinTemp_DiffMap.pdf'), MinTempDiff, height = 9, width =7, units = 'in', bg = "transparent")

# # export map figure as rasters
# for(i in 3:6){
#   for(j in 1:12){
#     Raster <- proj %>%
#       mutate(ssp = replace_na(ssp, 0)) %>%
#       filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
#       ungroup() %>%
#       select(x, y, min_temp_diff)
#     
#     Raster_export <- rast(Raster, crs = "EPSG:4326")
#     writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Temp/Rasters/','MonthlyMin_Diff_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
#   }}


#### Precipitation -----

# Monthly Precip
PrecipProj <- ggplot() + 
         geom_raster(data = proj_bind, aes(x = x, y = y, fill = precip)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future + ssp) +
         scale_fill_continuous_sequential(pal = 'blues') + 
         labs(title='Projected Mean Monthly Precip',fill = 'Mean Monthly \nPrecip (mm)', x = "", y = "") +
         theme_bw()

ggsave(here('Figures/MonthlyNormals/Precip/PDF/Precip_ProjMap.pdf'), PrecipProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  for(j in 1:12){
    Raster <- proj_bind %>%
      mutate(ssp = replace_na(ssp, 0)) %>%
      filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
      ungroup() %>%
      select(x, y, precip)
    
    Raster_export <- rast(Raster, crs = "EPSG:4326")
    writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Precip/Rasters/','MonthlyPrecip_Proj_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
  }}


# Precip Ratio
PrecipRatio <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_grid(month ~ future + ssp) +
         labs(fill = 'Monthly \nPrecip \nRatio', x = "", y = "") +
         theme_bw()

ggsave(here('Figures/MonthlyNormals/Precip/PDF/Precip_RatioMap.pdf'), PrecipRatio, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  for(j in 1:12){
    Raster <- proj %>%
      mutate(cmip_precip_percentchange= (mean_precip_ratio-1)*100) %>%
      mutate(ssp = replace_na(ssp, 0)) %>%
      filter(future== futures$Time[i] & ssp == futures$ssp[i] & month == j) %>%
      ungroup() %>%
      select(x, y, cmip_precip_percentchange)
    
    Raster_export <- rast(Raster, crs = "EPSG:4326")
    writeRaster(Raster_export, here(paste('Figures/MonthlyNormals/Precip/Rasters/','MonthlyPrecip_PercentChange_',futures$Time[i],'_',futures$ssp[i],'_month', j,'.tif',sep="")), overwrite=TRUE)
  }}



# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Determine if one or two categorical variables for faceting of graphs
facet1 <- sym(category_name)
facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
# Calculate ERA5 values by class
era5_proj_1 <- era5_normals %>%
  group_by(month, future, across(all_of(category_names))) %>%   #example: group_by(month, climate_zo, Country)
    summarize(med_meantemp = mean(era5_mean_monthly_temp), # finding median value over the category
              med_maxtemp = mean(era5_max_monthly_temp),
              med_mintemp = mean(era5_min_monthly_temp),
            med_precip = mean(era5_mean_monthly_precip)) %>% # finding median value over category
  mutate(ssp = 0) # creating an ssp column

# Aggregate CMIP Projections
cmip_projs <- cmip_normals %>%
  left_join(era5_normals_2010, by = c('x', 'y', 'month')) %>% # adding era5 normals to create projections
  filter(!is.na(hist_monthly_precip))%>%
  mutate(cmip_precip_ratio = if_else(future_mean_monthly_precip<1 & hist_monthly_precip<1, 1, cmip_precip_ratio))%>%
  mutate(cmip_precip_projs = cmip_precip_ratio * era5_mean_monthly_precip, # calculate projection
         cmip_meantemp_projs = cmip_meantemp_diff + era5_mean_monthly_temp,
         cmip_maxtemp_projs = cmip_maxtemp_diff + era5_max_monthly_temp,
         cmip_mintemp_projs = cmip_mintemp_diff + era5_min_monthly_temp) %>% # calculate projection
  group_by(month, model, ssp, future, across(all_of(category_names))) %>%
  summarize(mean_cmip_precip_projs = mean(cmip_precip_projs), # find mean projection by model, ssp, future, and category
            mean_cmip_meantemp_projs = mean(cmip_meantemp_projs),
            mean_cmip_maxtemp_projs = mean(cmip_maxtemp_projs),
            mean_cmip_mintemp_projs = mean(cmip_mintemp_projs)) %>%
  group_by(month, future, ssp, across(all_of(category_names))) %>%
  summarize(med_meantemp = median(mean_cmip_meantemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_meantemp = quantile(mean_cmip_meantemp_projs, 0.025), 
            upr_meantemp = quantile(mean_cmip_meantemp_projs, 0.975),
            med_maxtemp = median(mean_cmip_maxtemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_maxtemp = quantile(mean_cmip_maxtemp_projs, 0.025), 
            upr_maxtemp = quantile(mean_cmip_maxtemp_projs, 0.975),
            med_mintemp = median(mean_cmip_mintemp_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mintemp = quantile(mean_cmip_mintemp_projs, 0.025), 
            upr_mintemp = quantile(mean_cmip_mintemp_projs, 0.975),
            med_precip = median(mean_cmip_precip_projs), 
            lwr_precip = quantile(mean_cmip_precip_projs, 0.025), 
            upr_precip = quantile(mean_cmip_precip_projs, 0.975))

# Join Projection data and  era5 data
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  left_join(months_tab, by = 'month') %>%
  drop_na()%>%
  mutate(upr_meantemp = if_else(is.na(upr_meantemp), med_meantemp, upr_meantemp)) %>%
  mutate(upr_maxtemp = if_else(is.na(upr_maxtemp), med_maxtemp, upr_maxtemp)) %>%
  mutate(upr_mintemp = if_else(is.na(upr_mintemp), med_mintemp, upr_mintemp)) %>%
  mutate(upr_precip = if_else(is.na(upr_precip), med_precip, upr_precip)) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0" , "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060)),  # make time periods in right order
         month_nam = factor(month_nam, levels = c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))) # make time periods in right order)

  
#### Temperature -----

# Mean Temp
MeanTempProj_max <- max(comb_proj[, c("med_meantemp", "upr_meantemp")], na.rm = TRUE)
MeanTempProj_min <- min(comb_proj[, c("med_meantemp", "lwr_meantemp")], na.rm = TRUE)

MeanMonthlyTemp_hold<-ggplot() + 
  geom_crossbar(data = comb_proj, aes(x = month_nam, y= med_meantemp, ymin = lwr_meantemp,
                                      ymax = upr_meantemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.9)) +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_meantemp, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_meantemp, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Mean Monthly Temperature (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"),limits = c(MeanTempProj_min, MeanTempProj_max*1.10))+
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

if (is.null(facet2)) {
  MeanMonthlyTemp<- MeanMonthlyTemp_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MeanMonthlyTemp <- MeanMonthlyTemp_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MeanTemp_ProjGraph.pdf'), MeanMonthlyTemp, height = 7.5, width =10.5, units = 'in', bg = "transparent")

# Mean Temp Line plot displaying median values
#create a dataframe to locate text on the figure
data_ends <-comb_proj %>% filter(month_nam == "Nov")

MeanMonthlyTempLine_hold<-ggplot() + 
  geom_line(data = comb_proj, aes(x = month_nam, y= med_meantemp, color= future_ssp, group = future_ssp))+
  geom_point(data = comb_proj, aes(x = month_nam, y= med_meantemp, color= future_ssp, group = future_ssp))+
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_meantemp, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_meantemp, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Mean Monthly Temperature (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"),limits = c(MeanTempProj_min, MeanTempProj_max*1.10))+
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

if (is.null(facet2)) {
  MeanMonthlyTempLine<- MeanMonthlyTempLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MeanMonthlyTempLine <- MeanMonthlyTempLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}
temp_tab <- comb_proj %>%
  select(month_nam, med_meantemp, lwr_meantemp, upr_meantemp, all_of(category_name), future, ssp) %>% ungroup()
ggsave(here('Figures/MonthlyNormals/Temp/PDF/MeanTemp_Proj_LineGraph.pdf'), MeanMonthlyTempLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(temp_tab, here('Figures/MonthlyNormals/Temp/Tables/MeanTemp_Proj_Table.csv'), row.names = FALSE)
  
# Max Temp
MaxTempProj_max <- max(comb_proj[, c("med_maxtemp", "upr_maxtemp")], na.rm = TRUE)
MaxTempProj_min <- min(comb_proj[, c("med_maxtemp", "lwr_maxtemp")], na.rm = TRUE)

MaxMonthlyTemp_hold<-ggplot() + 
  geom_crossbar(data = comb_proj, aes(x = month_nam, y= med_maxtemp, ymin = lwr_maxtemp,
                                      ymax = upr_maxtemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.9)) +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_maxtemp, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_maxtemp, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Maximum Monthly Temperature (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"),limits = c(MaxTempProj_min, MaxTempProj_max*1.10))+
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
if (is.null(facet2)) {
  MaxMonthlyTemp<- MaxMonthlyTemp_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MaxMonthlyTemp <- MaxMonthlyTemp_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}


ggsave(here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_ProjGraph.pdf'), MaxMonthlyTemp, height = 7.5, width =10.5, units = 'in', bg = "transparent")


# Max Temp Line plot displaying median values
MaxMonthlyTempLine_hold <-ggplot() + 
  geom_line(data = comb_proj, aes(x = month_nam, y= med_maxtemp, color= future_ssp, group = future_ssp))+
  geom_point(data = comb_proj, aes(x = month_nam, y= med_maxtemp, color= future_ssp, group = future_ssp))+
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_maxtemp, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_maxtemp, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Max Monthly Temperature (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"),limits = c(MaxTempProj_min, MaxTempProj_max*1.10))+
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
if (is.null(facet2)) {
  MaxMonthlyTempLine<- MaxMonthlyTempLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MaxMonthlyTempLine <- MaxMonthlyTempLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

maxtemp_tab <- comb_proj %>%
  select(month_nam, med_maxtemp, lwr_maxtemp, upr_maxtemp, all_of(category_name), future, ssp) %>% ungroup()
ggsave(here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_Proj_LineGraph.pdf'), MaxMonthlyTempLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(maxtemp_tab, here('Figures/MonthlyNormals/Temp/Tables/MaxTemp_Proj_Table.csv'), row.names = FALSE)

# Min Temp
MinTempProj_max <- max(comb_proj[, c("med_mintemp", "upr_mintemp")], na.rm = TRUE)
MinTempProj_min <- min(comb_proj[, c("med_mintemp", "lwr_mintemp")], na.rm = TRUE)

MinMonthlyTemp_hold <-ggplot() + 
  geom_crossbar(data = comb_proj, aes(x = month_nam, y= med_mintemp, ymin = lwr_mintemp,
                                      ymax = upr_mintemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.9)) +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_mintemp, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_mintemp, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  # scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Minimum Monthly Temperature (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"),limits = c(MinTempProj_min, MinTempProj_max*1.1))+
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

if (is.null(facet2)) {
  MinMonthlyTemp<- MinMonthlyTemp_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MinMonthlyTemp <- MinMonthlyTemp_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MinTemp_ProjGraph.pdf'), MinMonthlyTemp, height = 7.5, width =10.5, units = 'in', bg = "transparent")

# Min Temp Line plot displaying median values
MinMonthlyTempLine_hold <-ggplot() + 
  geom_line(data = comb_proj, aes(x = month_nam, y= med_mintemp, color= future_ssp, group = future_ssp))+
  geom_point(data = comb_proj, aes(x = month_nam, y= med_mintemp, color= future_ssp, group = future_ssp))+
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_mintemp, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_mintemp, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Min Monthly Temperature (°C)', color = 'Time Period') + 
  scale_y_continuous(labels = ~ paste0(.x, "°"),limits = c(MinTempProj_min, MinTempProj_max*1.10))+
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

if (is.null(facet2)) {
  MinMonthlyTempLine<- MinMonthlyTempLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MinMonthlyTempLine <- MinMonthlyTempLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

mintemp_tab <- comb_proj %>%
  select(month_nam, med_mintemp, lwr_mintemp, upr_mintemp, all_of(category_name), future, ssp) %>% ungroup()
ggsave(here('Figures/MonthlyNormals/Temp/PDF/MinTemp_Proj_LineGraph.pdf'), MinMonthlyTempLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(mintemp_tab, here('Figures/MonthlyNormals/Temp/Tables/MinTemp_Proj_Table.csv'), row.names = FALSE)

#### Precipitation -----
PrecipProj_max <- max(comb_proj[, c("med_precip", "upr_precip")], na.rm = TRUE)
PrecipProj_min <- min(comb_proj[, c("med_precip", "lwr_precip")], na.rm = TRUE)

MonthlyPrecip_hold<-ggplot() + 
  geom_crossbar(data = comb_proj, aes(x = month_nam, y= med_precip, ymin = lwr_precip,
                                      ymax = upr_precip, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.9)) +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_precip, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_proj, 
  #           aes(x = month_nam, y = upr_precip, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = precip_colors_discrete) + 
  scale_fill_manual(values = precip_colors_discrete) + 
  labs(x = 'Months', y = 'Monthly Precipitation (mm)', color = 'Time Period') + 
  scale_y_continuous(limits = c(PrecipProj_min, PrecipProj_max*1.1))+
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
if (is.null(facet2)) {
  MonthlyPrecip<- MonthlyPrecip_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MonthlyPrecip <- MonthlyPrecip_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}


ggsave(here('Figures/MonthlyNormals/Precip/PDF/Precip_ProjGraph.pdf'), MonthlyPrecip, height = 7.5, width =10.5, units = 'in', bg = "transparent")

#Monthly Precip Line plot with median model value
MonthlyPrecipLine_hold <-ggplot() + 
  geom_line(data = comb_proj, aes(x = month_nam, y= med_precip, color= future_ssp, group = future_ssp))+
  geom_point(data = comb_proj, aes(x = month_nam, y= med_precip, color= future_ssp, group = future_ssp))+
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_precip, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends,
            aes(x = month_nam, y = med_precip, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + 
  scale_fill_manual(values = temp_colors_discrete) + 
  labs(x = 'Months', y = 'Monthly Precip (mm)', color = 'Time Period') + 
  #scale_y_continuous(limits = c(PrecipProj_min, PrecipProj_max*1.1))+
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
if (is.null(facet2)) {
  MonthlyPrecipLine<- MonthlyPrecipLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MonthlyPrecipLine <- MonthlyPrecipLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

precip_tab <- comb_proj %>%
  select(month_nam, med_precip, lwr_precip, upr_precip, all_of(category_name), future, ssp) %>% ungroup()
ggsave(here('Figures/MonthlyNormals/Precip/PDF/Precip_Proj_LineGraph.pdf'), MonthlyPrecipLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(precip_tab, here('Figures/MonthlyNormals/Precip/Tables/Precip_Proj_Table.csv'), row.names = FALSE)
# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_normals %>%
  group_by(month, model, ssp, future, across(all_of(category_names))) %>% 
  summarize(mean_cmip_precip_ratio = mean(cmip_precip_ratio), # find mean class projection by model, ssp, and future
            mean_cmip_meantemp_diff = mean(cmip_meantemp_diff),
            mean_cmip_maxtemp_diff = mean(cmip_maxtemp_diff),
            mean_cmip_mintemp_diff = mean(cmip_mintemp_diff) )%>%
  group_by(month,future, ssp, across(all_of(category_names))) %>% 
  drop_na()%>%
  summarize(med_meantemp = median(mean_cmip_meantemp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_meantemp = quantile(mean_cmip_meantemp_diff, 0.025), 
            upr_meantemp = quantile(mean_cmip_meantemp_diff, 0.975),
            med_maxtemp = median(mean_cmip_maxtemp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_maxtemp = quantile(mean_cmip_maxtemp_diff, 0.025), 
            upr_maxtemp = quantile(mean_cmip_maxtemp_diff, 0.975),
            med_mintemp = median(mean_cmip_mintemp_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_mintemp = quantile(mean_cmip_mintemp_diff, 0.025), 
            upr_mintemp = quantile(mean_cmip_mintemp_diff, 0.975),
            med_precip = median(mean_cmip_precip_ratio), 
            lwr_precip = quantile(mean_cmip_precip_ratio, 0.025), 
            upr_precip = quantile(mean_cmip_precip_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  left_join(months_tab, by = 'month') %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060)),
         month_nam = factor(month_nam, levels = c( 'Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'))) # make time periods in right order

#### Temperature -----

#Mean Temperature Difference
MeanDiff_max <- max(comb_diff[, c("med_meantemp", "upr_meantemp")], na.rm = TRUE)
MeanDiff_min <- if_else(min(comb_diff[, c("med_meantemp", "lwr_meantemp")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_meantemp", "lwr_meantemp")]))

MeanTemp_Diff_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = month_nam, y= med_meantemp, ymin = lwr_meantemp,
                                      ymax = upr_meantemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5, position = position_dodge(0.9)) +
  # geom_text(data = comb_diff, 
  #           aes(x = month_nam, y = upr_meantemp, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_diff, 
  #           aes(x = month_nam, y = upr_meantemp, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + 
  scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Difference in Monthly Mean Temperature (°C)') + 
  scale_y_continuous( labels = ~ paste0(.x, "°"),limits=c(MeanDiff_min, MeanDiff_max*1.1))+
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
  MeanTemp_Diff<- MeanTemp_Diff_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MeanTemp_Diff <- MeanTemp_Diff_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}



ggsave(here('Figures/MonthlyNormals/Temp/PDF/MeanTemp_DiffGraph.pdf'), MeanTemp_Diff, height = 7.5, width =10.5, units = 'in', bg = "transparent")

# Mean Temp Line plot displaying median values
#create a dataframe to locate text on the figure
data_ends_diff <-comb_diff %>% filter(month_nam == "Nov")

MeanTemp_DiffLine_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_line(data = comb_diff, aes(x = month_nam, y= med_meantemp, color= future_ssp, group = future_ssp)) +
  geom_point(data = comb_diff, aes(x = month_nam, y= med_meantemp, color= future_ssp, group = future_ssp)) +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_meantemp, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_meantemp, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + 
  scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Difference in Monthly Mean Temperature (°C)') + 
  scale_y_continuous( labels = ~ paste0(.x, "°"),limits=c(MeanDiff_min, MeanDiff_max*1.1))+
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
  MeanTemp_DiffLine<- MeanTemp_DiffLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MeanTempLine_Diff <- MeanTemp_DiffLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}
temp_diff <- comb_diff %>%
  select(month_nam, med_meantemp, lwr_meantemp, upr_meantemp, all_of(category_name), future, ssp) %>% ungroup()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MeanTemp_Diff_LineGraph.pdf'), MeanTemp_DiffLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(temp_diff, here('Figures/MonthlyNormals/Temp/Tables/MeanTemp_Diff_Table.csv'), row.names = FALSE)

#Min Temperature Difference
MinDiff_max <- max(comb_diff[, c("med_mintemp", "upr_mintemp")], na.rm = TRUE)
MinDiff_min <- if_else(min(comb_diff[, c("med_mintemp", "lwr_mintemp")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_mintemp", "lwr_mintemp")]))

MinTemp_Diff_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = month_nam, y= med_mintemp, ymin = lwr_mintemp,
                                      ymax = upr_mintemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5, position = position_dodge(0.9)) +
  # geom_text(data = comb_diff, 
  #           aes(x = month_nam, y = upr_mintemp, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_diff, 
  #           aes(x = month_nam, y = upr_mintemp, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + 
  scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Difference in Monthly Minimum Temperature (°C)') + 
  scale_y_continuous( labels = ~ paste0(.x, "°"),limits=c(MinDiff_min, MinDiff_max*1.1))+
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
  MinTemp_Diff<- MinTemp_Diff_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MinTemp_Diff <- MinTemp_Diff_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MinTemp_DiffGraph.pdf'), MinTemp_Diff, height = 7.5, width =10.5, units = 'in', bg = "transparent")

# Min Temp Line plot displaying median values
MinTemp_DiffLine_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_line(data = comb_diff, aes(x = month_nam, y= med_mintemp, color= future_ssp, group = future_ssp)) +
  geom_point(data = comb_diff, aes(x = month_nam, y= med_mintemp, color= future_ssp, group = future_ssp)) +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_mintemp, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_mintemp, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + 
  scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Difference in Monthly Min Temperature (°C)') + 
  scale_y_continuous( labels = ~ paste0(.x, "°"),limits=c(MinDiff_min, MinDiff_max*1.1))+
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
# Facet graph for saving
if (is.null(facet2)) {
  MinTemp_DiffLine<- MinTemp_DiffLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MinTemp_DiffLine <- MinTemp_DiffLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

mintemp_diff <- comb_diff %>%
  select(month_nam, med_mintemp, lwr_mintemp, upr_mintemp, all_of(category_name), future, ssp) %>% ungroup()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MinTemp_Diff_LineGraph.pdf'), MinTemp_DiffLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(mintemp_diff, here('Figures/MonthlyNormals/Temp/Tables/MinTemp_Diff_Table.csv'), row.names = FALSE)


#Max Temperature Difference
MaxDiff_max <- max(comb_diff[, c("med_meantemp", "upr_meantemp")], na.rm = TRUE)
MaxDiff_min <- if_else(min(comb_diff[, c("med_meantemp", "lwr_meantemp")], na.rm = TRUE)>0,0,min(comb_diff[, c("med_meantemp", "lwr_meantemp")]))

MaxTemp_Diff_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = month_nam, y= med_maxtemp, ymin = lwr_maxtemp,
                                      ymax = upr_maxtemp, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5, position = position_dodge(0.9)) +
  # geom_text(data = comb_diff, 
  #           aes(x = month_nam, y = upr_maxtemp, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = comb_diff, 
  #           aes(x = month_nam, y = upr_maxtemp, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + 
  scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Difference in Monthly Maximum Temperature (°C)') + 
  scale_y_continuous( labels = ~ paste0(.x, "°"),limits=c(MaxDiff_min, MaxDiff_max*1.1))+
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

# Facet graph for saving
if (is.null(facet2)) {
  MaxTemp_Diff<- MaxTemp_Diff_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MaxTemp_Diff <- MaxTemp_Diff_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_DiffGraph.pdf'), MaxTemp_Diff, height = 7.5, width =10.5, units = 'in', bg = "transparent")


# Max Temp Line plot displaying median values
MaxTemp_DiffLine_hold<- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_line(data = comb_diff, aes(x = month_nam, y= med_maxtemp, color= future_ssp, group = future_ssp)) +
  geom_point(data = comb_diff, aes(x = month_nam, y= med_maxtemp, color= future_ssp, group = future_ssp)) +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_maxtemp, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_maxtemp, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete[3:6]) + 
  scale_fill_manual(values = temp_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Difference in Monthly Max Temperature (°C)') + 
  scale_y_continuous( labels = ~ paste0(.x, "°"),limits=c(MaxDiff_min, MaxDiff_max*1.1))+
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
# Facet graph for saving
if (is.null(facet2)) {
  MaxTemp_DiffLine<- MaxTemp_DiffLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  MaxTemp_DiffLine <- MaxTemp_DiffLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

maxtemp_diff <- comb_diff %>%
  select(month_nam, med_maxtemp, lwr_maxtemp, upr_maxtemp, all_of(category_name), future, ssp) %>% ungroup()

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_Diff_LineGraph.pdf'), MaxTemp_DiffLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(maxtemp_diff, here('Figures/MonthlyNormals/Temp/PDF/MaxTemp_Diff_Table.csv'), row.names = FALSE)

#### Precipitation -----

#Precip Ratio
#covert from a ratio to a percent change
precip_diff <- comb_diff %>%
  mutate(med_precip = (med_precip-1)*100, upr_precip = (upr_precip-1)*100, lwr_precip = (lwr_precip-1)*100)

PrecipDiff_max <- max(precip_diff[, c("med_precip", "upr_precip")], na.rm = TRUE)
PrecipDiff_min <- if_else(min(precip_diff[, c("med_precip", "lwr_precip")], na.rm = TRUE)>0,0,min(precip_diff[, c("med_precip", "lwr_precip")]))

Precip_Diff_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = precip_diff, aes(x = month_nam, y= med_precip, ymin = lwr_precip,
                                      ymax = upr_precip, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5, position = position_dodge(0.9)) +
  # geom_text(data = precip_diff, 
  #           aes(x = month_nam, y = upr_precip, label = future, color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  # geom_text(data = precip_diff, 
  #           aes(x = month_nam, y = upr_precip, label = paste0("SSP",ssp), color = future_ssp), 
  #           position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = precip_colors_discrete[3:6]) + 
  scale_fill_manual(values = precip_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Percent Change in Monthly Precipitation (%)') + 
  scale_y_continuous( labels = ~ paste0(.x, "%"),limits=c(PrecipDiff_min, PrecipDiff_max*1.1))+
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

# Facet graph for saving
if (is.null(facet2)) {
  Precip_Diff<- Precip_Diff_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  Precip_Diff <- Precip_Diff_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}
ggsave(here('Figures/MonthlyNormals/Precip/PDF/Precip_PercentChange_Graph.pdf'), Precip_Diff, height = 7.5, width =10.5, units = 'in', bg = "transparent")


# Monthly Precip percent change displaying median values
Precip_DiffLine_hold <- ggplot() + 
  geom_hline(yintercept=0,color="#636363")+
  geom_line(data = precip_diff, aes(x = month_nam, y= med_precip, color= future_ssp,  group = future_ssp))+
  geom_point(data = precip_diff, aes(x = month_nam, y= med_precip, color= future_ssp,  group = future_ssp))+
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_precip, label = future, color = future_ssp),
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = data_ends_diff,
            aes(x = month_nam, y = med_precip, label = paste0("SSP",ssp), color = future_ssp),
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = precip_colors_discrete[3:6]) + 
  scale_fill_manual(values = precip_colors_discrete[3:6]) +  
  labs(x = 'Month', y = 'Percent Change in Monthly Precipitation (%)') + 
  scale_y_continuous(labels = ~ paste0(.x, "%"))+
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
  Precip_DiffLine<- Precip_DiffLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no)
} else {
  Precip_DiffLine <- Precip_DiffLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}

precip_diff <- comb_diff %>%
  select(month_nam, med_precip, lwr_precip, upr_precip, all_of(category_name), future, ssp) %>% ungroup()

ggsave(here('Figures/MonthlyNormals/Precip/PDF/Precip_PerChange_LineGraph.pdf'), Precip_DiffLine, height = 7.5, width =10.5, units = 'in', bg = "transparent")
write.csv(precip_diff,here('Figures/MonthlyNormals/Precip/Tables/Precip_PercChange_Table.csv'), row.names = FALSE)

##### MODEL AGREEMENT MAPS -----
# Direction
meantemp_mod_agr_direction <- monthlynormals_cmip %>%
  mutate(increase = ifelse(cmip_meantemp_diff > 0, 1, 0)) %>%
  group_by(x, y, ssp,month, future, !!facet1, !!!facet2) %>%
  summarize(model_pos = sum(increase)) %>%
  mutate(bins = ifelse(model_pos %in% c(0,1), "All Agree - Decrease",
                       ifelse(model_pos %in% c(2:4), "Most Agree - Decrease",
                              ifelse(model_pos %in% c(5:7), "Slightly more indicate decrease",
                                     ifelse(model_pos %in% c(8,9), "50-50",
                                            ifelse(model_pos %in% c(10:12), "Slightly more indicate increase",
                                                   ifelse(model_pos %in% c(13:15), "Most Agree - Increase", "All Agree - Increase"))))))) %>%
  mutate(bins = factor(bins, levels = c("All Agree - Increase", "Most Agree - Increase", "Slightly more indicate increase", "50-50",
                                        "Slightly more indicate decrease","Most Agree - Decrease","All Agree - Decrease")))

meantemp_graph <- ggplot(meantemp_mod_agr_direction)+
  geom_raster(aes(x = x , y = y, fill = bins), show.legend = TRUE) +
  scale_fill_manual(values = c("All Agree - Decrease" = "#BB0103","Most Agree - Decrease" = "#ff5e3f","Slightly more indicate decrease" = "#ffa47d",
                               "50-50" = "#FFFFFF","Slightly more indicate increase" = "#E7F9FF","Most Agree - Increase" = "#8F88D2","All Agree - Increase" = "#1207A3"), 
                    limits = c( "All Agree - Decrease", "Most Agree - Decrease", "Slightly more indicate decrease", 
                                "50-50", "Slightly more indicate increase", "Most Agree - Increase", "All Agree - Increase"), 
                    drop=FALSE) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Model \nAgreement', title = 'mean monthly temp difference')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMeanTemp_ModelAgreementMap.pdf'), meantemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

maxtemp_mod_agr_direction <- monthlynormals_cmip %>%
  mutate(increase = ifelse(cmip_maxtemp_diff > 0, 1, 0)) %>%
  group_by(x, y, ssp, month, future, !!facet1, !!!facet2) %>%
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
  labs(fill = 'Model \nAgreement', title = 'max monthly temp difference')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMaxTemp_ModelAgreementMap.pdf'), maxtemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

mintemp_mod_agr_direction <- monthlynormals_cmip %>%
  mutate(increase = ifelse(cmip_mintemp_diff > 0, 1, 0)) %>%
  group_by(x, y, ssp, month,future, !!facet1, !!!facet2) %>%
  summarize(model_pos = sum(increase)) %>%
  mutate(bins = ifelse(model_pos %in% c(0,1), "All Agree - Decrease",
                       ifelse(model_pos %in% c(2:4), "Most Agree - Decrease",
                              ifelse(model_pos %in% c(5:7), "Slightly more indicate decrease",
                                     ifelse(model_pos %in% c(8,9), "50-50",e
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
  labs(fill = 'Model \nAgreement', title = 'min monthly temp difference')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMinTemp_ModelAgreementMap.pdf'), mintemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

precip_mod_agr_direction <- monthlynormals_cmip %>%
  mutate(increase = ifelse(cmip_precip_ratio > 1, 1, 0)) %>%
  group_by(x, y, ssp,month, future, !!facet1, !!!facet2) %>%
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
  labs(fill = 'Model \nAgreement', title = 'Precipitation Ratio')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/MonthlyNormals/Precip/PDF/MonthlyPrecip_ModelAgreementMap.pdf'), precip_graph, height = 5, width =7, units = 'in', bg = "transparent")

# Range
meantemp_mod_agr_mag <- monthlynormals_cmip %>%
  group_by(x,y,ssp,month, future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_meantemp_diff)- abs(min(cmip_meantemp_diff)))

meantemp_graph <- ggplot(meantemp_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkred')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Mean monthly temp difference range')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMeanTemp_ModelRangeMap.pdf'), meantemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

maxtemp_mod_agr_mag <- monthlynormals_cmip %>%
  group_by(x,y,ssp,month, future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_maxtemp_diff)- abs(min(cmip_maxtemp_diff)))

maxtemp_graph <- ggplot(maxtemp_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkred')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Max monthly temp difference range')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMaxTemp_ModelRangeMap.pdf'), maxtemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

mintemp_mod_agr_mag <- monthlynormals_cmip %>%
  group_by(x,y,ssp,month, future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_mintemp_diff)- abs(min(cmip_mintemp_diff)))

mintemp_graph <- ggplot(mintemp_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkred')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Min monthly temp difference range')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMinTemp_ModelRangeMap.pdf'), mintemp_graph, height = 5, width =7, units = 'in', bg = "transparent")

precip_mod_agr_mag <- monthlynormals_cmip %>%
  group_by(x,y,ssp, month,future,!!facet1, !!!facet2) %>%
  summarize(range = max(cmip_precip_ratio)- abs(min(cmip_precip_ratio)))

precip_graph <- ggplot(precip_mod_agr_mag)+
  geom_raster(aes(x = x , y = y, fill = range)) +
  scale_fill_gradient(low = "white", high = 'darkblue')+ 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Range of Model \nPrediction', title = 'Monthly precipitation ratio range')+
  facet_grid(future+ssp ~ month) + 
  theme_classic()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here('Figures/MonthlyNormals/Precip/PDF/MonthlyPrecip_ModelRangeMap.pdf'), precip_graph, height = 5, width =7, units = 'in', bg = "transparent")

##### DISTRIBUTION PLOTS ----

#aggregate to be able to display by model
count <- monthlynormals_cmip %>%
  mutate(bin_meantemp = round(cmip_meantemp_diff, 2),
         bin_maxtemp = round(cmip_maxtemp_diff, 2),
         bin_mintemp = round(cmip_mintemp_diff, 2),
         bin_precip = round(cmip_precip_ratio)) 

count_meantemp <- count %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  count(bin_meantemp)

count_meantemp_summary <- count_meantemp %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  summarize(min = min(bin_meantemp),max = max(bin_meantemp))

meantemp_probs <- monthlynormals_cmip %>%
  group_by(ssp, future, month, !!facet1, !!facet2) %>%
  summarize(
    q90 = quantile(cmip_meantemp_diff, 0.90, na.rm = TRUE),
    q80 = quantile(cmip_meantemp_diff, 0.80, na.rm = TRUE),
    q70 = quantile(cmip_meantemp_diff, 0.70, na.rm = TRUE),
    q60 = quantile(cmip_meantemp_diff, 0.60, na.rm = TRUE),
    q50 = quantile(cmip_meantemp_diff, 0.50, na.rm = TRUE),
    q40 = quantile(cmip_meantemp_diff, 0.40, na.rm = TRUE),
    q30 = quantile(cmip_meantemp_diff, 0.30, na.rm = TRUE),
    q20 = quantile(cmip_meantemp_diff, 0.20, na.rm = TRUE),
    q10 = quantile(cmip_meantemp_diff, 0.10, na.rm = TRUE),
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

meantemp_graph_hold <- ggplot() +
  geom_bar(data = count_meantemp, aes(x = bin_meantemp, y =n, fill = model),stat = "identity")+
  geom_vline(data = meantemp_probs, aes(xintercept = value),
             color = "#8e908f", linetype = "dashed") +
  geom_vline(xintercept = 0, color = "#636363") +
  labs(x = 'Monthly Mean Temp Difference', y = "Occurrence") +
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

meantemp_graph <- meantemp_graph_hold + 
  if (is.null(facet2)) {
    meantemp_graph <- meantemp_graph_hold + 
    facet_grid(cols = vars(month, !!facet1), rows = vars(ssp, future), scales = 'free_y')
} else {
  meantemp_graph <- meantemp_graph_hold + 
    facet_grid(cols = vars(month, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
}

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMeanTemp_DistributionGraph.pdf'), meantemp_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_meantemp_summary, here('Figures/MonthlyNormals/Temp/Tables/MonthlyMeanTemp_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(meantemp_probs, here('Figures/MonthlyNormals/Temp/Tables/MonthlyMeanTemp_Quantiles_summary.csv'), row.names = FALSE)

count_maxtemp <- count %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  count(bin_maxtemp)

count_maxtemp_summary <- count_maxtemp %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  summarize(min = min(bin_maxtemp),max = max(bin_maxtemp))

maxtemp_probs <- monthlynormals_cmip %>%
  group_by(ssp, future, month, !!facet1, !!facet2) %>%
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
  labs(x = 'Monthly Max Temp Difference', y = "Occurrence") +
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
      facet_grid(cols = vars(month, !!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    maxtemp_graph <- maxtemp_graph_hold + 
      facet_grid(cols = vars(month, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMaxTemp_DistributionGraph.pdf'), maxtemp_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_maxtemp_summary, here('Figures/MonthlyNormals/Temp/Tables/MonthlyMaxtemp_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(maxtemp_probs, here('Figures/MonthlyNormals/Temp/Tables/MonthlyMaxtemp_Quantiles_summary.csv'), row.names = FALSE)

count_mintemp <- count %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  count(bin_mintemp)

count_mintemp_summary <- count_mintemp %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  summarize(min = min(bin_mintemp),max = max(bin_mintemp))

mintemp_probs <- monthlynormals_cmip %>%
  group_by(ssp, future, month, !!facet1, !!facet2) %>%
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
  labs(x = 'Monthly Min Temp Difference', y = "Occurrence") +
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
      facet_grid(cols = vars(month, !!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    mintemp_graph <- mintemp_graph_hold + 
      facet_grid(cols = vars(month, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }

ggsave(here('Figures/MonthlyNormals/Temp/PDF/MonthlyMinTemp_DistributionGraph.pdf'), mintemp_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_mintemp_summary, here('Figures/MonthlyNormals/Temp/Tables/MonthlyMintemp_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(mintemp_probs, here('Figures/MonthlyNormals/Temp/Tables/MonthlyMintemp_Quantiles_summary.csv'), row.names = FALSE)


count_precip <- count %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  count(bin_precip)

count_precip_summary <- count_precip %>%
  group_by(ssp, future, model, month, !!facet1, !!facet2) %>%
  summarize(min = min(bin_precip),max = max(bin_precip))

precip_probs <- monthlynormals_cmip %>%
  group_by(ssp, future, month, !!facet1, !!facet2) %>%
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
  labs(x = 'Monthly Precip Ratio', y = "Occurrence") +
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
      facet_grid(cols = vars(month, !!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    precip_graph <- precip_graph_hold + 
      facet_grid(cols = vars(month, !!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }

ggsave(here('Figures/MonthlyNormals/Precip/PDF/MonthlyPrecip_DistributionGraph.pdf'), precip_graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(count_precip_summary, here('Figures/MonthlyNormals/Precip/Tables/MonthlyPrecip_ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(precip_probs, here('Figures/MonthlyNormals/Precip/Tables/MonthlyPrecip_Quantiles_summary.csv'), row.names = FALSE)






