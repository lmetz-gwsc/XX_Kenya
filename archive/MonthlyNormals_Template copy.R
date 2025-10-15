#Templates
#Monthly Temperature Normals
#Last Updated February 19, 2025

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

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_normals <- tbl(sc, in_catalog('projects', project.folder, 'monthlynormals_era5_historic'))
cmip_normals <- tbl(sc, in_catalog('projects', project.folder, 'monthlynormals_cmip'))

# Collect data into R Session
era5_normals <- collect(era5_normals)
cmip_normals <- collect(cmip_normals)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_normals %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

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
ggsave(here('Figures/MeanMonthlyTemp_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_mean_monthly_temp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
         labs(title="Historic Normal Temp", fill = 'Mean Monthly \nTemperature (C)', x = "", y = "")+ 
         theme_classic()
)

#Max
#this is the mean of the daily max temps for each month
ggsave(here('Figures/MaxMonthlyTemp_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_max_monthly_temp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
         labs(title="Historic Normal Temp", fill = 'Max Monthly \nTemperature (C)', x = "", y = "") +
         theme_classic()
)

#Min
#this is the mean of the daily min temps for each month
ggsave(here('Figures/MinMonthlyTemp_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_min_monthly_temp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'heat2', limits=templimits) + 
         labs(title="Historic Normal Temp", fill = 'Min Monthly \nTemperature (C)', x = "", y = "") +
         theme_classic()
)

#### Precipitation  -----
ggsave(here('Figures/MinMonthlyTemp_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = era5_normals, aes(x = x, y = y, fill = era5_mean_monthly_precip)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future) +
         scale_fill_continuous_sequential(pal = 'blues') + 
         labs(title="Historic Normal Precip", fill = 'Mean Monthly \nPrecipitation (mm)', x = "", y = "") +
         theme_classic()
)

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
ggsave(here('Figures/MeanMonthlyTemp_CMIPMap.png'), height = 6, width =7, units = 'in',
       ggplot()+
         geom_raster(data = proj_bind, aes(x = x, y = y, fill = meantemp)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future + ssp) +
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(title='Projected Mean Monthly Temp',fill = 'Mean Monthly \nTemperature (C)', x = "", y = "") +
         theme_classic()
)

#Mean Temp Difference
ggsave(here('Figures/MeanMonthlyTemp_CMIPDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_temp_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_sequential(pal = 'heat') + 
         facet_grid(month ~ future + ssp) +
         labs(fill = 'Monthly \nTemperature \nDifference (C)', x = "", y = "") +
         theme_bw()
)



#Max Temp
ggplot() +
  geom_raster(data = proj_bind, aes(x = x, y = y, fill = maxtemp)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') +
  labs(title='Projected Max Monthly Temp',fill = 'Max Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

#Max Temp Difference
ggplot() +
  geom_raster(data = proj, aes(x = x, y = y, fill = max_temp_diff)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') +
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nMax Temperature \nDifference (C)', x = "", y = "") +
  theme_bw()

#Min Temp
ggplot() +
  geom_raster(data = proj_bind, aes(x = x, y = y, fill = mintemp)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_grid(month ~ future + ssp) +
  scale_fill_continuous_sequential(pal = 'heat2') +
  labs(title='Projected Min Monthly Temp',fill = 'Min Monthly \nTemperature (C)', x = "", y = "") +
  theme_bw()

#Min Temp Difference
ggplot() +
  geom_raster(data = proj, aes(x = x, y = y, fill = min_temp_diff)) +
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_sequential(pal = 'heat') +
  facet_grid(month ~ future + ssp) +
  labs(fill = 'Monthly \nMin Temperature \nDifference (C)', x = "", y = "") +
  theme_bw()


#### Precipitation -----

# Monthly Precip
ggsave(here('Figures/MonthlyPrecip_CMIP_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj_bind, aes(x = x, y = y, fill = precip)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_grid(month ~ future + ssp) +
         scale_fill_continuous_sequential(pal = 'blues') + 
         labs(title='Projected Mean Monthly Precip',fill = 'Mean Monthly \nPrecip (mm)', x = "", y = "") +
         theme_bw()
)

# Precip Ratio
ggsave(here('Figures/MonthlyPrecip_CMIPDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         facet_grid(month ~ future + ssp) +
         labs(fill = 'Monthly \nPrecip \nRatio', x = "", y = "") +
         theme_bw()
)

# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_normals %>%
  group_by(month, future, .data[[category_name]]) %>%   #example: group_by(month, climate_zo, Country)
    summarize(med_meantemp = median(era5_mean_monthly_temp), # finding median value over the category
              med_maxtemp = median(era5_max_monthly_temp),
              med_mintemp = median(era5_min_monthly_temp),
            med_precip = median(era5_mean_monthly_precip)) %>% # finding median value over category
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
  group_by(month, model, ssp, future, .data[[category_name]]) %>%
  summarize(mean_cmip_precip_projs = mean(cmip_precip_projs), # find mean projection by model, ssp, future, and category
            mean_cmip_meantemp_projs = mean(cmip_meantemp_projs),
            mean_cmip_maxtemp_projs = mean(cmip_maxtemp_projs),
            mean_cmip_mintemp_projs = mean(cmip_mintemp_projs)) %>%
  group_by(month, future, ssp, .data[[category_name]]) %>%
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
  filter(!is.na(.data[[category_name]]), 
        !is.na(ssp)) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0" , "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060)),  # make time periods in right order
         month = factor(month))
  
#### Temperature -----

# Mean Temp
ggsave(here('Figures/MonthlyMeanTemp_CMIP_Graph.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_meantemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_meantemp,
                                             ymax = upr_meantemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Month', y = 'Monthly Mean Temperature (C)', color = 'Time Period') + 
         theme_classic() +
         facet_grid(~.data[[category_name]])+     
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Max Temp
ggsave(here('Figures/MonthlyMaxTemp_CMIP_Graph.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_maxtemp, color = future, shape = ssp), 
             position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_maxtemp,
                                             ymax = upr_maxtemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Month', y = 'Monthly Max Temperature (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(~.data[[category_name]])+    #facet_grid(Country~climate_zo)+
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Min Temp
ggsave(here('Figures/MonthlyMinTemp_CMIP_Graph.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_mintemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_mintemp,
                                             ymax = upr_mintemp, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Month', y = 'Monthly Min Temperature (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_grid(~.data[[category_name]])+    #facet_grid(Country~climate_zo)+
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#### Precipitation -----

ggsave(here('Figures/MonthlyPrecip_CMIP_Graph.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_precip, color = future, shape= ssp), 
                  position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_precip,
                                             ymax = upr_precip, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Month', y = 'Mean Monthly Precipitation (mm)', color = 'Time Period') + 
         theme_classic() +
         facet_grid(~.data[[category_name]])+    #facet_grid(Country~climate_zo)+
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_normals %>%
  group_by(month, model, ssp, future, .data[[category_name]]) %>% 
  summarize(mean_cmip_precip_ratio = mean(cmip_precip_ratio), # find mean class projection by model, ssp, and future
            mean_cmip_meantemp_diff = mean(cmip_meantemp_diff),
            mean_cmip_maxtemp_diff = mean(cmip_maxtemp_diff),
            mean_cmip_mintemp_diff = mean(cmip_mintemp_diff) )%>%
  group_by(month,future, ssp, .data[[category_name]]) %>% 
  filter(!is.na(mean_cmip_meantemp_diff)) %>%
  filter(!is.na(.data[[category_name]])) %>% 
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
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### Temperature -----

#Mean Temperature Difference
ggsave(here('Figures/MeanMonthlyTempDifference.png'), height = 6, width =12, units = 'in',
        ggplot() + 
          geom_point(data = comb_diff, aes(x = as.factor(month), y = med_meantemp, color = future, shape = ssp), 
                      position = position_dodge(0.9), stat = 'identity', size = 3) +
          geom_errorbar(data = comb_diff, aes(x = as.factor(month), ymin = lwr_meantemp,
                        ymax = upr_meantemp, color = future, group = future_ssp), position = position_dodge()) +
          scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
          labs(x = 'Month', y = 'Mean Monthly Temperature Difference (C)', color = 'Time Period') + 
          theme_classic() + 
          facet_wrap(~.data[[category_name]], ncol=1)+ 
          theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#Min Temperature Difference
ggsave(here('Figures/MinMonthlyTempDifference.png'), height = 6, width =12, units = 'in',
      ggplot() + 
        geom_point(data = comb_diff, aes(x = as.factor(month), y = med_mintemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
        geom_errorbar(data = comb_diff, aes(x = as.factor(month), ymin = lwr_mintemp,
                      ymax = upr_mintemp, color = future, group = future_ssp), position = position_dodge()) +
        scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
        labs(x = 'Month', y = 'Minimum Temperature Difference (C)', color = 'Time Period') + 
        theme_classic() + 
        facet_wrap(~.data[[category_name]], ncol=1)+ 
        theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#Max Temperature Difference
ggsave(here('Figures/MaxMonthlyTempDifference.png'), height = 6, width =12, units = 'in',
      ggplot() + 
        geom_point(data = comb_diff, aes(x = as.factor(month), y = med_maxtemp, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
        geom_errorbar(data = comb_diff, aes(x = as.factor(month), ymin = lwr_meantemp,
                      ymax = upr_maxtemp, color = future, group = future_ssp), position = position_dodge()) +
        scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
        labs(x = 'Month', y = 'Maximum Temperature Difference (C)', color = 'Time Period') + 
        theme_classic() + 
        facet_wrap(~.data[[category_name]], ncol=1)+ 
        theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


#### Precipitation -----

#Precip Ratio
ggsave(here('Figures/MonthlyPrecipDifferenceClass.png'), height = 6, width =12, units = 'in',
      ggplot() + 
        geom_point(data = comb_diff, aes(x = as.factor(month), y = med_precip, color = future, shape = ssp), 
                   position = position_dodge(0.9), stat = 'identity', size = 3) +
        geom_errorbar(data = comb_diff, aes(x = as.factor(month), ymin = lwr_precip,
                      ymax = upr_precip, color = future, group = future_ssp), position = position_dodge()) +
        scale_color_manual(values = c( '#08bad6', '#ecb67b')) + 
        labs(x = 'Time Period', y = 'Mean Monthly Precipitation Difference (ratio)', color = 'Time Period') + 
        theme_classic() + 
        facet_wrap(~.data[[category_name]], ncol=1)+ 
        theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)
