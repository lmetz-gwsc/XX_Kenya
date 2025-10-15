#Templates
#Cold Wet Days
#Last Updated February 20, 2025

#This script plots annual normals for ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data. 

#Inputs: 
# ERA5 monthly normal number of days with concurrent cold and wet days in tabular format 
# NEX_GDDP CMIP6 monthly normal number of days with concurrent cold and wet days in tabular format
# both from notebook XX_Concurrent_ColdWet
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of total snow days and the ratio of snow to rain days for the winter months 
# for the historical and future time periods

#Project Specific Notes:
#
# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_snow <- tbl(sc, in_catalog("projects", project.folder, "snowdays_cmip"))
era5_snow <- tbl(sc, in_catalog("projects", project.folder, "snowdays_era5"))

# Collect data into R Session
cmip_snow <- collect(cmip_snow)
era5_snow <- collect(era5_snow)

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

## Join to Categorical Variable ------------------------
era5_snow <- era5_snow %>%
  left_join(cat.var, by=c("x","y"))

cmip_snow <- cmip_snow %>%
  left_join(cat.var, by=c("x","y"))


# Raster Visualizations: Projected Future Normals and Differences  ---------------------------------

#### Data Aggregation -----

# Define winter, identify the months you'd like to evaluate
winter_months <- c([FILL THIS IN])  # example, to define winter as November to March: winter_months <- c(11,12,1,2,3)

era5_winter <- era5_snow %>%
  filter(month %in% winter_months)

cmip_winter <- cmip_snow %>%
  filter(month %in% winter_months)

# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_winter, aes(x = model, y = snowdays_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median largely agree on a decrease but the ranges are variable

era5_winter_bind <- era5_winter %>%
  rename(mean_snowdays_proj = mean_snowdays_era5,
         mean_wetdays_proj = mean_wetdays_era5)


era5_winter_2010 <- era5_winter %>%
  filter(future == 2010) %>%
  select(-future) 


proj <- cmip_winter %>%
  left_join(era5_winter_2010, by = c('x', 'y', 'month')) %>%
  mutate(snowdays_proj = snowdays_diff + mean_snowdays_era5,
         wetdays_proj = wetdays_diff + mean_wetdays_era5) %>%
  group_by(x, y, month, future, ssp) %>%
  summarize(mean_snowdays_proj = mean(snowdays_proj), 
            mean_snowdays_diff = mean(snowdays_diff),
            mean_wetdays_proj = mean(wetdays_proj), 
            mean_wetdays_diff = mean(wetdays_diff))

bind <- proj %>%
  select(x, y, month, future, ssp, mean_snowdays_proj,mean_wetdays_proj) %>%
  bind_rows(era5_winter_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060))) %>%
  mutate(snowrain_ratio=(mean_snowdays_proj/mean_wetdays_proj)*100)


#### Snow Metric Rasters ---------
ggsave(here('Figures/MeanMonthlySnowDaysProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_snowdays_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(month~future+ssp) +
         scale_fill_continuous_sequential(pal = 'blues') + 
         labs(fill = 'Mean Monthly \nSnowdays', x = "", y = "") +
         theme_classic()
)

ggsave(here('Figures/MeanMonthlySnowDaysDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_snowdays_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Blue-Red3', rev = TRUE) + 
         facet_wrap(month~future+ssp) +
         labs(fill = 'Monthly \nSnowday \nDifference', x = "", y = "") +
         theme_classic()
)

ggsave(here('Figures/MeanMonthlySnowRainRatio_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = snowrain_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_sequential(pal = 'blues') + 
         facet_wrap(month~future+ssp) +
         labs(fill = 'Percent of Precip \nFalling as Snow', x = "", y = "") +
         theme_classic()
)


# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_winter %>%
  mutate(snowpercent=(mean_snowdays_era5/mean_wetdays_era5)*100) %>%
  group_by(.data[[category_name]],future, month) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_snowdays = mean(mean_snowdays_era5), # finding median value over the class
            med_wetdays = mean(mean_wetdays_era5),
            med_snowpercent = mean(snowpercent)) %>% # finding median value over class
  mutate(ssp = 0) # creating a future and ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_winter %>%
  left_join(era5_winter_2010, by = c('x', 'y', 'month', category_name)) %>% # adding era5 normals to create projections
  mutate(cmip_snowday_projs = snowdays_diff + mean_snowdays_era5, # calculate projection
         cmip_wetday_projs = wetdays_diff + mean_wetdays_era5) %>% # calculate projection
  mutate(cmip_snowpercent_projs = (cmip_snowday_projs/cmip_wetday_projs)*100) %>%
  group_by( month, model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cmip_snowday_projs = mean(cmip_snowday_projs), # find mean class projection by model, ssp, and future
            mean_cmip_wetday_projs = mean(cmip_wetday_projs),
            mean_cmip_snowpercent_projs = mean(cmip_snowpercent_projs)) %>%
  group_by(month, future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_cmip_snowday_projs)) %>%
  filter(!is.na(mean_cmip_wetday_projs)) %>%
  filter(!is.na(mean_cmip_snowpercent_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
  summarize(med_snowdays = median(mean_cmip_snowday_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_snowdays = quantile(mean_cmip_snowday_projs, 0.025), 
            upr_snowdays = quantile(mean_cmip_snowday_projs, 0.975), 
            med_wetdays = median(mean_cmip_wetday_projs), 
            lwr_wetdays = quantile(mean_cmip_wetday_projs, 0.025), 
            upr_wetdays = quantile(mean_cmip_wetday_projs, 0.975),
            med_snowpercent = median(mean_cmip_snowpercent_projs), 
            lwr_snowpercent = quantile(mean_cmip_snowpercent_projs, 0.025), 
            upr_snowpercent = quantile(mean_cmip_snowpercent_projs, 0.975))

# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0","2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060)), # make time periods in right order
         month = factor(month, levels = winter_months)) # make time periods in right order


#### Projected Snow Days -----
ggsave(here('Figures/MeanMonthlySnowDaysClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_snowdays, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_snowdays,
                                             ymax = upr_snowdays, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Months', y = 'Mean Monthly Snow Days (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


#### Projected Snow Percent -----
ggsave(here('Figures/SnowDaysPercentMonthlyClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = month, y = med_snowpercent, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = month, ymin = lwr_snowpercent,
                                             ymax = upr_snowpercent, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Months', y = 'Percent of Precip \nFalling as Snow', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ #example: facet_wrap(Country~climate_zo)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


# Graph Visualizations: Differences   ---------------------------------

cmip_winter_diffs <- cmip_winter %>%
  mutate(snowpercent = (mean_snowdays/mean_wetdays)*100,
         snowpercent_hist = (mean_snowdays_hist/mean_wetdays_hist)*100) %>%
  mutate(snowpercent_diff = snowpercent-snowpercent_hist)


#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_winter_diffs %>%
  group_by( month, model, ssp, future, .data[[category_name]]) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_cmip_snowdays_diff = mean(snowdays_diff), # find mean class projection by model, ssp, and future
            mean_cmip_wetdays_diff = mean(wetdays_diff),
            mean_cmip_snowpercent_diff = mean(snowpercent_diff)) %>%
  group_by( month, future, ssp, .data[[category_name]]) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_cmip_snowdays_diff)) %>%
  filter(!is.na(mean_cmip_wetdays_diff)) %>%
  filter(!is.na(mean_cmip_snowpercent_diff)) %>%
  filter(!is.na(.data[[category_name]])) %>% 
  summarize(med_snowdays = median(mean_cmip_snowdays_diff), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_snowdays = quantile(mean_cmip_snowdays_diff, 0.025), 
            upr_snowdays = quantile(mean_cmip_snowdays_diff, 0.975), 
            med_wetdays = median(mean_cmip_wetdays_diff), 
            lwr_wetdays = quantile(mean_cmip_wetdays_diff, 0.025), 
            upr_wetdays = quantile(mean_cmip_wetdays_diff, 0.975),
            med_snowpercent = median(mean_cmip_snowpercent_diff), 
            lwr_snowpercent = quantile(mean_cmip_snowpercent_diff, 0.025), 
            upr_snowpercent = quantile(mean_cmip_snowpercent_diff, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c( 245, 585)), #make ssps in right order
         future = factor(future, levels = c( 2035, 2060)), # make time periods in right order
         month = factor(month, levels = winter_months)) # make time periods in right order

#### Difference in Snowdays -----
ggsave(here('Figures/MonthlySnowdaysDifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = month, y = med_snowdays, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = month, ymin = lwr_snowdays,
                                             ymax = upr_snowdays, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Months', y = 'Monthly Snowday Difference (C)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

ggsave(here('Figures/MonthlySnowdaysRatioDifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = month, y = med_snowpercent, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = month, ymin = lwr_snowpercent,
                                             ymax = upr_snowpercent, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Months', y = 'Change in the Percent of Days with Snow', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

