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

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_heat95 <- tbl(sc, in_catalog('projects', project.folder, '95thpercentile_heat_era5'))
cmip_heat95 <- tbl(sc, in_catalog('projects', project.folder, '95thpercentile_heat_cmip'))

# Collect data into R Session
era5_heat95 <- collect(era5_heat95)
cmip_heat95 <- collect(cmip_heat95)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_heat95 %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_heat95 <- cmip_heat95 %>%
  left_join(cat.var, by=c("x","y"))

era5_heat95 <- era5_heat95 %>%
  left_join(cat.var, by=c("x","y"))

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
ggplot() + 
  geom_boxplot(data = cmip_heat95, aes(x = model, y = heat95_diff)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

ggsave(here('Figures/95thPercentileHeatProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_heat95_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'SunsetDark') + 
         labs(fill = 'Count of Days \nReaching \nHottest 5% of \nHistoric \nDays', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/95thPercentileHeatDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_heat95_diff)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'blue-yellow', rev = TRUE) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Difference\nin Count of Days \nReaching \nHottest 5% of \nHistoric \nDays', x = "", y = "") +
         theme_classic()
)



# Graph Visualizations: Projected Future 95th Percentile Heat Days --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_heat95 %>%
  group_by(.data[[category_name]], future) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_heat95 = mean(mean_heat95_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_heat95 %>%
  left_join(era5_heat95_2010, by = c('x', 'y', category_name)) %>% # adding era5 heat95 to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(heat95_proj = heat95_diff + mean_heat95_era5) %>% # calculate projection
  group_by(model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_heat95_projs = mean(heat95_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_heat95_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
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


#### 95th Percentile Heat Days -----
ggsave(here('Figures/95thPercentileHeat_Class.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_heat95, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_heat95,
                                             ymax = upr_heat95, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Count of 95th Percentile Heat Days', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_heat95 %>%
  group_by(model, ssp, future, .data[[category_name]]) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_heat95_diff= mean(heat95_diff))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, .data[[category_name]]) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_heat95_diff)) %>%
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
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

#### 95th Percentile Heat Days -----
ggsave(here('Figures/95thPercentileHeat_DifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_heat95, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_heat95,
                                             ymax = upr_heat95, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = '95th Percentile Heat Days Difference', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

