#Templates
#Precipitation Variability
#Last Updated March 4, 2025

#This script plots coefficient of variation in ERA5 data and daily NEX-GDDP CMIP6 
#future and historic annual precipitation data. 

#Inputs: 
# ERA5 precip normals in tabular format 
# NEX_GDDP CMIP6 normal precipitation data in tabular format 
# both from notebook XX_Normals_Calculations
# NEX_GDDP CMIP6 annual precip summaries
# from notebook XX_Precipitation_Variability
# ERA5 annual summaries from 1990 to 2023 in tabular format 
# from notebook XX_ERA5_Annual_Summary Calculations
# insert your project information where you see [FILL THIS IN]


#Outputs: 
# rasters and graphs of precipitation variability (coefficient of variation) comparing 
# the historical reference period to the future projections

#Project Specific Notes:

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_normals <- tbl(sc, in_catalog('projects', project.folder, 'normals_era5_historic'))
era5_TAP <- tbl(sc, in_catalog('projects', project.folder, 'annualsummary_era5'))
cmip_normals <- tbl(sc, in_catalog('projects', project.folder, 'annual_normals_cmip'))
cmip_annual <- tbl(sc, in_catalog('projects', project.folder, 'precipitation_variability_cmip'))

# Collect data into R Session
era5_normals <- collect(era5_normals)
era5_TAP <- collect(era5_TAP)
cmip_normals <- collect(cmip_normals)
cmip_annual <- collect(cmip_annual)


## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_normals %>%
#.  filter(future == 2010) %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

## Shapefile ---------------------------------------
# pull in vector file for graphing
shapefile <- vect(here("Datasets/shapefiles/[FILL THIS IN].shp"))
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable

cmip_normals <- cmip_normals%>%
  left_join(cat.var, by=c("x","y"))

era5_normals <- era5_normals %>%
  left_join(cat.var, by=c("x","y"))

cmip_annual <- cmip_annual %>%
  left_join(cat.var, by=c("x","y"))

era5_TAP <- era5_TAP %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future CV Difference  ---------------------------------

#### Data Aggregation -----
#### Data Aggregation -----
era5_normals_bind <- era5_normals %>%
  rename(mean_cv_proj = era5_cv_precip)

era5_normals_2010 <- era5_normals %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_normals %>%
  mutate(cmip_cv_ratio = future_cv_precip/hist_cv_precip) %>%
  left_join(era5_normals_2010, by = c('x', 'y', category_name)) %>%
  mutate(cv_proj = cmip_precip_ratio * era5_cv_precip) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_cv_proj = mean(cv_proj), 
            mean_cv_ratio = mean(cmip_cv_ratio))

bind <- proj %>%
  select(x, y, future, ssp, mean_cv_proj) %>%
  bind_rows(era5_normals_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))

# Look at distribution of differences
ggplot() + 
  geom_boxplot(data = cmip_normals, aes(x = model, y = cmip_cv_ratio)) + 
  facet_wrap(ssp~future) +   
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

ggsave(here('Figures/PrecipCVProj_Map.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_cv_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'hawaii') + 
         labs(fill = 'CV \nPrecip', x = "", y = "") +
         theme_classic()
       
)

ggsave(here('Figures/PrecipCVDiff_Map.png'), height = 6, width =7, units = 'in',
       ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_cv_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'Purple-Green', mid = 1) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Precip \nCV\nRatio', x = "", y = "") +
         theme_classic()
)


# Graph Visualizations: Projected Future Precip CV --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_normals %>%
  group_by(.data[[category_name]], future) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_cv = mean(era5_cv_precip)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_normals %>%
  left_join(era5_normals_2010, by = c('x', 'y', category_name)) %>% # adding era5 cv to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(cv_proj = cmip_cv_ratio * era5_cv_precip) %>% # calculate projection
  group_by(model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cv_projs = mean(cv_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_cv_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
  summarize(med_cv = median(mean_cv_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_cv = quantile(mean_cv_projs, 0.025), 
            upr_cv = quantile(mean_cv_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### Mean Wet Day Volume -----
ggsave(here('Figures/PrecipCV_Class.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_cv, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_cv,
                                             ymax = upr_cv, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = 'Precipitation CV (Interannual Variability)', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_normals %>%
  group_by(model, ssp, future, .data[[category_name]]) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_cv_ratio= mean(cmip_cv_ratio))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, .data[[category_name]]) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_cv_ratio)) %>%
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  summarize(med_cv = median(mean_cv_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_cv = quantile(mean_cv_ratio, 0.025), 
            upr_cv = quantile(mean_cv_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### Mean Wet Day Volume -----
ggsave(here('Figures/PrecipCV_RatioClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_cv, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_cv,
                                             ymax = upr_cv, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = 'Precipitation CV Future:Historic Ratio', color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Graph Visualizations: EMP Trumpet Plot ---------------------------------
# Graphs with ERA5 annual precip as linegraph, range of annual precip shaded
TAP_means <- era5_TAP %>%
  group_by(year, .data[[category_name]]) %>%
  summarize(TAP=mean(annual_precip)) %>%
  filter(!is.na(.data[[category_name]]))

#Table output with mean annual precip over the whole time period for each category
MeanAnnualPrecip <- TAP_means %>%
  group_by(.data[[category_name]]) %>%
  summarize(TAP= mean(TAP))


#Table output with mean annual PRECIP over the whole time period for each country and climate zone combo
MeanAnnualPrecip_00to20 <- era5_normals_2010 %>%
  group_by(.data[[category_name]]) %>%
  summarize(mean_val= mean(era5_mean_annual_precip)) %>%
  filter(!is.na(.data[[category_name]]))


#add a shaded bounding box on the total annual precip line plot
##### Create table for bounding box
bound_box_hist <- TAP_means %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(.data[[category_name]]) %>%
  summarize(min_val = min(TAP), 
            max_val = max(TAP))

# Projected difference from past max and min value
bound_box <- cmip_annual %>%
  group_by(.data[[category_name]], ssp, future, model, year) %>%  #group_by(climate_zo, ssp, future)
  summarize(mean_TAP = mean(annual_precip)) %>%
  group_by(ssp, future, model,.data[[category_name]]) %>%
  summarize(min_val = min(mean_TAP), 
            max_val = max(mean_TAP)) %>%
  filter(ssp != 585, future != 2060) %>%
  filter(!is.na(.data[[category_name]])) %>%
  ungroup()%>%
  select(-ssp) %>%
  pivot_wider(names_from = future, values_from = c(min_val, max_val)) %>%
  mutate(percent_diff_min = min_val_2035/min_val_2010, 
         percent_diff_max = max_val_2035/max_val_2010)

bound_box_sum <- bound_box %>%
  group_by(.data[[category_name]]) %>%
  summarize(med_min_diff = median(percent_diff_min), 
            med_max_diff = median(percent_diff_max))


#create a data frame with data for 2035 projections to plot 
future_bound_box <- bound_box_hist %>%
  left_join(bound_box_sum, by = c(category_name)) %>%
  mutate(future_min_val=min_val*med_min_diff) %>%
  mutate(future_max_val = max_val * med_max_diff)%>%
  select(-min_val, -max_val, -med_min_diff, - med_max_diff)

# Find % change in precipitation
cmip_normal_sum <- cmip_normals %>%
  group_by(.data[[category_name]], model, ssp, future) %>%
  summarize(mean_ratio = mean(cmip_precip_ratio)) %>%
  group_by(ssp, future,.data[[category_name]]) %>%
  summarize(median_ratio = median(mean_ratio)) %>%
  filter(!is.na(.data[[category_name]]))

future_MAP <- MeanAnnualPrecip_00to20 %>%
  left_join(cmip_normal_sum, by = c(category_name)) %>%
  mutate(future_mean_val = mean_val*median_ratio)  %>%
  filter(ssp == 245, future == 2035) %>%
  select(-mean_val, -ssp, - future, - median_ratio)

newdf <- expand_grid(year=rep(2025:2045), cat.var %>% distinct(.data[[category_name]]))
TAP_future <- newdf %>%
  full_join(future_bound_box, by=c(category_name)) %>%
  full_join(future_MAP, by=c(category_name)) %>%
  rename(min_val=future_min_val, max_val=future_max_val, mean_val=future_mean_val) 


TAP_bound <- TAP_means %>%
  filter(year %in% c(2000:2020)) %>%
  left_join(bound_box_hist, by = c(category_name))%>%
  left_join(MeanAnnualPrecip_00to20, by = c(category_name))

TAP_means_1990_2023 <- TAP_means %>% 
  filter(year %in% c(1990:2023))

ggsave(here("Figures/PrecipitationVariability_Range.png"), height = 4, width = 7, units = 'in',
       ggplot()+
         geom_ribbon(data = TAP_bound, 
                     aes(x = year, ymin = min_val, ymax = max_val), 
                     alpha = 0.5, fill = '#1d74b9') + 
         geom_line(data=TAP_bound, aes(x=year, y=TAP), color = '#1d74b9')+
         geom_line(data = TAP_bound, 
                   aes(x = year, y = mean_val), color = '#1d74b9') +
         geom_ribbon(data=TAP_future,aes(x = year, ymin = min_val, ymax = max_val), 
                     alpha = 0.5, fill = '#91d5e5')+ 
         geom_line(data = TAP_future, 
                   aes(x = year, y = mean_val), color = '#91d5e5') +
         theme_classic()+
         facet_wrap(~.data[[category_name]])+
         labs(x = 'Year', y = 'Total Annual Precip (mm)') + 
         guides(fill = 'none', color = 'none') + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))+
         theme(panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent')))

# Graph Visualizations: KKH Plot  ---------------------------------
# Graphs with annual precip as points, range of annual precip shaded, and normals 

# Create dataframe with annual precipitation labeled by future
# use CMIP projection and ERA5 data 
annual <- cmip_annual %>%
  group_by(model, year, ssp, future, .data[[category_name]]) %>%
  summarize(annual_precip_mean = mean(annual_precip)) %>%
  group_by(.data[[category_name]], year, future, ssp) %>%          #example: group_by(climate_zo, year, future, ssp)
  summarize(annual_precip = median(annual_precip_mean))

##### Create table for bounding box
bound_box2 <- annual %>%
  group_by(.data[[category_name]], ssp, future) %>%  #group_by(climate_zo, ssp, future)
  summarize(min_val = min(annual_precip), 
            max_val = max(annual_precip))


normals_sum <- annual %>%
  group_by(.data[[category_name]], future, ssp) %>%
  summarize(normal = mean(annual_precip))


#### Bind normals & box to annual values
cmip_graph <- annual%>%
  left_join(bound_box2, by = c(category_name, 'ssp', 'future')) %>%    #example: left_join(bound_box, by = c('climate_zo', 'ssp', 'future')) %>%
  left_join(normals_sum, by = c(category_name, 'ssp', 'future')) %>%  #example: left_join(normals_test, by = c('climate_zo', 'ssp', 'future'))
  mutate(future = factor(future, levels = c(2010, 2035, 2060)), 
         ssp = factor(ssp, levels = c(0, 245, 585))) %>%
  filter(!is.na(.data[[category_name]])) 


ggsave(here('Figures/PrecipitationVariability_245.png'), height = 4, width = 10, units = 'in',
       ggplot() + 
         geom_line(data = cmip_graph[cmip_graph$ssp != 585,], 
                   aes(x = year, y = normal, color = future), lwd = 2) +
         geom_ribbon(data = cmip_graph[cmip_graph$ssp != 585,], 
                     aes(x = year, ymin = min_val, ymax = max_val, fill = future), 
                     alpha = 0.5) + 
         geom_point(data = cmip_graph[cmip_graph$ssp != 585,], 
                    aes(x=year, y = annual_precip, color = future)) + 
         scale_color_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) +
         scale_fill_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) + 
         facet_wrap(~.data[[category_name]]) +    #example:  facet_wrap(~climate_zo) +
         labs(x = 'Year', y = "Precipitation (mm)", title = "245") + 
         theme_classic() + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'), 
               panel.border = element_rect(fill = NA, color = 'black', linewidth = 1), 
               strip.background = element_rect(color = NA), 
               text = element_text(size = 14), 
               panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent'), 
               strip.background.x = element_rect(fill = 'transparent'), 
               strip.background.y = element_rect(fill = 'transparent'))
)


ggsave(here('Figures/PrecipitationVariability_585.png'), height = 4, width = 10, units = 'in',
       ggplot() + 
         geom_line(data = cmip_graph[cmip_graph$ssp != 245,], 
                   aes(x = year, y = normal, color = future), lwd = 2) +
         geom_ribbon(data = cmip_graph[cmip_graph$ssp != 245,], 
                     aes(x = year, ymin = min_val, ymax = max_val, fill = future), 
                     alpha = 0.5) + 
         geom_point(data = cmip_graph[cmip_graph$ssp != 245,], 
                    aes(x=year, y = annual_precip, color = future)) + 
         scale_color_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) +
         scale_fill_manual(values = c('#a2a2a1', '#3c83c5', '#1c4a65')) + 
         facet_wrap(~.data[[category_name]]) +                    #example:  facet_wrap(~climate_zo) +
         labs(x = 'Year', y = "Precipitation (mm)", title = "585") + 
         theme_classic() + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'), 
               panel.border = element_rect(fill = 'transparent', color = 'black', linewidth = 1), 
               strip.background = element_rect(color = NA, fill = 'transparent'), 
               text = element_text(size = 14), 
               panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent'),
               strip.background.x = element_rect(fill = 'transparent'), 
               strip.background.y = element_rect(fill = 'transparent'))
)




