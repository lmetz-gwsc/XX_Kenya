# Documentation ------------------------------------------------
#Templates
#Over Temperature Threshold Count
#Last Updated March 7, 2025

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


cmip_filename = paste(temperature_metric,"_", threshold,"_threshold_cmip", sep = "")
era5_filename = paste(temperature_metric,"_", threshold,"_threshold_era5", sep = "")

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_temps <- tbl(sc, in_catalog("projects", project.folder, cmip_filename))
era5_temps <- tbl(sc, in_catalog("projects", project.folder, era5_filename))

# Collect data into R Session
cmip_temps <- collect(cmip_temps)
era5_temps <- collect(era5_temps)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_temps %>%
#   filter(future == 2010) %>%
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
cmip_temps <- cmip_temps %>%
  left_join(cat.var, by=c("x","y"))

era5_temps <- era5_temps %>%
  left_join(cat.var, by=c("x","y"))


# Final Step Aggregation and Analysis ------------------------

# Look at distribution of models
ggplot() + 
  geom_boxplot(data = cmip_temps, aes(x = model, y = over_threshold_count_diff)) + 
  facet_wrap(ssp~future)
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

ggsave(here(paste("Figures/TempThreshold_",threshold,"C_ProjectionsMap.png", sep = '')),
       ggplot() + 
         geom_raster(data = temps_bind, aes(x = x, y = y, fill = over_threshold_count)) + 
         facet_wrap(ssp~future) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
         scale_fill_continuous_sequential(pal = 'heat') + 
         labs(fill = paste('number of days \nover ',threshold,'C',sep=''), x = "", y = "") + 
         theme_bw()
       )

ggsave(here(paste("Figures/TempThreshold_",threshold,"C_DifferenceMap.png", sep='')),
       ggplot() + 
         geom_raster(data = temps_agg, aes(x = x, y = y, fill = mean_over_threshold_count_diff)) + 
         facet_wrap(ssp~future) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20')+
         scale_fill_continuous_sequential(pal = 'heat') + 
         labs(fill = paste('difference in \nnumber of days \nover ',threshold,'C',sep=''), x = "", y = "") + 
         theme_bw()
       )


# Graph Visualizations: Projected Future Normals   ---------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_temps %>%
  group_by(.data[[category_name]], future) %>% 
  filter(!is.na(.data[[category_name]])) %>% 
  summarize(med_overthreshold_count = mean(mean_over_threshold_count_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_temps %>%
  left_join(era5_temps_2010, by = c('x', 'y')) %>% # adding era5 normals to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(cmip_overthreshold_count_projs = over_threshold_count_diff + mean_over_threshold_count_era5) %>% # calculate projection
  group_by(model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cmip_overthreshold_count_projs = mean(cmip_overthreshold_count_projs)) %>%
  group_by(future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_cmip_overthreshold_count_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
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
ggsave(here(paste('Figures/TempThresholdsOver',threshold,'Class.png',sep='')), height = 8, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_overthreshold_count, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_overthreshold_count,
                                             ymax = upr_overthreshold_count, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         labs(x = 'Time Period', y = paste('Number of Days ',threshold, 'C or Greater',sep =''), color = 'Time Period') + 
         theme_classic() + 
         facet_grid(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


# Table of median values
overthreshold_count_meds <- comb_proj %>%
  select(.data[[category_name]], ssp, future, med_overthreshold_count) %>%
  mutate(overthreshold = threshold)

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_temps %>%
  group_by( model, ssp, future, .data[[category_name]]) %>% 
  summarize(mean_cmip_overthreshold_count_diff = mean(over_threshold_count_diff)) %>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, .data[[category_name]]) %>%
  filter(!is.na(mean_cmip_overthreshold_count_diff))  %>%
  filter(!is.na(.data[[category_name]])) %>% 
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
ggsave(here(paste('Figures/TempThreshold',threshold,'CDifferenceClass.png', sep='')), height = 8, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_overthreshold_count, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_overthreshold_count,
                                             ymax = upr_overthreshold_count, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = paste('Difference in No. of Days Over ', threshold,'C',sep=''), color = 'Time Period') + 
         theme_classic() + 
         facet_grid(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)


# Table of differences
overthreshold_count_diffs <- comb_diff %>%
  select(.data[[category_name]], ssp, future, med_overthreshold_count) %>%
  mutate(overthreshold = threshold)
