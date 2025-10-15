#Templates
#Consecutive Dry Days
#Last Updated October 7, 2024

#This script generates rasters and graphs of consecutive dry days
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of consecutive dry days  in tabular format 
# NEX_GDDP CMIP6 count of consecutive dry days historic, future, and the difference 
# both from notebook 13_Consecutive_Dry_Days

#Outputs: 
# rasters and graphs of consecutive dry days comparing 
# the historical reference period to the future projections

#Project Specific Notes:
#

# Session Initialization -----------------------------------------

# Load libraries
library(sparklyr)
library(dplyr)
library(dbplyr)
library(here)
library(ggplot2)
library(colorspace)
library(tidyterra)
library(terra)
library(ggpubr)
library(tidyr)

# Create a Spark Connection
sc <- spark_connect(
  cluster_id = Sys.getenv("DATABRICKS_CLUSTER_ID"),
  method = "databricks_connect"
)

project.folder= INSERT PROJECT FOLDER HERE
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
#CDD Analysis
cmip_hist_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_cmip_hist"))
cmip_hist_cdd <- collect(cmip_hist_cdd)

cmip_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_cmip_future"))
cmip_cdd <- collect(cmip_cdd)

era5_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_era5"))
era5_cdd <- collect(era5_cdd)

cat.var <- tbl(sc, in_catalog('projects', project.folder,'jordan_countries_kz'))
cat.var <- collect(cat.var)

# pull in vector file for graphing
shapefile <- vect(here("Datasets/[INSERT SHAPEFILE NAME HERE]"))
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

# Raster Visualizations: Projected Future Values and Differences  ---------------------------------

#### Data Aggregation -----

cmip_hist_cdd_3 <- cmip_hist_cdd %>%
  filter(year %in% c(1990:2010)) %>%
  mutate(mult_3 = count/3) %>%
  mutate(freq_3 = mult_3 * freq_hist) %>%
  group_by(x, y, model) %>%
  summarize(frequency = sum(freq_3)/21)

cmip_cdd_2035 <- cmip_cdd %>%
  filter(year %in% c(2025:2045)) %>%
  mutate(mult_3 = count/3) %>%
  filter(count >=3) %>%
  mutate(freq_3 = mult_3 * freq_fut) %>%
  group_by(x, y, model, ssp) %>%
  summarize(future_frequency = sum(freq_3)/21) %>%
  mutate(future = 2035)

cmip_cdd_2050 <- cmip_cdd %>%
  filter(year %in% c(2040:2060)) %>%
  mutate(mult_3 = count/3) %>%
  filter(count >=3) %>%
  mutate(freq_3 = mult_3 * freq_fut) %>%
  group_by(x, y, model, ssp) %>%
  summarize(future_frequency = sum(freq_3)/21) %>%
  mutate(future = 2050)

hist(cmip_cdd_2050$future_frequency)
hist(cmip_hist_cdd$freq_hist)

cmip_cdd_bind <- bind_rows(cmip_cdd_2035, cmip_cdd_2050)

cmip_cdd_3 <- cmip_cdd_bind %>%
  left_join(cmip_hist_cdd_3, by = c('x', 'y', 'model')) %>%
  #mutate(frequency = ifelse(is.na(frequency), 0.1, frequency),
         mutate(freq_diff = future_frequency/frequency) %>%
  filter(!is.na(frequency))

# Look at model differences
ggplot() + 
  geom_boxplot(data = cmip_cdd_3, aes(x = model, y = freq_diff)) + 
  facet_wrap(ssp~future) + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 1))
# most models  predicting close to 0, huge range


# Format ERA5 data 
era5_cdd_3 <- era5_cdd %>%
  filter(year %in% c(1990:2000)) %>%
  mutate(mult_3 = count/3) %>%
  filter(count >=3) %>%
  mutate(freq_3 = mult_3 * freq_era5) %>%
  group_by (x, y) %>%
  summarize(era5_frequency = sum(freq_3)/21)


# Join era5 2000 to cmip data for projections
cdd_join <- cmip_cdd_3 %>%
  full_join(era5_cdd_3, by = c('x', 'y')) %>%
  mutate(era5_frequency = ifelse(is.na(era5_frequency), 0, era5_frequency),
         frequency_projection = era5_frequency * freq_diff) %>%
  group_by(x, y, future, ssp) %>%
  summarize(frequency_mean = sum(frequency_projection)/17, 
            diff_mean = sum(freq_diff)/17) %>%
  filter(!is.na(ssp))

# Bind ERA5 for all time periods
era5_bind <- era5_cdd_3 %>%
  rename(frequency_mean = era5_frequency) %>%
  mutate(future = 2000)

cdd_bind <- cdd_join %>%
  bind_rows(era5_bind) %>%
  filter(!is.na(future))

#### Visualizations -----
ggsave(here('Figures/ThreeDayCDDDifferenceMap.png'), height = 14, width = 12, units = 'in',
       ggplot() + 
         geom_raster(data = cdd_join, aes(x = x, y = y , fill = diff_mean)) + 
         facet_wrap(future~ssp) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
         scale_fill_continuous_sequential(pal = 'heat2') + 
         labs(x = "", y = "", fill = "Future:Historic Ratio\n3-day Hot and Dry Streaks") + 
         theme_classic()
       )


ggsave(here('Figures/ThreeDayCDDProjectMap.png'), height = 10, width = 12, units = 'in',
       ggplot() + 
         geom_raster(data = cdd_bind, aes(x = x, y = y, fill = frequency_mean)) + 
         facet_wrap(future~ssp) + 
         scale_fill_continuous_sequential(pal = 'Lajolla', rev = FALSE) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
         labs(x = "", y = "", fill = 'Annual frequency of \n 3-day Hot & Dry Streak') + 
         theme_classic()
       )

# Graph Visualizations: Future Projections and Differences   ---------------------------------

#### Differences: Data Aggregation -----
cdd_lab <- cmip_cdd_3 %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE),    #example: filter(!is.na(Country), 
         !is.na(ssp)) %>%
    group_by(INSERT YOUR CATEGORICAL VARIABLE, future, ssp, model) %>% #example: group_by(Country, climate_zo, future, ssp, model)
  summarize(mean_diff = max(freq_diff))

cdd_df <- as.data.frame(cdd_lab)

cdd_df <- cdd_df %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE, future, ssp) %>% #EXA,PLE: group_by(Country, climate_zo, future, ssp)
  summarize(med_freq_diff = median(mean_diff),
            lwr_freq_diff = quantile(mean_diff, 0.025), 
            upr_freq_diff = quantile(mean_diff, 0.975))  %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>%
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", 
                                                    "2050|245", "2050|585"))) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE)) %>% #example: filter(!is.na(Country)) 
  mutate(ssp = factor(ssp, levels = c(245, 585)), 
         future = factor(future, levels = c(2035, 2050)))

#### Differences Visualization -----
ggsave(here("Figures/ThreeDayCDD_CountryKZ.png"), height = 4.5, width = 9, units = 'in',
 ggplot() + 
  geom_hline(yintercept = 1, linetype = 'dashed') +
  geom_point(data = cdd_df, aes(x = INSERT YOUR CATEGORICAL VARIABLE, y = med_freq_diff, shape = future, color = ssp), #example: x=Country
             stat = 'identity', position = position_dodge(.9), size = 2) + 
  geom_errorbar(data = cdd_df, aes(x = INSERT YOUR CATEGORICAL VARIABLE, ymin = lwr_freq_diff,  #example: x=Country
                                   ymax = upr_freq_diff, color = ssp, group = future_ssp), 
                position = position_dodge(), alpha = 0.3)+
  scale_color_manual(values = c('#1d74b9','#ecb67b')) +
  geom_vline(xintercept = c(1.5, 2.5, 3.5),color = 'black', lwd = 0.3) + 
  labs(x = "INSERT YOUR CATEGORICAL VARIABLE", y = "Future:Historic Ratio 3-Day Consecutive Dry Days", fill = "Period | SSP") +   #example: x=Country
  theme_classic() + 
  theme(axis.text.x = element_text(angle = 30, hjust =.9, vjust = 1), 
        panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted')) + 
  facet_wrap(.~INSERT YOUR CATEGORICAL VARIABLE)  #example: facet_wrap(.~climate_zo)
 )
 

#### Projections: Data Aggregation -----

# Join era5 2000 to cmip data for projections
cdd_join_model <- cmip_cdd_3 %>%
  full_join(era5_cdd_3, by = c('x', 'y')) %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE), # example: filter(!is.na(Country)
         !is.na(ssp)) %>%
  mutate(era5_frequency = ifelse(is.na(era5_frequency), 0, era5_frequency),
         frequency_projection = era5_frequency * freq_diff) #%>%

era5_proj_1 <- era5_cdd_3 %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE)) %>%   # example: filter(!is.na(Country)
  group_by(INSERT YOUR CATEGORICAL VARIABLE) %>%               #example: group_by(Country, climate_zo)
  summarize(med_freq = mean(era5_frequency))%>% # finding median value over the class
  mutate(future = 2000, ssp = 0) # creating a future and ssp column

cdd_df_model <- cdd_join_model %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLE, future, ssp) %>%   #example: group_by(Country, climate_zo, future, ssp) %>%
  summarize(med_freq = median(frequency_projection),
            lwr_freq = quantile(frequency_projection, 0.025), 
            upr_freq = quantile(frequency_projection, 0.975))
 
# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cdd_df_model %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2000|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(2000, 2035, 2050))) # make time periods in right order


#### Projections: Visualizations -----
ggsave(here("Figures/ThreeDayCDDProject_CountryKZ.png"), height = 4.5, width = 9, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = INSERT YOUR CATEGORICAL VARIABLE, y = med_freq, shape = future, color = ssp), #example: x= Country
                    stat = 'identity', position = position_dodge(.9), size = 2) + 
         geom_errorbar(data = comb_proj, aes(x = INSERT YOUR CATEGORICAL VARIABLE, ymin = lwr_freq,                #example: x= Country
                                          ymax = upr_freq, color = ssp, group = future_ssp), 
                       position = position_dodge(), alpha = 0.3)+
         scale_color_manual(values = c('#1d74b9','#08bad6','#ecb67b')) +
         geom_vline(xintercept = c(1.5, 2.5, 3.5),color = 'black', lwd = 0.3) + 
         labs(x = "INSERT YOUR CATEGORICAL VARIABLE", y = "3-Day Consecutive Dry Days Projections", fill = "Period | SSP") +   #example: x= Country
         theme_classic() + 
         theme(axis.text.x = element_text(angle = 30, hjust =.9, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted')) + 
         facet_wrap(.~INSERT YOUR CATEGORICAL VARIABLE)   #example: facet_wrap(.~climate_zo)
)
 
# ERA5 Historical Time Series -----------------------------------------

#### Data Aggregation ----- 
era5_cdd_annual <- era5_cdd %>%
  mutate(mult_3 = count/3) %>%
  filter(count >=3) %>%
  mutate(freq_3 = mult_3 * freq_era5)%>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE)) %>%    #example: filter(!is.na(Country)) 
  group_by(year, INSERT YOUR CATEGORICAL VARIABLE) %>%   #example: group_by(year, Country, climate_zo)
  summarize(mean_cdd=max(freq_3))

#### Data Visualization -----
ggsave(here('Figures/AnnualCDD3daystreaksHistoricalScatterbyClass.png'), height = 6, width =7, units = 'in',
       ggplot(era5_cdd_annual, aes(x=year, y=mean_cdd, color=INSERT YOUR CATEGORICAL VARIABLE))+  #example: color= climate_zo
         geom_point()+
         theme_classic()+
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(x = 'Year', y = 'Historic 3-Day Consecutive Dry Days', color = 'Koppen Zone') + 
         facet_wrap(~INSERT YOUR CATEGORICAL VARIABLE)+    #example:  facet_wrap(~Country)+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))+
         geom_smooth(method=lm, se=TRUE)
)

#use linear model to examine trends
lmCDD = lm(mean_cdd~year+INSERT YOUR CATEGORICAL VARIABLE, data = era5_cdd_annual) #Create the linear regression
# example: lm(mean_cdd~year+Country+climate_zo, data = era5_cdd_annual)
summary(lmCDD) 
#year is not a significant predictor



