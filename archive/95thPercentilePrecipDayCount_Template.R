#Templates
# 95th Percentile Precipitation Day Count
#Last Updated February 13, 2025

#This script plots the number of days reaching the historic 95th percentile daily precipitation
#event for ERA5 data and daily NEX-GDDP CMIP6 future and historic precipitation data. 

#Inputs: 
# ERA5 Heavy Precipitation Days Count metrics in tabular format 
# NEX_GDDP CMIP6 Heavy Precipitation Days Count metrics in tabular format 
# both from notebook XX_95thPercentile_Precipitation_Day_Count
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of Heavy Precipitation Days Count comparing  
# the historical reference period to the future projections

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/95thPercentilePrecipDayCount/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/95thPercentilePrecipDayCount/PDF"),recursive = TRUE)
dir.create(here("Figures/95thPercentilePrecipDayCount/PNG"),recursive = TRUE)
dir.create(here("Figures/95thPercentilePrecipDayCount/Rasters"),recursive = TRUE)
# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_precipdays <- tbl(sc, in_catalog('projects', project.folder, 'extreme_precip_days_era5'))
cmip_precipdays <- tbl(sc, in_catalog('projects', project.folder, 'extreme_precip_days_cmip'))

# Collect data into R Session
era5_precipdays <- collect(era5_precipdays)
cmip_precipdays <- collect(cmip_precipdays)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_precipdays %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
cmip_precipdays <- cmip_precipdays %>%
  left_join(cat.var, by=c("x","y"))

era5_precipdays <- era5_precipdays %>%
  left_join(cat.var, by=c("x","y"))

# Raster Visualizations: Projected Future precipdays and Differences  ---------------------------------

#### Data Aggregation -----
era5_precipdays_bind <- era5_precipdays %>%
  rename(mean_precip95_proj = mean_precip95_era5)

era5_precipdays_2010 <- era5_precipdays %>%
  filter(future == 2010) %>%
  select(-future)

proj <- cmip_precipdays %>%
  left_join(era5_precipdays_2010, by = c('x', 'y')) %>%
  mutate(precip95_proj = precip95_ratio * mean_precip95_era5) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_precip95_proj = mean(precip95_proj), 
            mean_precip95_ratio = mean(precip95_ratio))

bind <- proj %>%
  select(x, y, future, ssp, mean_precip95_proj) %>%
  bind_rows(era5_precipdays_bind) %>%
  mutate(future = factor(future, levels = c(1985, 2010, 2035, 2060)))


#### Heavy Precipitation Days Count (precip95) -----
# Look at distribution of differences
ggsave(here('Figures/95thPercentilePrecipDayCount/ModelCheck/95thPercentilePrecipDayCountDiffDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_precipdays, aes(x = model, y = precip95_ratio)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE:models median range all clustered around 0

heavyraincountProj <-ggplot() + 
         geom_raster(data = bind, aes(x = x, y = y, fill = mean_precip95_proj)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         facet_wrap(ssp~future, nrow = 3) +
         scale_fill_continuous_sequential(pal = 'greens') + 
         labs(fill = 'Days \nReaching \n95th \n Percentile\nPrecip\nEvent', x = "", y = "") +
         theme_classic()
ggsave(here('Figures/95thPercentilePrecipDayCount/PNG/95thPercentilePrecipDayCount_ProjMap.png'), heavyraincountProj, height = 9, width =7, units = 'in', bg = "transparent")
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_ProjMap.pdf'), heavyraincountProj, height = 9, width =7, units = 'in', bg = "transparent")

# Raster exports
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, mean_precip95_proj), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/95thPercentilePrecipDayCount/Rasters/95thPercentilePrecipDayCount_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}

#### Difference Map ----

heavyraincount_DiffMap <- ggplot() + 
         geom_raster(data = proj, aes(x = x, y = y, fill = mean_precip95_ratio)) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
         scale_fill_continuous_diverging(pal = 'tropic', rev = TRUE) + 
         facet_wrap(ssp~future, nrow = 2) +
         labs(fill = 'Difference \nin Days \nReaching \n95th \n Percentile\nPrecip\nEvent\n(Ratio)', x = "", y = "") +
         theme_classic()

ggsave(here('Figures/95thPercentilePrecipDayCount/PNG/95thPercentilePrecipDayCount_DiffMap.png'), heavyraincount_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_DiffMap.pdf'), heavyraincount_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
proj <- proj %>%
  mutate(mean_precip95_pdiff = (mean_precip_95_ratio - 1)*100)

for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, mean_precip_pdiff), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/95thPercentilePrecipDayCount/Rasters/95thPercentilePrecipDayCount_PDiff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


# Graph Visualizations: Projected Future Heavy Precipitation Days Count Metrics --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_precipdays %>%
  group_by(.data[[category_name]], future) %>% #example: group_by(Country, climate_zo)
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country))
  summarize(med_precip95 = mean(mean_precip95_era5)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_precipdays %>%
  left_join(era5_precipdays_2010, by = c('x', 'y', category_name)) %>% # adding era5 precipdays to create projections
  filter(!is.na(.data[[category_name]])) %>%
  mutate(precip95_proj = precip95_ratio * mean_precip95_era5) %>% # calculate projection
  group_by(model, ssp, future, .data[[category_name]]) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_precip95_projs = mean(precip95_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, .data[[category_name]]) %>% #example:  group_by(Country, future, ssp)
  filter(!is.na(mean_precip95_projs)) %>%
  filter(!is.na(.data[[category_name]])) %>%  # example: filter(!is.na(Country)) 
  summarize(med_precip95 = median(mean_precip95_projs), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precip95 = quantile(mean_precip95_projs, 0.025), 
            upr_precip95 = quantile(mean_precip95_projs, 0.975))


# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order


#### Heavy Precip Days Count -----
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_precip95", "upr_precip95")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_precip95", "lwr_precip95")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
heavyraincountProj_graph <- ggplot() +  
  geom_point(data = comb_proj[which(comb_proj$ssp==0),], aes(x = future, y = med_precip95, color = future_ssp),  
             position = position_dodge(0.9), stat = 'identity', size = 5) +
  geom_crossbar(data = comb_proj, aes(x = future, y= med_precip95, ymin = lwr_precip95,
                                      ymax = upr_precip95, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_precip95, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_precip95, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  geom_text(data = comb_proj[which(comb_proj$ssp==0),], 
            aes(x = future, y = med_precip95, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1, family = "mono") +
  scale_color_manual(values = temp_colors_discrete) + scale_fill_manual(values = temp_colors_discrete) +  
  labs(x = 'Time Period', y = "Number of Days Reaching Historic \n95th Percentile Rain Day", color = 'Time Period') + 
  scale_y_continuous(limits = c(Proj_min, Proj_max*1.1))+
  theme_classic() + 
  facet_wrap(~.data[[category_name]], ncol=2)+ 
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

ggsave(here('Figures/95thPercentilePrecipDayCount/PNG/95thPercentilePrecipDayCount_ProjGraph.png'), heavyraincountProj_graph, height = 5, width =7, units='in', bg = "transparent")
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_ProjGraph.pdf'), heavyraincountProj_graph, height = 5, width =7, units = 'in', bg = "transparent")

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_precipdays %>%
  group_by(model, ssp, future, .data[[category_name]]) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_precip95_ratio= mean(precip95_ratio))%>% # find mean class projection by model, ssp, and future
  group_by( future, ssp, .data[[category_name]]) %>% #example: group_by(Country, future, ssp) %>%
  filter(!is.na(mean_precip95_ratio)) %>%
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  summarize(med_precip95 = median(mean_precip95_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_precip95 = quantile(mean_precip95_ratio, 0.025), 
            upr_precip95 = quantile(mean_precip95_ratio, 0.975))

# add class labels
comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#### Heavy Precipitation Days Count -----
#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_precip95", "upr_precip95")], na.rm = TRUE)
Diff_min <- if_else(min(precip_diff[, c("med_precip95", "lwr_precip95")], na.rm = TRUE)>0,0,min(precip_diff[, c("med_precip95", "lwr_precip95")]))

#y limits are set with these values plus 10% more on the max value

heavyraincountDiff_graph <- ggplot() +  
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = future, y= med_precip95, ymin = lwr_precip95,
                                      ymax = upr_precip95, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_diff[which(comb_diff$ssp!=0),], 
            aes(x = future, y = upr_precip95, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_diff[which(comb_diff$ssp!=0),], 
            aes(x = future, y = upr_precip95, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + scale_fill_manual(values = temp_colors_discrete) +  
  labs(x = 'Time Period', y = 'Difference in Number of Days \nReaching Historic 5% Wettest Days', color = 'Time Period') + 
  scale_y_continuous(limits = c(Diff_min, Diff_max*1.1))+
  theme_classic() + 
  facet_wrap(~.data[[category_name]], ncol=2)+ 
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


ggsave(here('Figures/95thPercentilePrecipDayCount/PNG/95thPercentilePrecipDayCount_DiffGraph.png'), heavyraincountDiff_graph, height = 5, width =7, units='in', bg = "transparent")
ggsave(here('Figures/95thPercentilePrecipDayCount/PDF/95thPercentilePrecipDayCount_DiffGraph.pdf'), heavyraincountDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")
