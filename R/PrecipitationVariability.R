#Templates
#Precipitation Variability
#Last Updated May 7, 2025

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
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/PrecipVariability/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/PrecipVariability/PDF"),recursive = TRUE)
dir.create(here("Figures/PrecipVariability/Rasters"),recursive = TRUE)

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
ggsave(here('Figures/PrecipVariability/ModelCheck/PrecipRatioDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_normals, aes(x = model, y = cmip_precip_ratio)) + 
         facet_wrap(ssp~future) +   
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)

#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range within 1.5 degrees CANESM5 is outlier in all time periods and ssps

#Projections
CVProj <- ggplot() + 
  geom_raster(data = bind, aes(x = x, y = y, fill = mean_cv_proj)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(ssp~future, nrow = 3) +
  scale_fill_continuous_sequential(pal = 'hawaii') + 
  labs(fill = 'CV \nPrecip', x = "", y = "") +
  theme_classic()

CVProj

ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_ProjMap.pdf'), CVProj, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 1:6){
  Raster <- bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster[,c(1,2,5)], crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipVariability/Rasters/','PrecipCV_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


#Differences

CVRatio <- ggplot() + 
  geom_raster(data = proj, aes(x = x, y = y, fill = mean_cv_ratio)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  scale_fill_continuous_diverging(pal = 'Purple-Green', mid = 1) + 
  facet_wrap(ssp~future, nrow = 2) +
  labs(fill = 'Precip \nCV\nRatio', x = "", y = "") +
  theme_classic()

CVRatio

ggsave(here('Figures/PrecipVariability/PDF/CVRatio_DiffMap.pdf'), CVRatio, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- proj %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster[,c(1,2,6)], crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/PrecipVariability/Rasters/','CVRatio_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}



# Graph Visualizations: Projected Future Precip CV --------------------------------

#### Data Aggregation  -----
# Calculate ERA5 values by class
era5_proj_1 <- era5_normals %>%
  group_by(across(all_of(category_names)), future) %>% #example: group_by(Country, climate_zo)
  drop_na()%>% # example: filter(!is.na(Country))
  summarize(med_cv = mean(era5_cv_precip)) %>% # finding median value over class
  mutate(ssp = 0) # creating an ssp column


# Aggregate CMIP Projections
cmip_projs <- cmip_normals %>%
  left_join(era5_normals_2010, by = c('x', 'y', category_names)) %>% # adding era5 cv to create projections
  drop_na()%>%
  mutate(cv_proj = cmip_precip_ratio * era5_cv_precip) %>% # calculate projection
  group_by(model, ssp, future, across(all_of(category_names))) %>% #example: group_by(Country, model, ssp, future)
  summarize(mean_cv_projs = mean(cv_proj))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>% #example:  group_by(Country, future, ssp)
  drop_na()%>%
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


#### Coefficient of Variation -----
#determine the limits of the y axis
CV_max <- max(comb_proj[, c("med_cv", "upr_cv")], na.rm = TRUE)
CV_min <- min(comb_proj[, c("med_cv", "lwr_cv")], na.rm = TRUE)
#y limits are set with these values plus and minus one degree

CV_proj <- projection_graph(y_val = med_cv, y_min = lwr_cv, y_max = upr_cv, 
                            y_lab ="Precipitation CV (Interannual Variability)" , y_lab_type = "", 
                                        lim_min = CV_min, lim_max = CV_max, 
                            color_pal = precip_colors_discrete)


ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_ProjGraph.pdf'), CV_proj, height = 5, width =7, units = 'in', bg = "transparent")

# Graph Visualizations: Differences   ---------------------------------

#### Data Aggregation  -----
# Aggregate CMIP Projections
cmip_diffs <- cmip_normals %>%
  group_by(model, ssp, future, across(all_of(category_names))) %>% # example: group_by(Country, climate_zo, model, ssp, future)
  summarize(mean_cv_ratio= mean(cmip_precip_ratio))%>% # find mean class projection by model, ssp, and future
  group_by(future, ssp, across(all_of(category_names))) %>% #example: group_by(Country, future, ssp) %>%
  drop_na() %>%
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

#### PrecipCV Ratio -----

CVRatio_max <- max(comb_diff[, c("med_cv", "upr_cv")], na.rm = TRUE)
CVRatio_min <- if_else(min(comb_diff[, c("med_cv", "lwr_cv")], na.rm = TRUE)>1,1,min(comb_diff[, c("med_cv", "lwr_cv")]))

CVRatio <- difference_graph(yint = 1, y_val = med_cv, y_min = lwr_cv, y_max = upr_cv, 
                            y_lab = 'Precipitation CV Future:Historic Ratio', y_lab_type = "", 
                            lim_min = CVRatio_min, lim_max = CVRatio_max, color_pal = precip_colors_discrete) 

ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_RatioGraph.pdf'), CVRatio, height = 5, width =7, units = 'in', bg = "transparent")


##### MODEL AGREEMENT MAPS -----
# Direction
precipcv_agr <- model_agreement_direction(proj, cmip_cv_ratio, 1, 'Precip CV Ratio Difference')
ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_ModelAgreementMap.pdf'), precipcv_agr, height = 5, width =7, units = 'in', bg = "transparent")

# Range
precipcv_range <- model_agreement_magnitude(dataframe = proj, metric = cmip_cv_ratio, 
                                        color = 'darkblue', title = 'Precip CV Ratio Difference Range') 
ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_ModelRangeMap.pdf'), precipcv_range, height = 5, width =7, units = 'in', bg = "transparent")


##### DISTRIBUTION PLOTS ----
precipcv_dist <- distribution_graph(xint = 1 , dataframe = proj, metric = cmip_cv_ratio, 
                                xlab = "Precip CV Ratio", x_lab_type = "")

ggsave(here('Figures/PrecipVariability/PDF/MeanAnnualTemp_DistributionGraph.pdf'), precipcv_dist$graph, height = 10, width = 15, units = 'in', bg = "transparent")
write.csv(precipcv_dist$table, here('Figures/PrecipVariability/Tables/ModelDistribution_summary.csv'), row.names = FALSE)
write.csv(precipcv_dist$table_qs, here('Figures/PrecipVariability/Tables/Quantiles_summary.csv'), row.names = FALSE)




# Graph Visualizations: EMP Trumpet Plot ---------------------------------
# Graphs with ERA5 annual precip as linegraph, range of annual precip shaded
TAP_means <- era5_TAP %>%
  group_by(year, across(all_of(category_names))) %>%
  summarize(TAP=mean(annual_precip)) %>%
  drop_na()

#Table output with mean annual precip over the whole time period for each category
MeanAnnualPrecip <- TAP_means %>%
  group_by(across(all_of(category_names))) %>%
  summarize(TAP= mean(TAP))


#Table output with mean annual PRECIP over the whole time period for each country and climate zone combo
MeanAnnualPrecip_00to20 <- era5_normals_2010 %>%
  group_by(across(all_of(category_names))) %>%
  summarize(mean_val= mean(era5_mean_annual_precip)) %>%
  drop_na()


#add a shaded bounding box on the total annual precip line plot
##### Create table for bounding box
bound_box_hist <- TAP_means %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(across(all_of(category_names))) %>%
  summarize(min_val = min(TAP), 
            max_val = max(TAP))

# Projected difference from past max and min value
bound_box <- cmip_annual %>%
  group_by(across(all_of(category_names)), ssp, future, model, year) %>%  #group_by(climate_zo, ssp, future)
  summarize(mean_TAP = mean(annual_precip)) %>%
  group_by(ssp, future, model,across(all_of(category_names))) %>%
  summarize(min_val = min(mean_TAP), 
            max_val = max(mean_TAP)) %>%
  filter(future != 2060) %>%
  drop_na()%>%
  ungroup() 

bound_box_2010 <- bound_box %>%
  filter(future == 2010) %>%
  rename(max_val_2010 = max_val, min_val_2010 = min_val) %>%
  select( -c(ssp, future))

bound_box_diff <- bound_box %>%
  filter(future == 2035) %>%
  full_join(bound_box_2010, by = c("model", category_name)) %>%
  mutate(percent_diff_min = min_val/min_val_2010, 
         percent_diff_max = max_val/max_val_2010)

bound_box_sum <- bound_box_diff %>%
  group_by(ssp,across(all_of(category_names))) %>%
  summarize(med_min_diff = median(percent_diff_min), 
            med_max_diff = median(percent_diff_max))


#create a data frame with data for 2035 projections to plot 
future_bound_box <- bound_box_hist %>%
  left_join(bound_box_sum, by = c(category_names)) %>%
  mutate(future_min_val=min_val*med_min_diff) %>%
  mutate(future_max_val = max_val * med_max_diff)%>%
  select(-min_val, -max_val, -med_min_diff, - med_max_diff)

# Find % change in precipitation
cmip_normal_sum <- cmip_normals %>%
  group_by(across(all_of(category_names)), model, ssp, future) %>%
  summarize(mean_ratio = mean(cmip_precip_ratio)) %>%
  group_by(ssp, future,across(all_of(category_names))) %>%
  summarize(median_ratio = median(mean_ratio)) %>%
  drop_na()

future_MAP <- MeanAnnualPrecip_00to20 %>%
  left_join(cmip_normal_sum, by = c(category_name)) %>%
  mutate(future_mean_val = mean_val*median_ratio)  %>%
  filter(future == 2035) %>%
  select(-mean_val,  - future, - median_ratio)

ssps = c(245,585)

newdf <- expand_grid(year=rep(2025:2045, times=2), cat.var %>% distinct(across(all_of(category_names))))
newdf <- newdf %>%
  mutate(ssp = rep(ssps, each =0.5*nrow(newdf)))

TAP_future <- newdf %>%
  full_join(future_bound_box, by=c(category_names,'ssp')) %>%
  full_join(future_MAP, by=c(category_names, 'ssp')) %>%
  rename(min_val=future_min_val, max_val=future_max_val, mean_val=future_mean_val) 


TAP_bound <- TAP_means %>%
  filter(year %in% c(2000:2020)) %>%
  left_join(bound_box_hist, by = c(category_names))%>%
  left_join(MeanAnnualPrecip_00to20, by = c(category_names))

TAP_means_1990_2023 <- TAP_means %>% 
  filter(year %in% c(1990:2023))

TrumpetPlot_hold <- ggplot()+
  geom_ribbon(data = TAP_bound, 
              aes(x = year, ymin = min_val, ymax = max_val), 
              alpha = 0.5, fill = precip_colors_discrete[1]) + 
  geom_line(data=TAP_bound, aes(x=year, y=TAP), color = precip_colors_discrete[1])+
  geom_line(data = TAP_bound, 
            aes(x = year, y = mean_val), color = precip_colors_discrete[1]) +
  geom_ribbon(data=TAP_future,aes(x = year, ymin = min_val, ymax = max_val), 
              alpha = 0.5, fill = precip_colors_discrete[3])+ 
  geom_line(data = TAP_future, 
            aes(x = year, y = mean_val), color = precip_colors_discrete[3]) +
  theme_classic()+
  #facet_wrap(across(all_of(category_names))~ssp, ncol=1)+
  labs(x = 'Year', y = 'Total Annual Precipitation (mm)') + 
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

facet1 <- sym(category_name)
facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL

TrumpetPlot <- TrumpetPlot_hold +
  facet_grid(rows = vars(!!facet1), cols = if (is.null(facet2)) vars(ssp) 
             else vars(ssp, !!facet2))


ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_TrumpetGraph.pdf'), TrumpetPlot, height = 7, width =10, units = 'in', bg = "transparent")


# Graph Visualizations: KKH Plot  ---------------------------------
# Graphs with annual precip as points, range of annual precip shaded, and normals 

# Create dataframe with annual precipitation labeled by future
# use CMIP projection and ERA5 data 
annual <- cmip_annual %>%
  group_by(model, year, ssp, future, across(all_of(category_names))) %>%
  summarize(annual_precip_mean = mean(annual_precip)) %>%
  group_by(across(all_of(category_names)), year, future, ssp) %>%          #example: group_by(climate_zo, year, future, ssp)
  summarize(annual_precip = median(annual_precip_mean))

##### Create table for bounding box
bound_box2 <- annual %>%
  group_by(across(all_of(category_names)), ssp, future) %>%  #group_by(climate_zo, ssp, future)
  summarize(min_val = min(annual_precip), 
            max_val = max(annual_precip))


normals_sum <- annual %>%
  group_by(across(all_of(category_names)), future, ssp) %>%
  summarize(normal = mean(annual_precip))


#### Bind normals & box to annual values
cmip_graph <- annual%>%
  left_join(bound_box2, by = c(category_name, 'ssp', 'future')) %>%    #example: left_join(bound_box, by = c('climate_zo', 'ssp', 'future')) %>%
  left_join(normals_sum, by = c(category_name, 'ssp', 'future')) %>%  #example: left_join(normals_test, by = c('climate_zo', 'ssp', 'future'))
  mutate(future = factor(future, levels = c(2010, 2035, 2060)), 
         ssp = factor(ssp, levels = c(0, 245, 585))) %>%
  drop_na()

Variability245_hold <-  ggplot() + 
  geom_line(data = cmip_graph[cmip_graph$ssp != 585,], 
            aes(x = year, y = normal, color = future), lwd = 2) +
  geom_ribbon(data = cmip_graph[cmip_graph$ssp != 585,], 
              aes(x = year, ymin = min_val, ymax = max_val, fill = future), 
              alpha = 0.5) + 
  geom_point(data = cmip_graph[cmip_graph$ssp != 585,], 
             aes(x=year, y = annual_precip, color = future)) + 
  scale_color_manual(values = c("#2c7fb8", "#73d5d8", "#00cc66")) +
  scale_fill_manual(values = c("#2c7fb8", "#73d5d8", "#00cc66")) + 
  labs(x = 'Year', y = "Precipitation (mm)", title = "245") + 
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
  Variability245 <- Variability245_hold  +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  Variability245 <- Variability245_hold  + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}
ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_KKHGraph_245.pdf'), Variability245, height = 5, width =7, units = 'in', bg = "transparent")


Variability585_hold <- ggplot() + 
  geom_line(data = cmip_graph[cmip_graph$ssp != 245,], 
            aes(x = year, y = normal, color = future), lwd = 2) +
  geom_ribbon(data = cmip_graph[cmip_graph$ssp != 245,], 
              aes(x = year, ymin = min_val, ymax = max_val, fill = future), 
              alpha = 0.5) + 
  geom_point(data = cmip_graph[cmip_graph$ssp != 245,], 
             aes(x=year, y = annual_precip, color = future)) + 
  scale_color_manual(values = c("#2c7fb8", "#5ba3ab", "#58996a")) +
  scale_fill_manual(values = c("#2c7fb8", "#5ba3ab", "#58996a")) + 
  labs(x = 'Year', y = "Precipitation (mm)", title = "585") + 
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
  Variability585 <- Variability585_hold  +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  Variability585 <- Variability585_hold  + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}
ggsave(here('Figures/PrecipVariability/PDF/PrecipCV_KKHGraph_585.pdf'), Variability585, height = 5, width =7, units = 'in', bg = "transparent")

