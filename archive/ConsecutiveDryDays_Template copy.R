#Templates
#Consecutive Dry Days
#Template Last Updated March 27, 2025

#This script generates rasters and graphs of consecutive dry days
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of consecutive dry days in tabular format 
# NEX_GDDP CMIP6 count of consecutive dry days historic
# NEX_GDDP CMIP6 count of consecutive dry days future
# all from notebook XX_Consecutive_Dry_Days
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of consecutive dry days comparing 
# the historical reference period to the future projections

#Project Specific Notes:
# CDD defined as XX or more days with 1mm or less precip. 

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/ConsecutiveDryDays/ModelCheck"),recursive = TRUE)
dir.create(here("Figures/ConsecutiveDryDays/PDF"),recursive = TRUE)
dir.create(here("Figures/ConsecutiveDryDays/PNG"),recursive = TRUE)
dir.create(here("Figures/ConsecutiveDryDays/Rasters"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_hist_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_cmip_hist"))

cmip_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_cmip_future"))

era5_cdd <- tbl(sc, in_catalog("projects", project.folder, "cdd_era5"))

cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table))


#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_cdd %>%
#   select(x, y) %>%
#   distinct(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

# Raster Visualizations: Projected Future Normals and Differences  ---------------------------------
## Data Aggregation -----
### CMIP Historical Data Aggregation ----
cmip_hist_cdd_out <- cmip_hist_cdd %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>% # finding out how many multiples of the target run lenght each count is
  mutate(freq = mult * freq_hist) %>% #multiplying to get the frequency of the target run length per year
  group_by(x, y, model, year) %>%
  summarize(freq_sum = sum(freq)) %>% #adding up the frequencies within the year to get a annual total
  group_by(x, y, model) %>%
  summarize(frequency = sum(freq_sum)/21) %>% #taking the average over the time period
  collect()

### CMIP Future Data Aggregation ----
cmip_cdd_2035 <- cmip_cdd %>%
  filter(year %in% c(2025:2045)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>% # finding out how many multiples of the target run lenght each count is
  mutate(freq = mult * freq_fut) %>% #multiplying to get the frequency of the target run length per year
  group_by(x, y, model, year, ssp) %>%
  summarize(freq_sum = sum(freq)) %>% #adding up the frequencies within the year to get a annual total
  group_by(x, y, model, ssp) %>%
  summarize(future_frequency = sum(freq_sum)/21) %>% #taking the average over the time period
  mutate(future = 2035) %>%
  collect()

cmip_cdd_2060 <- cmip_cdd %>%
  filter(year %in% c(2050:2070)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>% # finding out how many multiples of the target run lenght each count is
  mutate(freq = mult * freq_fut) %>% #multiplying to get the frequency of the target run length per year
  group_by(x, y, model, year, ssp) %>%
  summarize(freq_sum = sum(freq)) %>% #adding up the frequencies within the year to get a annual total
  group_by(x, y, model, ssp) %>%
  summarize(future_frequency = sum(freq_sum)/21) %>% #taking the average over the time period
  mutate(future = 2060) %>%
  collect()

cmip_fut_cdd_out <- cmip_cdd_2035 %>%
  bind_rows(cmip_cdd_2060)

### Combining CMIP Historical and Future Data ----
cmip_cdd_out <- cmip_fut_cdd_out %>%
  full_join(cmip_hist_cdd_out, by = c('x', 'y', 'model')) %>%
  mutate(frequency = ifelse(is.na(frequency), 0, frequency), # add 0 where there is no historic value
         future_frequency = ifelse(is.na(future_frequency), 0, future_frequency)) %>% #add 0 where there is no future value
  mutate(freq_diff = future_frequency/frequency)%>% #calculate future:historic ratio
  mutate(freq_diff = ifelse(is.infinite(freq_diff) & future_frequency != 0, 2, 
                            ifelse(is.nan(freq_diff), 1, freq_diff))) # If divided by 0, set to 2

### ERA5 Data Aggregation ----
era5_cdd_2010 <- era5_cdd %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq)) %>%
  group_by (x, y) %>%
  summarize(era5_frequency = sum(freq_sum)/21) %>%
  collect() #not adding future column to this one so we can easily join with cmip data

era5_cdd_1985 <- era5_cdd %>%
  filter(year %in% c(1975:1985)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq)) %>%
  group_by (x, y) %>%
  summarize(era5_frequency = sum(freq_sum)/21) %>%
  mutate(future = 1985) %>%
  collect()

# Creating df with both futures to bind to cmip data for mapping
era5_cdd_out <- era5_cdd_2010 %>%
  mutate(future = 2010) %>%
  bind_rows(era5_cdd_1985)

### Projections ----
cdd_join <- cmip_cdd_out %>%
  full_join(era5_cdd_2010, by = c('x', 'y')) %>%
  mutate(frequency_projection = era5_frequency * freq_diff) %>%
  mutate(frequency = ifelse(is.na(frequency), 0, frequency), 
         era5_frequency = ifelse(is.na(era5_frequency), 0, era5_frequency), 
         frequency_projection = ifelse(is.na(frequency_projection) & future_frequency != 0, future_frequency, 
                       ifelse(frequency_projection == 0 & future_frequency != 0, future_frequency, frequency_projection))) %>%
  group_by(x, y, future, ssp) %>%
  summarize(frequency_mean = sum(frequency_projection)/17, 
            diff_mean = sum(freq_diff)/17) %>%
  filter(!is.na(ssp))

# Bind ERA5 for all time periods
era5_bind <- era5_cdd_out %>%
  rename(frequency_mean = era5_frequency) # rename columns to match with cmip data

cdd_bind <- cdd_join %>%
  bind_rows(era5_bind) %>%
  filter(!is.na(future))

## Look at distribution of model differences ----
ggsave(here('Figures/ConsecutiveDryDays/ModelCheck/CDDDistribution.png'), height = 9, width =7, units = 'in',
       ggplot() + 
         geom_boxplot(data = cmip_cdd_out, aes(x = model, y = freq_diff)) + 
         facet_wrap(ssp~future) + 
         theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 1))
)
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range centered around 1 CANESM5 is outlier in all time periods and ssps

## Maps ----
CDD_DiffMap <- ggplot() + 
  geom_raster(data = cdd_join, aes(x = x, y = y , fill = diff_mean)) + 
  facet_wrap(ssp~future) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
  scale_fill_continuous_diverging(pal = 'green-brown', mid = 1) + 
  labs(x = "", y = "", 
       fill = paste("Future:Historic Ratio\n", run.length.cdd, "-day Dry Streaks", sep = "")) + 
  theme_classic()

ggsave(here('Figures/ConsecutiveDryDays/PNG/ConsecutiveDryDays_DiffMap.png'), CDD_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")
ggsave(here('Figures/ConsecutiveDryDays/PDF/ConsecutiveDryDays_DiffMap.pdf'), CDD_DiffMap, height = 9, width =7, units = 'in', bg = "transparent")

# export map figure as rasters
for(i in 3:6){
  Raster <- cdd_join %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>% ungroup() %>%
                          select(x, y, diff_mean), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/ConsecutiveDryDays/Rasters/ConsecutiveDryDays_Diff_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}


CDDProj <-ggplot() + 
  geom_raster(data = cdd_bind, aes(x = x, y = y, fill = frequency_mean)) + 
  facet_wrap(ssp~future) + 
  scale_fill_continuous_sequential(pal = 'Lajolla', rev = FALSE) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
  labs(x = "", y = "", 
       fill = paste("Annual frequency of \n",run.length.cdd, "-day Dry Streak", sep = "")) + 
  theme_classic()

ggsave(here('Figures/ConsecutiveDryDays/PNG/ConsecutiveDryDays_ProjMap.png'), CDDProj, height = 9, width =7, units = 'in', bg = "transparent")
ggsave(here('Figures/ConsecutiveDryDays/PDF/ConsecutiveDryDays_ProjMap.pdf'), CDDProj, height = 9, width =7, units = 'in', bg = "transparent")

# Export rasters
for(i in 1:6){
  Raster <- cdd_bind %>%
    mutate(ssp = replace_na(ssp, 0)) %>%
    filter(future== futures$Time[i] & ssp == futures$ssp[i])
  
  Raster_export <- rast(Raster %>%
                          ungroup() %>%
                          select(x, y, frequency_mean), crs = "EPSG:4326")
  writeRaster(Raster_export, here(paste('Figures/ConsecutiveDryDays/Rasters/ConsecutiveDryDays_Proj_',futures$Time[i],'_',futures$ssp[i],'.tif',sep="")), overwrite=TRUE)
}
# Graph Visualizations: Projected Future CDD   ---------------------------------
## Data Aggregation ----
cat.var.join <- collect(cat.var)

area_count <- cat.var.join %>%
  group_by(.data[[category_name]]) %>%
  summarize(area_count = n())
### Historical CMIP Data Aggregation -----
hist <- cmip_hist_cdd %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_hist) %>%
  group_by(x, y, model, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y, model) %>%
  summarize(frequency_hist = sum(freq_sum)/21) %>%
  collect()

### Future CMIP Data Aggregation -----
fut_2035 <- cmip_cdd %>%
  filter(year %in% c(2025:2045)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_fut) %>%
  group_by(x, y, model, ssp, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y, model, ssp) %>%
  summarize(frequency_fut = sum(freq_sum)/21) %>%
  mutate(future = 2035) %>%
  collect()

fut_2060 <- cmip_cdd %>%
  filter(year %in% c(2050:2070)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_fut) %>%
  group_by(x, y, model, ssp, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y, model, ssp) %>%
  summarize(frequency_fut = sum(freq_sum)/21) %>%
  mutate(future = 2060) %>%
  collect()

fut_out <- fut_2035 %>%
  bind_rows(fut_2060)

cmip_cdd_graph <- fut_out %>%
  full_join(hist, by = c('x', 'y', 'model')) %>%
  mutate(freq_ratio = frequency_fut/frequency_hist) %>%
  mutate(freq_ratio = ifelse(is.infinite(freq_ratio) & frequency_fut != 0, 2, 
                             ifelse(is.na(freq_ratio), 1, freq_ratio)))


### ERA5 Data Aggregation ----
era5_2010 <- era5_cdd %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(coord = paste(x, y, sep = "_")) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y) %>%
  summarize(frequency_era5 = sum(freq_sum)/21) %>%
  collect()

era5_1985 <- era5_cdd %>%
  filter(year %in% c(1975:1985)) %>%
  filter(count >= run.length.cdd) %>%
  mutate(mult = floor(count/run.length.cdd)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y) %>%
  summarize(frequency_era5 = sum(freq_sum)/21) %>%
  mutate(future = 1985) %>%
  collect()

era5_proj_1 <- era5_2010 %>%
  mutate(future = 2010) %>%
  bind_rows(era5_1985) %>%
  mutate(frequency_era5 = ifelse(is.na(frequency_era5), 0, frequency_era5)) %>%
  right_join(cat.var.join, by = c('x', 'y')) %>%
  right_join(area_count, by = category_name) %>%
  group_by(.data[[category_name]], future, area_count) %>%
  summarize(sum_hold = sum(frequency_era5))%>%
  mutate(med_proj = sum(sum_hold)/area_count) %>%
  mutate(ssp = 0)

### Calculate projections from ERA5 ----
cmip_projs <- cmip_cdd_graph %>%
  right_join(cat.var.join, by = c('x', 'y')) %>%
  right_join(area_count, by = category_name) %>%
  right_join(era5_2010, by = c('x', 'y')) %>%
  mutate(proj = frequency_era5 * freq_ratio) %>%
  group_by(.data[[category_name]], future, ssp, model, area_count) %>%
  summarize(sum_hold = sum(proj)) %>%
  mutate(proj_mean = sum(sum_hold)/area_count) %>%
  filter(!is.na(future)) %>%
  group_by(future, ssp, .data[[category_name]]) %>%
  summarize(med_proj = median(proj_mean), 
            upr_proj = quantile(proj_mean, 0.975), 
            lwr_proj = quantile(proj_mean, 0.025))

# Join Precip and Temp Projection data, add era5 data , and add class labels
comb_proj <- cmip_projs %>%
  bind_rows(era5_proj_1) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("1985|0", "2010|0", "2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), #make ssps in right order
         future = factor(future, levels = c(1985, 2010, 2035, 2060))) # make time periods in right order

### Projections Graphs
#determine the limits of the y axis
Proj_max <- max(comb_proj[, c("med_proj", "upr_proj")], na.rm = TRUE)
Proj_min <- min(comb_proj[, c("med_proj", "lwr_proj")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value
CDDProj_graph <- ggplot() +  
  geom_point(data = comb_proj[which(comb_proj$ssp==0),], aes(x = future, y = med_proj, color = future_ssp),  
             position = position_dodge(0.9), stat = 'identity', size = 5) +
  geom_crossbar(data = comb_proj, aes(x = future, y= med_proj, ymin = lwr_proj,
                                      ymax = upr_proj, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_proj, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
            aes(x = future, y = upr_proj, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  geom_text(data = comb_proj[which(comb_proj$ssp==0),], 
            aes(x = future, y = med_proj, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1, family = "mono") +
  scale_color_manual(values = temp_colors_discrete) + scale_fill_manual(values = temp_colors_discrete) +  
  labs(x = 'Time Period', y = y = paste(run.length.hd, '-day Dry Streak Frequency', sep = ""), color = 'Time Period') + 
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

ggsave(here('Figures/ConsecutiveDryDays/PNG/HotDry_ProjGraph.png'), CDDProj_graph, height = 5, width =7, units='in', bg = "transparent")
ggsave(here('Figures/ConsecutiveDryDays/PDF/HotDry_ProjGraph.pdf'), CDDProj_graph, height = 5, width =7, units = 'in', bg = "transparent")

# Graph Visualizations: Differences CDD   ---------------------------------
cmip_diffs <- cmip_cdd_graph %>%
  right_join(cat.var.join, by = c('x', 'y')) %>%
  right_join(area_count, by = category_name) %>%
  group_by(model, ssp, future, .data[[category_name]], area_count) %>%
  summarize(sum_hold = sum(freq_ratio)) %>%
  mutate(mean_freq_ratio = sum_hold/area_count)%>% # find mean class projection by model, ssp, and future
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  group_by(future, ssp, .data[[category_name]]) %>% 
  summarize(med_ratio = median(mean_freq_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_ratio = quantile(mean_freq_ratio, 0.025), 
            upr_ratio = quantile(mean_freq_ratio, 0.975))%>%
  mutate(med_percent = (med_ratio - 1)*100, 
         lwr_percent = (lwr_ratio - 1)*100, 
         upr_percent = (upr_ratio - 1)*100)

comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

#determine the limits of the y axis
Diff_max <- max(comb_diff[, c("med_percent", "upr_percent")], na.rm = TRUE)
Diff_min <- min(comb_diff[, c("med_percent", "lwr_percent")], na.rm = TRUE)
#y limits are set with these values plus 10% more on the max value

CDDDiff_graph <- ggplot() +  
  geom_hline(yintercept=0,color="#636363")+
  geom_crossbar(data = comb_diff, aes(x = future, y= med_percent, ymin = lwr_percent,
                                      ymax = upr_percent, color= future_ssp, fill=future_ssp, group = future_ssp),
                width = 0.5,alpha = 0.5,
                position = position_dodge(0.8)) +
  geom_text(data = comb_diff[which(comb_diff$ssp!=0),], 
            aes(x = future, y = upr_percent, label = future, color = future_ssp), 
            position = position_dodge(0.9), vjust = -1.5, family = "mono") +
  geom_text(data = comb_diff[which(comb_diff$ssp!=0),], 
            aes(x = future, y = upr_percent, label = paste0("SSP",ssp), color = future_ssp), 
            position = position_dodge(0.9), vjust = -0.2, family = "serif") +
  scale_color_manual(values = temp_colors_discrete) + scale_fill_manual(values = temp_colors_discrete) +  
  labs(x = 'Time Period', y = paste("Percent Difference in", run.length.hd, "-day Dry Streaks", sep = ""), color = 'Time Period') + 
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


ggsave(here('Figures/ConsecutiveDryDays/PNG/HotDry_DiffGraph.png'), CDDDiff_graph, height = 5, width =7, units='in', bg = "transparent")
ggsave(here('Figures/ConsecutiveDryDays/PDF/HotDry_DiffGraph.pdf'), CDDDiff_graph, height = 5, width =7, units = 'in', bg = "transparent")