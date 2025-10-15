#Templates
#Heatwaves
#Last Updated Feb 20, 2025

#This script generates rasters and graphs of heatwaves
#It compares the historical reference period to the CMIP6 projections

#Inputs: 
# ERA5 count of heatwaves in tabular format 
# NEX_GDDP CMIP6 count of heatwaves historic
# NEX_GDDP CMIP6 count of heatwaves future
# all from notebook XX_Heatwaves
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters and graphs of heatwaves comparing 
# the historical reference period to the future projections

#Project Specific Notes:
# Heatwave defined as XX or more days with that reached or exceeded YY C. 

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
cmip_hist_hw <- tbl(sc, in_catalog("projects", project.folder, "heatwave_cmip_hist"))

cmip_hw <- tbl(sc, in_catalog("projects", project.folder, "heatwave_cmip_future"))

era5_hw <- tbl(sc, in_catalog("projects", project.folder, "heatwave_era5"))

cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table))

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_hw %>%
#   select(x, y) %>%
#   distinct(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"

# Raster Visualizations: Projected Future Normals and Differences  ---------------------------------
## Data Aggregation -----
### CMIP Historical Data Aggregation ----
cmip_hist_hw_out <- cmip_hist_hw %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>% # finding out how many multiples of the target run lenght each count is
  mutate(freq = mult * freq_hist) %>% #multiplying to get the frequency of the target run length per year
  group_by(x, y, model, year) %>%
  summarize(freq_sum = sum(freq)) %>% #adding up the frequencies within the year to get a annual total
  group_by(x, y, model) %>%
  summarize(frequency = sum(freq_sum)/21) %>% #taking the average over the time period
  collect()

### CMIP Future Data Aggregation ----
cmip_hw_2035 <- cmip_hw %>%
  filter(year %in% c(2025:2045)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>% # finding out how many multiples of the target run lenght each count is
  mutate(freq = mult * freq_fut) %>% #multiplying to get the frequency of the target run length per year
  group_by(x, y, model, year, ssp) %>%
  summarize(freq_sum = sum(freq)) %>% #adding up the frequencies within the year to get a annual total
  group_by(x, y, model, ssp) %>%
  summarize(future_frequency = sum(freq_sum)/21) %>% #taking the average over the time period
  mutate(future = 2035) %>%
  collect()

cmip_hw_2060 <- cmip_hw %>%
  filter(year %in% c(2050:2070)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>% # finding out how many multiples of the target run lenght each count is
  mutate(freq = mult * freq_fut) %>% #multiplying to get the frequency of the target run length per year
  group_by(x, y, model, year, ssp) %>%
  summarize(freq_sum = sum(freq)) %>% #adding up the frequencies within the year to get a annual total
  group_by(x, y, model, ssp) %>%
  summarize(future_frequency = sum(freq_sum)/21) %>% #taking the average over the time period
  mutate(future = 2060) %>%
  collect()

cmip_fut_hw_out <- cmip_hw_2035 %>%
  bind_rows(cmip_hw_2060)

### Combining CMIP Historical and Future Data ----
cmip_hw_out <- cmip_fut_hw_out %>%
  full_join(cmip_hist_hw_out, by = c('x', 'y', 'model')) %>%
  mutate(frequency = ifelse(is.na(frequency), 0, frequency), # add 0 where there is no historic value
         future_frequency = ifelse(is.na(future_frequency), 0, future_frequency)) %>% #add 0 where there is no future value
  mutate(freq_diff = future_frequency/frequency)%>% #calculate future:historic ratio
  mutate(freq_diff = ifelse(is.infinite(freq_diff) & future_frequency != 0, 2, 
                            ifelse(is.nan(freq_diff), 1, freq_diff))) # If divided by 0, set to 2

### ERA5 Data Aggregation ----
era5_hw_2010 <- era5_hw %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq_sum)) %>%
  group_by (x, y) %>%
  summarize(era5_frequency = sum(freq)/21) %>%
  collect() #not adding future column to this one so we can easily join with cmip data

era5_hw_1985 <- era5_hw %>%
  filter(year %in% c(1975:1985)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq_sum)) %>%
  group_by (x, y) %>%
  summarize(era5_frequency = sum(freq)/21) %>%
  mutate(future = 1985)

# Creating df with both futures to bind to cmip data for mapping
era5_hw_out <- era5_hw_2010 %>%
  mutate(future = 2010) %>%
  bind_rows(era5_hw_1985)

### Projections ----
hw_join <- cmip_hw_out %>%
  full_join(era5_hw_2010, by = c('x', 'y')) %>%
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
era5_bind <- era5_hw_out %>%
  rename(frequency_mean = era5_frequency) # rename columns to match with cmip data

hw_bind <- hw_join %>%
  bind_rows(era5_bind) %>%
  filter(!is.na(future))

## Look at distribution of model differences ----
ggplot() + 
  geom_boxplot(data = cmip_hw_out, aes(x = model, y = freq_diff)) + 
  facet_wrap(ssp~future) + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 1))
#INSERT NOTES ON WHAT YOU SEE HERE
#EXAMPLE: models median range centered around 1 CANESM5 is outlier in all time periods and ssps

## Maps ----
ggsave(here('Figures/Heatwave_DifferenceMap.png'), height = 9, width = 12, units = 'in',
       ggplot() + 
         geom_raster(data = hw_join, aes(x = x, y = y , fill = diff_mean)) + 
         facet_wrap(ssp~future) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
         scale_fill_continuous_diverging(pal = 'green-brown', mid = 1) + 
         labs(x = "", y = "", 
              fill = paste("Future:Historic Ratio\n", run.length.hw, "-day Heatwaves", sep = "")) + 
         theme_classic()
)


ggsave(here('Figures/Heatwave_ProjectionMap.png'), height = 12, width = 12, units = 'in',
       ggplot() + 
         geom_raster(data = hw_bind, aes(x = x, y = y, fill = frequency_mean)) + 
         facet_wrap(ssp~future) + 
         scale_fill_continuous_sequential(pal = 'Lajolla', rev = FALSE) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
         labs(x = "", y = "", 
              fill = paste("Annual frequency of \n",run.length.hw, "-day Heatwave", sep = "")) + 
         theme_classic()
)

# Graph Visualizations: Projected Future hw   ---------------------------------
## Data Aggregation ----
cat.var.join <- collect(cat.var)

area_count <- cat.var.join %>%
  group_by(.data[[category_name]]) %>%
  summarize(area_count = n())
### Historical CMIP Data Aggregation -----
hist <- cmip_hist_hw %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_hist) %>%
  group_by(x, y, model, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y, model) %>%
  summarize(frequency_hist = sum(freq_sum)/21) %>%
  collect()

### Future CMIP Data Aggregation -----
fut_2035 <- cmip_hw %>%
  filter(year %in% c(2025:2045)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_fut) %>%
  group_by(x, y, model, ssp, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y, model, ssp) %>%
  summarize(frequency_fut = sum(freq_sum)/21) %>%
  mutate(future = 2035) %>%
  collect()


fut_2060 <- cmip_hw %>%
  filter(year %in% c(2050:2070)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_fut) %>%
  group_by(x, y, model, ssp, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y, model, ssp) %>%
  summarize(frequency_fut = sum(freq_sum)/21) %>%
  mutate(future = 2060) %>%
  collect()


fut_out <- fut_2035 %>%
  bind_rows(fut_2060)

cmip_hw_graph <- fut_out %>%
  full_join(hist, by = c('x', 'y', 'model')) %>%
  mutate(freq_ratio = frequency_fut/frequency_hist) %>%
  mutate(freq_ratio = ifelse(is.infinite(freq_ratio) & frequency_fut !=0, 2, freq_ratio))


### ERA5 Data Aggregation ----
era5_2010 <- era5_hw %>%
  filter(year %in% c(2000:2020)) %>%
  filter(count >= run.length.hw) %>%
  mutate(coord = paste(x, y, sep = "_")) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y) %>%
  summarize(frequency_era5 = sum(freq_sum)/21) %>%
  collect()

era5_1985 <- era5_hw %>%
  filter(year %in% c(1975:1985)) %>%
  filter(count >= run.length.hw) %>%
  mutate(mult = floor(count/run.length.hw)) %>%
  mutate(freq = mult * freq_era5) %>%
  group_by(x, y, year) %>%
  summarize(freq_sum = sum(freq))%>%
  group_by(x, y) %>%
  summarize(frequency_era5 = sum(freq_sum)/21) %>%
  mutate(future = 1985) %>%
  collect()

era5_proj_1 <- era5_join %>%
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
cmip_projs <- cmip_hw_graph %>%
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
ggsave(here('Figures/Heatwave_ProjectionsClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_proj, aes(x = future, y = med_proj, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_proj, aes(x = future, ymin = lwr_proj,
                                             ymax = upr_proj, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b', '#91d5e5')) + 
         geom_vline(xintercept = c(1.5, 2.5), lwd = 0.5) + 
         labs(x = 'Time Period', y = paste(run.length.hw, '-day Heatwave Frequency', sep = ""), color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+ 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

# Graph Visualizations: Differences hw   ---------------------------------
cmip_diffs <- cmip_hw_graph %>%
  right_join(cat.var.join, by = c('x', 'y')) %>%
  right_join(area_count, by = category_name) %>%
  group_by(model, ssp, future, .data[[category_name]], area_count) %>%
  summarize(sum_hold = sum(freq_ratio)) %>%
  mutate(mean_freq_ratio = sum_hold/area_count)%>% # find mean class projection by model, ssp, and future
  filter(!is.na(.data[[category_name]])) %>% #example: filter(!is.na(Country))
  group_by(future, ssp, .data[[category_name]]) %>% 
  summarize(med_ratio = median(mean_freq_ratio), # calculate median, 2.5% and 97.5% values over 17 models
            lwr_ratio = quantile(mean_freq_ratio, 0.025), 
            upr_ratio = quantile(mean_freq_ratio, 0.975))

comb_diff <- cmip_diffs %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>% #create column for grouping errorbars correctly
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2060|245", "2060|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), #make ssps in right order
         future = factor(future, levels = c(2035, 2060))) # make time periods in right order

ggsave(here('Figures/Heatwave_DifferenceClass.png'), height = 6, width =12, units = 'in',
       ggplot() + 
         geom_point(data = comb_diff, aes(x = future, y = med_ratio, color = future, shape = ssp), 
                    position = position_dodge(0.9), stat = 'identity', size = 3) +
         geom_errorbar(data = comb_diff, aes(x = future, ymin = lwr_ratio,
                                             ymax = upr_ratio, color = future, group = future_ssp), 
                       position = position_dodge()) +
         scale_color_manual(values = c('#08bad6', '#ecb67b')) + 
         labs(x = 'Time Period', y = paste(run.length.hw, "-day Heatwave\n Ratio (future:historic)", sep = ""), 
              color = 'Time Period') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)
