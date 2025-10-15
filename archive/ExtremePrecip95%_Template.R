#### Extreme Precip Threshold Count ###

## How many days are predicted to be over the 95th daily precipitation event compared to past time points?

## This code includes maps and bar graphs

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

# Create a Spark Connection
sc <- spark_connect(
  cluster_id = Sys.getenv("DATABRICKS_CLUSTER_ID"),
  method = "databricks_connect"
)

project.folder= "27_colombia"
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
# Pull in data from Databricks

cmip_extprecip <- tbl(sc, in_catalog("projects", project.folder, "extreme_precip_days_cmip"))
cmip_extprecip <- collect(cmip_extprecip)
era5_extprecip <- tbl(sc, in_catalog("projects", project.folder, "extreme_precip_days_era5"))
era5_extprecip <- collect(era5_extprecip)

cat.var1 <- tbl(sc, in_catalog('projects', project.folder,'colombia_country'))
cat.var1 <- collect(cat.var1)

cat.var2 <- tbl(sc, in_catalog('projects', project.folder,'colombia_zone'))
cat.var2 <- collect(cat.var2)

cat.var <- cat.var1 %>%
  full_join(cat.var2, by=c("x","y"))

# pull in vector file for graphing
shapefile <- vect(here("Datasets/AOI countries/countries_AOI.shp"))
#example: shapefile <- vect(here("Datasets/maldives_land.shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

### COMBINE CMIP DATAFRAMES

cmip_ext <- cmip_extprecip %>%
  mutate(precip95_ratio = mean_precip95_fut/mean_precip95_hist)

# Look at model differences
ggplot() + 
  geom_boxplot(data = cmip_ext, aes(x = model, y = precip95_ratio)) + 
  facet_wrap(ssp~future) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
# model disagreement in direction


# Join era5to cmip data for projections
ext_join <- cmip_ext %>%
  full_join(era5_extprecip, by = c('x', 'y')) %>%
  mutate(precip95_proj = mean_precip95_era5 * precip95_ratio) %>%
  group_by(x, y, future, ssp) %>%
  summarize(mean_precip95_proj = mean(precip95_proj), 
            mean_precip95_ratio = mean(precip95_ratio)) %>%
  filter(!is.na(mean_precip95_proj))

# Bind ERA5 for all time periods
era5_bind <- era5_extprecip %>%
  rename(mean_precip95_proj = mean_precip95_era5) %>%
  mutate(future = 2010)
ext_bind <- ext_join %>%
  bind_rows(era5_bind) %>%
  mutate(future = factor(future, levels = c(2010, 2035, 2050)))

# Maps
ggsave(here('Figures/ExtremePrecipDaysRatioMap.png'), height = 6, width = 6, units = 'in',
       ggplot() + 
         geom_raster(data = ext_join, aes(x = x, y = y , fill = mean_precip95_ratio)) + 
         facet_wrap(ssp~future) + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
         scale_fill_continuous_diverging(pal = 'vik', rev = TRUE, mid = 1) + 
         labs(fill = "Future:Historic Ratio \nDays Above Historic \n95th Percentile Daily \nPrecipitation") + 
         theme_bw()
       )

ggsave(here('Figures/ExtremePrecipDaysProjMap.png'), height = 6, width = 6, units = 'in',
       ggplot() + 
         geom_raster(data = ext_bind, aes(x = x, y = y, fill = mean_precip95_proj)) + 
         facet_wrap(ssp~future, ncol = 2) + 
         scale_fill_continuous_sequential(pal = 'blues2') + 
         geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') + 
         labs(x = "", y = "", fill = '# of Days Above \nHistoric 95th \nPercentile Daily \nPrecipitation') + 
         theme_bw()
       )


ext_lab <- cmip_ext %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  group_by(Zone, future, ssp, model) %>%
  filter(!is.na(ssp)) %>%
  filter(COUNTRY == 'Colombia') %>%
  summarize(mean_precip95_ratio = mean(precip95_ratio)) %>%
  group_by(Zone, future, ssp) %>%
  summarize(med_precip95_ratio = median(mean_precip95_ratio),
            lwr_precip95_ratio = quantile(mean_precip95_ratio, 0.025), 
            upr_precip95_ratio = quantile(mean_precip95_ratio, 0.975))  %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>%
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", #creating levels for grouping categories
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), 
         future = factor(future, levels = c(2035, 2050))) 

ggsave(here("Figures/ExtremePrecip_ClassRatio.png"), height = 6, width = 12, units = 'in',
       ggplot() + 
         geom_hline(yintercept = 1, color = 'black', lwd = 0.3) + 
         geom_point(data = ext_lab, aes(x = Zone, y = med_precip95_ratio,
                                        color = future, shape = ssp), 
                    stat = 'identity', position = position_dodge(.9), size = 2) + 
         geom_errorbar(data = ext_lab, aes(x = Zone, ymin = lwr_precip95_ratio,
                                           ymax = upr_precip95_ratio,
                                           color = future, group = future_ssp), 
                       position = position_dodge(), alpha = 0.3)+
         scale_color_manual(values = c('#1d74b9','#ecb67b')) +
         geom_vline(aes(xintercept = c(3.5, 7.5, 12.5)),color = 'black', lwd = 0.3) + 
         labs(x = "Class", y = "Future:Historic Ratio of Days Above Historic 95th \nPercentile Daily Precipitation", fill = "Period | SSP") +
         theme_classic() + 
         theme(axis.text.x = element_text(angle = 30, hjust =.9, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
       )


ext_lab_pchange <- cmip_ext %>%
  mutate(pchange = (precip95_ratio -1) * 100) %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(COUNTRY == 'Colombia') %>%
  group_by(Zone, future, ssp, model) %>%
  filter(!is.na(ssp)) %>%
  summarize(mean_pchange = mean(pchange)) %>%
  group_by(Zone, future, ssp) %>%
  summarize(med_pchange = median(mean_pchange),
            lwr_pchange = quantile(mean_pchange, 0.025), 
            upr_pchange = quantile(mean_pchange, 0.975))  %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>%
  mutate(future_ssp = factor(future_ssp, levels = c("2035|245", "2035|585", 
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(245, 585)), 
         future = factor(future, levels = c(2035, 2050)))  

ggsave(here("Figures/ExtremePrecip_Change Graph.png"), height = 6, width = 12, units = 'in',
       ggplot() + 
         geom_point(data = ext_lab_pchange, aes(x = Zone, y = med_pchange, 
                                                color = future, shape = ssp), 
                    stat = 'identity', position = position_dodge(.9), size = 2) + 
         geom_errorbar(data = ext_lab_pchange, aes(x = Zone, ymin = lwr_pchange, ymax = upr_pchange,
                                                   color = future, group = future_ssp), 
                       position = position_dodge(), alpha = 0.3)+
         scale_color_manual(values = c('#1d74b9','#ecb67b')) +
         geom_vline(aes(xintercept = c(1.5, 2.5)),color = 'black', lwd = 0.3) + 
         labs(x = "class", y = "Percent Change in Number of Days \nReaching Historic Wettest Days", fill = "Period | SSP") +
         theme_classic() + 
         theme(axis.text.x = element_text(angle = 30, hjust =.9, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)
       


ext_lab_proj <- cmip_ext %>%
  full_join(era5_extprecip, by = c('x', 'y')) %>%
  mutate(precip95_proj = mean_precip95_era5 * precip95_ratio) %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(COUNTRY == 'Colombia') %>%
  group_by(Zone, future, ssp, model) %>%
  filter(!is.na(ssp), !is.na(mean_precip95_era5)) %>%
  summarize(mean_proj = mean(precip95_proj)) %>%
  group_by(Zone, future, ssp) %>%
  summarize(med_proj = median(mean_proj),
            lwr_proj = quantile(mean_proj, 0.025), 
            upr_proj = quantile(mean_proj, 0.975))

# Bind ERA5 for all time periods
era5_bind <- era5_extprecip %>%
  full_join(cat.var, by = c('x', 'y')) %>%
  filter(COUNTRY == 'Colombia') %>%
  filter(!is.na(Zone))%>%
  filter(!is.na(mean_precip95_era5))%>%
  group_by(Zone) %>%
  summarize(med_proj = mean(mean_precip95_era5)) %>%
  mutate(future = 2010, ssp = 0)
ext_bind <- ext_lab_proj %>%
  bind_rows(era5_bind) %>%
  mutate(future_ssp = paste(future, ssp, sep = "|")) %>%
  mutate(future_ssp = factor(future_ssp, levels = c("2010|0", "2035|245", "2035|585", 
                                                    "2050|245", "2050|585"))) %>%
  mutate(ssp = factor(ssp, levels = c(0, 245, 585)), 
         future = factor(future, levels = c(2010, 2035, 2050)))


ggsave(here("Figures/ExtremePrecipDaysProjectionsGraph.png"), height = 6, width = 12, units = 'in',
       ggplot() + 
         geom_point(data = ext_bind, 
                    aes(x = Zone, y = med_proj, color = future, shape = ssp), 
                    stat = 'identity', position = position_dodge(.9), size = 3) + 
         geom_errorbar(data = ext_bind, aes(x = Zone, ymin = lwr_proj, ymax = upr_proj,
                                            color = future, group = future_ssp), 
                       position = position_dodge(), alpha = 0.7, lwd = 0.3)+
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) +
         geom_vline(aes(xintercept = c(1.5, 2.5)),color = 'black', lwd = 0.3) + 
         labs(x = "class", y = "Number of Days \nReaching Historic Wettest Days", color = "Period") +
         theme_classic() + 
         theme(axis.text.x = element_text(angle = 30, hjust =.9, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
       )


ggsave(here("Figures/ExtremeprecipDaysProjectionsGraph_ssp585.png"), height = 6, width = 12, units = 'in',
       ggplot() + 
         geom_point(data = ext_bind[ext_bind$ssp != 245,], 
                    aes(x = Zone, y = med_proj, color = future), 
                    stat = 'identity', position = position_dodge(.9), size = 3) + 
         geom_errorbar(data = ext_bind[ext_bind$ssp != 245,], 
                       aes(x = Zone, ymin = lwr_proj, ymax = upr_proj, color = future), 
                       alpha = 0.7, lwd = 0.3, position = position_dodge())+
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) +
         geom_vline(aes(xintercept = c(1.5, 2.5)),color = 'black', lwd = 0.75) + 
         labs(x = "class", y = "Number of Days Reaching \nHistoric Wettest Days", color = "Period") +
         theme_classic() + 
         theme(axis.text.x = element_text(angle = 30, hjust =.9, vjust = 1), 
               panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'), 
               panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent'))
       )
