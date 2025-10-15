#Templates
#NMME Precipitation Anomalies
#Last Updated May 9, 2025

#This script plots precipitation anomalies from the NMME data 

#Inputs: 
# Monthly Precipitation Anomalies from 
# from notebook XX_NetCDF_to_Table_NMME
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# rasters of monthly precipitation anomalies

#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/NMME/PDF"),recursive = TRUE)
dir.create(here("Figures/NMME/Rasters"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
nmme_precip <- tbl(sc, in_catalog('projects', project.folder, '[FILL THIS IN]'))
nmme_precip <- collect(nmme_precip)

months_sequence <-  ((start_month - 1 + 0:11) %% 12) + 1
targetmonths_sequence <- ((start_month - 1 + 0:(end_month-1)) %% 12) + 1


#Process the NMME data a bit
dat_df <- nmme_precip %>%
  mutate(model = str_extract(layer, "[^_]+"))

dat_df_sub <- dat_df %>%
  filter(model == 'MME') %>%
  mutate(month= factor(month, levels = months_sequence))

#Plot precp anomaly for each month
PrecipAnomaly<-ggplot() + 
  geom_raster(data = dat_df_sub, aes(x = x, y = y, fill = Anomaly_mmpermonth)) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'gray20') +
  facet_wrap(~month)+
  theme_classic()+
  scale_fill_continuous_diverging(palette = 'Blue-Red 3', l1 = 30, l2 = 100, p1 = .9, p2 = 1.2, rev=TRUE)+
  labs(fill = 'Precipitation \nAnomaly (mm)', x = "", y = "") 

ggsave(here('Figures/NMME/PDF/PrecipAnomaly_Map.pdf'), PrecipAnomaly, height = 9, width =7, units = 'in', bg = "transparent")


#Plot total anomaly for the next 9 months
dat_df_mo <- dat_df %>%
  filter(month %in% targetmonths_sequence) %>%
  mutate(monthly_anom = anomaly_mmpermonth)

precip_anom <- dat_df_mo %>%
  group_by(x, y, model) %>%
  summarize(anom = sum(monthly_anom),
            mean = mean(monthly_anom)) %>%
  filter(model == "MME")

targetmonthAnom <- ggplot(data = precip_anom) + 
  geom_raster(aes(x = x, y = y, fill = anom)) + 
  scale_fill_continuous_diverging(pal = 'broc', rev = TRUE) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent')+
  labs(fill = paster(end_month,"-month \nanomaly (mm)", sep = ""), x='',y='')+
  theme_classic()


ggsave(here('Figures/NMME/PDF/PrecipAnomaly_targetmoMap.pdf'), targetmonthAnom, height = 9, width =7, units = 'in', bg = "transparent")


rast1 <- rast(precip_anom %>% select(x, y, anom), crs = "EPSG:4326")
writeRaster(rast1, here("Figures/NMME/Rasters/NMME_targetmonth_anomaly_mm.tif"))


### LOOK AT MODEL AGREEMENT FOR TIME PERIODS
# Aug - Sept
precip_sum <- dat_df %>%
  filter(month %in% targetmonths_sequence) %>%
  group_by(x, y, model) %>%
  summarize(total_anomaly = sum(anomaly_mmpermonth))

mod_agr <- precip_sum %>%
  mutate(pos_anom = ifelse(total_anomaly > 0, 1, 0)) %>%
  filter(model != "MME") %>%
  group_by(x, y) %>%
  summarize(pos_sum = sum(pos_anom))

mod_agr_gr <- ggplot(mod_agr)+
  geom_raster(aes(x = x , y = y, fill = pos_sum)) +
  scale_fill_continuous_diverging(pal = 'red-green', mid = 3) + 
  geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
  labs(fill = 'Model \nAgreement')+
  theme_bw()+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave(here("Figures/NMME/PDF/ModelAgreement.pdf"), mod_agr_gr)
