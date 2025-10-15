#Templates
#Monthly Temperature and Precipitation Summary
#Last Updated August 15, 2024

#This script plots generates boxplots of historic monthly average temperature and precipitation

#Inputs: 
# ERA5 monthly mean temperature from 1990 to 2023 in tabular format 
# ERA5 monthly total precipitation from 1990 to 2023 in tabular format  
# both from notebook XX_ERA5_Monthly_Summary_Calculations

#Outputs: 
# boxplots of monthly temperature and total monthly precipitation 

#Project Specific Notes:
#


### NORMALS ####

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

project.folder='16_afghan_illicit_agriculture'

# Pull in data from Databricks
era5_monthlytemps <- tbl(sc, in_catalog('projects', project.folder, 'meantemp_monthlysummary_era5'))
era5_monthlyprecip <- tbl(sc, in_catalog('projects', project.folder, 'precip_monthlysummary_era5'))


# Collect data into R Session
era5_monthlytemps <- collect(era5_monthlytemps)
era5_monthlyprecip <- collect(era5_monthlyprecip)

KZ <- tbl(sc, in_catalog('projects', project.folder,'koppen_zones'))
KZ <- collect(KZ)

monthlyprecip_KZ <- era5_monthlyprecip %>%
  left_join(KZ, by=c("x","y"))

monthlytemp_KZ <- era5_monthlytemps %>%
  left_join(KZ, by=c("x","y"))

monthlyprecip_agg <- monthlyprecip_KZ %>%
  group_by(year, month,Koppen_Zones) %>%
  summarise(Precip_mm=mean(monthly_precip))

monthlytemp_agg <- monthlytemp_KZ %>%
  group_by(year, month,Koppen_Zones) %>%
  summarise(MeanTemp=mean(monthly_meantemp))

ggplot()+
  geom_boxplot(data=monthlyprecip_agg, aes(x=as.factor(month), y=Precip_mm, fill=Koppen_Zones))+
  scale_fill_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
  labs(y = 'Total Monthly Precip', x = 'month', fill = 'Koppen') + 
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))

ggplot()+
  geom_boxplot(data=monthlytemp_agg, aes(x=as.factor(month), y=MeanTemp, fill=Koppen_Zones))+
  scale_fill_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
  labs(y = 'Mean Monthly Temperature', x = 'month', fill = 'Koppen Zones') + 
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))


