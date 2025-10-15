#Templates
#Monthly Historic Temperature and Precipitation Summary
#Last Updated October 16, 2024

#This script plots generates boxplots of historic monthly average temperature and precipitation

#Inputs: 
# ERA5 monthly mean temperature from 1990 to 2023 in tabular format 
# ERA5 monthly total precipitation from 1990 to 2023 in tabular format  
# both from notebook XX_ERA5_Monthly_Summary_Calculations

#Outputs: 
# boxplots of monthly temperature and total monthly precipitation 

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

# Create a Spark Connection
sc <- spark_connect(
  cluster_id = Sys.getenv("DATABRICKS_CLUSTER_ID"),
  method = "databricks_connect"
)

project.folder='22_jordan'
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
era5_monthlytemps <- tbl(sc, in_catalog('projects', project.folder, 'meantemp_monthlysummary_era5'))
era5_monthlyprecip <- tbl(sc, in_catalog('projects', project.folder, 'precip_monthlysummary_era5'))

# Collect data into R Session
era5_monthlytemps <- collect(era5_monthlytemps)
era5_monthlyprecip <- collect(era5_monthlyprecip)

cat.var <- tbl(sc, in_catalog('projects', project.folder,'jordan_countries_kz'))
cat.var <- collect(cat.var)


# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable
monthlyprecip <- era5_monthlyprecip %>%
  left_join(cat.var, by=c("x","y")) 

monthlytemp <- era5_monthlytemps %>%
  left_join(cat.var, by=c("x","y")) 

monthlyprecip_agg <- monthlyprecip %>%
  group_by(year, month, INSERT YOUR CATEGORICAL VARIABLE) %>% #example: group_by(year, month, climate_zo) %>%
  summarise(Precip_mm=mean(monthly_precip))

monthlytemp_agg <- monthlytemp %>%
  group_by(year, month, INSERT YOUR CATEGORICAL VARIABLE) %>% #example: group_by(year, month, climate_zo) %>%
  summarise(MeanTemp=mean(monthly_meantemp))

# Graph Visualizations: Boxplots of Monthly Normals   ---------------------------------
ggsave(here('Figures/ERA5MonthlyPrecipClass.png'), height = 6, width =12, units = 'in',
       ggplot()+
         geom_boxplot(data=monthlyprecip_agg, aes(x=as.factor(month), y=Precip_mm, fill=INSERT YOUR CATEGORICAL VARIABLE))+  #example: fill = climate_zo
         scale_fill_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(y = 'Total Monthly Precip', x = 'month', fill = 'Koppen') + 
         theme_bw() +
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)

ggsave(here('Figures/ERA5MonthlyTempClass.png'), height = 6, width =12, units = 'in',
       ggplot()+
         geom_boxplot(data=monthlytemp_agg, aes(x=as.factor(month), y=MeanTemp, fill=INSERT YOUR CATEGORICAL VARIABLE))+  #example: fill = climate_zo
         scale_fill_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(y = 'Mean Monthly Temperature', x = 'month', fill = 'Koppen Zones') + 
         theme_bw() +
         theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))
)

