#Templates
#ERA5 Time Series Scatter
#Last Updated October 4, 2024

##This script generates a scatter plot of historical mean annual temperature and total annual precip
#uses a linear model to analyze the trend over time 

#Inputs: 
# ERA5 annual summaries from 1990 to 2023 in tabular format 
# from notebook XX_ERA5_Annual_Summary_Calculations

#Outputs: 
# scatter plots of mean annual temperature and total annual precipitation over the historical record 

#Project Specific Notes:
#

# Session Initialization -----------------------------------------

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

project.folder=[INSERT PROJECT FOLDER HERE]
# example: project.folder='17_maldives'

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_MAT <- tbl(sc, in_catalog('projects', project.folder, 'meantemp_annualsummary_era5'))
era5_TAP <- tbl(sc, in_catalog('projects', project.folder, 'precip_annualtotals_era5'))

# Collect data into R Session
era5_MAT <- collect(era5_MAT)
era5_TAP  <- collect(era5_TAP )

cat.var <- tbl(sc, in_catalog('projects', project.folder,'jordan_countries_kz'))
cat.var <- collect(cat.var)


# Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
#skip this step if you don't have a categorical variable
era5_MAT <- era5_MAT %>%
  left_join(cat.var, by=c("x","y"))

era5_TAP <- era5_TAP%>%
  left_join(cat.var, by=c("x","y"))

# Linear Model Visualizations: Historical Trends  ---------------------------------

#### Data Aggregation -----
MAT_means <- era5_MAT %>%
  group_by(year, INSERT YOUR CATEGORICAL VARIABLES) %>% # example: group_by(year, Country, climate_zo) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLES)) %>% # example: filter(!is.na(Country)) %>%
  summarize(MAT=mean(meanannualtemp))

TAP_means <- era5_TAP %>%
  group_by(year, INSERT YOUR CATEGORICAL VARIABLES) %>% # example: group_by(year, Country, climate_zo) %>%
  filter(!is.na(INSERT YOUR CATEGORICAL VARIABLES)) %>% # example: filter(!is.na(Country)) %>%
  summarize(TAP=mean(annual_precip))

#### TEMPERATURE -----
#plot the data with the linear model

ggsave(here('Figures/MeanAnnualHistoricalScatterbyClass.png'), height = 6, width =7, units = 'in',
       ggplot(MAT_means, aes(x=year, y=MAT, color=INSERT YOUR CATEGORICAL VARIABLES))+ #example: aes(x=year, y=MAT, color=climate_zo)
         geom_point()+
         theme_classic()+
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(x = 'Year', y = 'Mean Annual Temperature (C)', color = 'Koppen Zone') + 
         facet_wrap(~INSERT YOUR CATEGORICAL VARIABLES)+ # example: facet_wrap(~Country)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))+
         geom_smooth(method=lm, se=TRUE)
)


#use linear model to examine trends
lmTemp = lm(MAT~year+INSERT YOUR CATEGORICAL VARIABLES, data = MAT_means) #Create the linear regression
  #example: lm(MAT~year+Country+climate_zo, data = MAT_means)
summary(lmTemp) 
#all trends significant

#Table output with mean annual temp over the whole time period for each country and climate zone combo
MeanAnnualTemp <- MAT_means %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLES) %>% #example:group_by(Country, climate_zo)
  summarize(MAT= mean(MAT))

#### PRECIPITATION -----

#plot the data with the linear model
ggsave(here('Figures/TotalAnnualPrecipHistoricalScatterbyClass.png'), height = 6, width =7, units = 'in',
       ggplot(TAP_means, aes(x=year, y=TAP, color=INSERT YOUR CATEGORICAL VARIABLES))+ #example: aes(x=year, y=MAT, color=climate_zo)
         geom_point()+
         theme_classic()+
         scale_color_manual(values = c('#1d74b9', '#08bad6', '#ecb67b')) + 
         labs(x = 'Year', y = 'Total Annual Precip (mm)', color = 'Koppen Zone') + 
         facet_wrap(~INSERT YOUR CATEGORICAL VARIABLES)+ # example: facet_wrap(~Country)
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))+
         geom_smooth(method=lm, se=TRUE)
)


#use linear model to examine trends
lmPrecip = lm(TAP~year+INSERT YOUR CATEGORICAL VARIABLES, data = TAP_means) #Create the linear regression
#example: lm(TAP~year+Country+climate_zo, data = TAP_means)
summary(lmPrecip) 
#significant results

#Table output with mean annual PRECIP over the whole time period for each country and climate zone combo
MeanAnnualPrecip <- TAP_means %>%
  group_by(INSERT YOUR CATEGORICAL VARIABLES) %>% #example:group_by(Country, climate_zo)
  summarize(TAP= mean(TAP))
