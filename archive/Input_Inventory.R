#Inventory of variables in the templates
#Completed March 7, 2025 by E. Menzies Pluer


#Used in all templates:---------------------------------------------
###unless otherwise noted

project.folder= '[FILL THIS IN]'

cat.var <- tbl(sc, in_catalog('projects', project.folder,'[FILL THIS IN]')) # example: 'jordan_countries_kz'
category_name = '[FILL THIS IN]'

shapefile <- vect(here("Datasets/shapefiles/[FILL THIS IN].shp"))

#Templates with no other inputs besides the above: 
## Annual_Normals
## 95thPercentileMaxTemp
## 95thPercentilePrecipDayCount
## AnnualTempPrecip_HistoricalScatter <- this does not require a shapefile input
## MeanWetDayVolume
## MonthlyNormals
## PrecipitationIrregularityMetrics
## Precipitation Variability
## Precipitation_Threshold
## SeasonalNormals

#Template specific variables: -------------------------------------------------

## ColdWetDays 
# Define winter, identify the months you'd like to evaluate
winter_months <- c([FILL THIS IN])  # example, to define winter as November to March: winter_months <- c(11,12,1,2,3)


## ConsecutiveDryDays
## Set CDD Run Length 
run.length = [FILL THIS IN]


## ConsecutiveDryMonths <- does not require a shapefile input
minimum_streak = [FILL THIS IN] # <- what is the minimum streak you want to include? 6 months? example: minimum_streak = 6


## Heatwaves
## Set hw Run Length 
run.length = [FILL THIS IN]


## HotDryStreaks
## Set hd Run Length 
run.length = [FILL THIS IN]


## TemperatureThresholds
threshold = [FILL THIS IN]
# example: threshold = 27
temperature_metric = '[FILL THIS IN]'
# example: temperature_metric = 'max_temp', choose from 'max_temp','min_temp', and 'mean_temp'


