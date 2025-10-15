
#SOURCE SCRIPT ------------------------------
# Fill in variables and run to generate standard outputs
# Note: comment out any analyses you wish to skip in the "#Source Templates" section

# Load necessary libraries -------------
library(here)
library(sparklyr)
library(dplyr)
library(dbplyr)
library(ggplot2)
library(colorspace)
library(tidyterra)
library(terra)
library(ggpubr)
library(tidyr)
library(stringr)
library(lubridate)
library(modelsummary)
source(here('R/Functions.R'))

# create a spark connection -----------
sc <- spark_connect(
  cluster_id = Sys.getenv("DATABRICKS_CLUSTER_ID"),
  method = "databricks_connect"
)

#Define color palettes 
temp_colors_discrete = c("#f95d6a","#f95d6a","#ff9331","#dda572","#d3729e","#b73074")
precip_colors_discrete = c("#2c7fb8","#2c7fb8","#73d5d8","#5ba3ab","#00cc66","#58996a")

#Define futures and ssp's
futures = data.frame(Time = c('1985', '2010', '2035', '2035', '2060', '2060'), ssp = c('0', '0', '245','585', '245','585'))

# Define project variables -----------------------------
project.folder= '[FILL THIS IN]'

cat.var.table.name <- '[FILL THIS IN]' # example: 'jordan_countries_kz'
category_name = '[FILL THIS IN]' # example: 'kz'
category_name2 = NA
cat.no = 1 #the number of categories in your category table, if you have two categories multiply them together
category_names <- c(category_name, category_name2)
category_names <- category_names[!sapply(category_names, is.na)] 

cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table.name)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

shapefile <- vect(here("Datasets/shapefiles/[FILL THIS IN].shp"))
shapefile_proj <- project(shapefile,"EPSG:4326")

# Source templates & define variables --------------------

# GREEN Templates ------------------------------------------------------------
source(here("R/AnnualNormals.R"))
source(here("R/HistoricalScatter.R"))
source(here("R/SeasonalNormals.R"))
source(here("R/MonthlyNormals.R"))

#Yellow Template specific variables: -------------------------------------------------

## TemperatureThresholds
threshold = [FILL THIS IN]
# example: threshold = 27
temperature_metric = '[FILL THIS IN]'
# example: temperature_metric = 'max_temp', choose from 'max_temp','min_temp', and 'mean_temp'

## ConsecutiveDryDays
## Set CDD Run Length 
run.length.cdd = [FILL THIS IN]

## Heatwaves
## Set hw Run Length 
run.length.hw = [FILL THIS IN]

## HotDryStreaks
## Set hd Run Length 
run.length.hd = [FILL THIS IN]
thresh = [TRUE or FALSE] #True if threshold false if percentile


# YELLOW Templates --------------------------------------------------------------
source(here("R/PrecipitationVariability.R"))
source(here("R/TemperatureThresholds.R"))
source(here("R/ConsecutiveDryDays_Template.R"))
source(here("R/Heatwaves_Template.R"))
source(here("R/HotDryStreaks_Template.R"))
source(here("R/PrecipitationIrregularityMetrics_Template.R"))

#Red Template specific variables: -------------------------------------------------

## ColdWetDays 
# Define winter, identify the months you'd like to evaluate
winter_months <- c([FILL THIS IN])  # example, to define winter as November to March: winter_months <- c(11,12,1,2,3)

## ConsecutiveDryMonths <- does not require a shapefile input
minimum_streak = [FILL THIS IN] # <- what is the minimum streak you want to include? 6 months? example: minimum_streak = 6

# PrecipitationThresholds
precip.thresh = '[FILL THIS IN]'
# example precip.thresh = '15' if 15mm cutoff

#NMME_precip
start_month = [FILL THIS IN]
# example start_month = 4 for april
end_month = [FILL THIS IN]
#example end_month = 9 for a 9 month anomaly

# RED Templates -------------------------------------------------------------------
source(here("R/ColdWetDays.R"))
source(here("R/95thPercentileMaxTemp_Template.R"))
source(here("R/95thPercentilePrecipDayCount_Template.R"))
source(here("R/ConsecutiveDryMonths_Template.R"))
source(here("R/MeanWetDayVolume_Template.R"))
source(here("R/Precipitation_Threshold_Template.R"))
source(here("R/MOGWAI_Extents.R"))
source(here("R/NMME_precip.R"))

