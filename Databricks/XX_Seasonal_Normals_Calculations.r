# Databricks notebook source
# MAGIC %md
# MAGIC # SEASONAL MINIMUM & MAXIMUM TEMPERATURES + SEASONAL PRECIPITATION

# COMMAND ----------

# MAGIC %md
# MAGIC #BASIC INFORMATION
# MAGIC This script calculates seasonal normals (aka long-term average climatology) over a 20-year timespan for daily ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily temperature and precipitation data in tabular format (from notebook 01_CMIP_DailyData_GoldTable )
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 normals table (normals_era5_historic); 
# MAGIC <br>--x, y, season, era5_seasonal_max_temp (C), era5_seasonal_min_temp (C), era5_mean_seasonal_precip(mm)
# MAGIC - CMIP6 normals table (normals_cmip); 
# MAGIC <br>--x ,y model, ssp, season, future_seasonal_max_temp (C), future, hist_seasonal_max_temp (C), future_seasonal_min_temp (C), hist_seasonal_min_temp(C), cmip_seasonal_maxtemp_diff(C), cmip_seasonal_mintemp_diff (C0) future_seasonal_precip (mm), future_cv_season_precip, hist_seasonal_precip (mm), hist_cv_season_precip, cmip_seasonal_precip_ratio
# MAGIC
# MAGIC **Last Updated: February 3, 2025** <br> Created and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # NOTEBOOK SETUP

# COMMAND ----------

# Install packages, load libraries, and start a sparklyr spark session
install.packages('dplyr')
install.packages('sparklyr')
library(dplyr)
library(sparklyr)
library(dbplyr)
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE NOTEBOOK VARIABLES

# COMMAND ----------

## DEFINE VARIABLES TO USE THROUGHOUT SCRIPT
project.number = "XX"
roi = "XX"

# CURRENTLY SET UP TO SPLIT YEAR INTO 2 CATEGORIES (E.G., WET AND DRY), CAN SET UP TO HAVE A THIRD CATEGORY WITH A NESTED IFELSE STATEMENT. UNCOMMENT 2 LAST VARIABLES IF USING THREE CATEGORIES
season_months = c(X:X) #for example, the wet season is june - november so i would put c(6:11)
season_cat1 = "CAT" #for the months above, what is the category (e.g. 'wet')
season_cat2 = "CAT" #for the months not included above what is the category (e.g., 'dry')
#season_months2 = c(X:X) #monthy that align with cat2
#season_cat3 = "CAT" # usually 'other'


# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5 Seasonal Normals Calculations
# MAGIC - Mean seasonal precipitation
# MAGIC - Mean seasonal max temperature
# MAGIC - Mean seasonal min temperature

# COMMAND ----------

# Load in Daily ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))

# COMMAND ----------

# Create a year and a month column and categorize months
# Currently set up to have 2 categories span the entire 12 months, uncomment the 2 commented lines and comment the first line of the mutate code
daily_sum <- era5_daily %>%
  dplyr::mutate(season = ifelse(month %in% season_months, season_cat1, season_cat2), #comment this if 3 categories
                #season = ifelse(month %in% season_months, season_cat1, 
                #         ifelse(month %in% season_months2, season_cat2, season_cat3)),
                season_year = ifelse(month == 12, year+1, year)) # create a year to include december in the next year unless it is your cut-off (which is uncommon)

# COMMAND ----------

# Calculate a seasonal summary
seasonal_summary <- daily_sum %>% 
  dplyr::group_by(x, y, season_year, season) %>%
  dplyr::summarize(mean_max_temp = mean(max_temp), 
                   mean_min_temp = mean(min_temp),
                   sum_precip = sum(precip))

# COMMAND ----------

# Calculate normals on a seasonal timescale
historic_normals_2010<- seasonal_summary %>% 
  filter(season_year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y, season) %>%
  dplyr::summarize(era5_seasonal_max_temp =  mean(mean_max_temp),
                   era5_seasonal_min_temp =  mean(mean_min_temp), 
                   era5_mean_seasonal_precip = mean(sum_precip)) %>%
  dplyr::mutate(future=2010)

historic_normals_1985<- seasonal_summary %>% 
  filter(season_year %in% c(1975:1995)) %>%
  dplyr::group_by(x, y, season) %>%
  dplyr::summarize(era5_seasonal_max_temp =  mean(mean_max_temp),
                   era5_seasonal_min_temp =  mean(mean_min_temp), 
                   era5_mean_seasonal_precip = mean(sum_precip))%>%
  dplyr::mutate(future=1985)

  historic_normals <- sdf_bind_rows(historic_normals_2010, historic_normals_1985)

# COMMAND ----------

# Save ERA5 seasonal normals
table.name = paste("projects.", project.number, "_", roi, ".seasonal_normals_era5_historic", sep = "")
spark_write_table(historic_normals,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

# MAGIC %md
# MAGIC #CMIP Seasonal Future

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP Future Seasonal Maximum Temperature

# COMMAND ----------

# Pull in CMIP maximum temperature data
future <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi,'_cmip_future', sep = "")))

# COMMAND ----------

# Create a year and a month column and categorize months
# Currently set up to have 2 categories span the entire 12 months, uncomment the 2 commented lines and comment the first line of the mutate code
future <- future %>%
  dplyr::mutate(year = year(time), month = month(time)) %>%
  dplyr::mutate(season = ifelse(month %in% season_months, season_cat1, season_cat2), #comment this if 3 categories
                #season = ifelse(month %in% season_months, season_cat1, 
                #         ifelse(month %in% season_months2, season_cat2, season_cat3)),
                season_year = ifelse(month == 12, year+1, year)) # create a year to include december in the next year unless it is your cut-off (which is uncommon)

# COMMAND ----------

# MAGIC %md
# MAGIC This is calculating normals for 2035 and 2050 - update to reflect years needed for the project

# COMMAND ----------

# Calculate seasonal normals for maximum temperatue for two future time periods
future_normals_2035 <- future %>% 
  dplyr::group_by(x, y, season_year, model, ssp, season) %>%
  dplyr::summarize(mean_max_temp = mean(max_temp),
                   mean_min_temp = mean(min_temp),
                   season_precip = sum(precip)) %>%
  dplyr::filter(season_year %in% c(2025:2045)) %>%
  dplyr::group_by(x, y, model, ssp, season) %>%
  dplyr::summarize(future_seasonal_max_temp = mean(mean_max_temp),
                   future_seasonal_min_temp = mean(mean_min_temp),
                   future_seasonal_precip = mean(season_precip), 
                   future_cv_season_precip = sd(season_precip)/mean(season_precip)) %>%
  dplyr::mutate(future = 2035)

future_normals_2060 <-future %>% 
  dplyr::group_by(x, y, season_year, model, ssp, season) %>%
  dplyr::summarize(mean_max_temp = mean(max_temp),
                   mean_min_temp = mean(min_temp),
                   season_precip = sum(precip)) %>%
  dplyr::filter(season_year %in% c(2050:2070)) %>%
  dplyr::group_by(x, y, model, ssp, season) %>%
  dplyr::summarize(future_seasonal_max_temp = mean(mean_max_temp),
                   future_seasonal_min_temp = mean(mean_min_temp),
                   future_seasonal_precip = mean(season_precip), 
                   future_cv_season_precip = sd(season_precip)/mean(season_precip))%>%
  dplyr::mutate(future = 2060)
# Bind two time periods together
future_normals <- sdf_bind_rows(future_normals_2035, future_normals_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP Historic Max Seasonal Temperture

# COMMAND ----------

# Pull in historic CMIP max temperature data
max_temp_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_historical', sep = "")))

# Create a year and a month column and categorize months
# Currently set up to have 2 categories span the entire 12 months, uncomment the 2 commented lines and comment the first line of the mutate code
hist <- max_temp_hist %>%
  dplyr::mutate(year = year(time), month = month(time)) %>%
  dplyr::mutate(season = ifelse(month %in% season_months, season_cat1, season_cat2), #comment this if 3 categories
                #season = ifelse(month %in% season_months, season_cat1, 
                #         ifelse(month %in% season_months2, season_cat2, season_cat3)),
                season_year = ifelse(month == 12, year+1, year)) # create a year to include december in the next year unless it is your cut-off (which is uncommon)

# Calculate max temp normals over the time period
historic_normals <- hist %>% 
  dplyr::group_by(x, y, season_year, season, model) %>%
  dplyr::summarize(mean_max_temp = mean(max_temp),
                   mean_min_temp = mean(min_temp),
                   season_precip = sum(precip)) %>%
  dplyr::filter(season_year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y, model, season) %>%
  dplyr::summarize(hist_seasonal_max_temp = mean(mean_max_temp),
                   hist_seasonal_min_temp = mean(mean_min_temp),
                   hist_seasonal_precip = mean(season_precip), 
                   hist_cv_season_precip = sd(season_precip)/mean(season_precip))

# COMMAND ----------

norm_join <- future_normals %>%
  dplyr::left_join(historic_normals, by = c("x", "y", "model", "season")) %>%
  dplyr::mutate(cmip_seasonal_maxtemp_diff = future_seasonal_max_temp - hist_seasonal_max_temp, 
                cmip_seasonal_mintemp_diff = future_seasonal_min_temp - hist_seasonal_min_temp,
                cmip_seasonal_precip_ratio = future_seasonal_precip/hist_seasonal_precip)

# COMMAND ----------

# Save table
table.name1 = paste("projects.", project.number, "_", roi, ".seasonal_normals_cmip", sep = "")
spark_write_table(norm_join,
                 name = table.name1,
                 mode = "overwrite", mergeSchema = "true")
