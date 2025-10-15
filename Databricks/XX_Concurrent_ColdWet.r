# Databricks notebook source
# MAGIC %md
# MAGIC ## BASIC INFORMATION
# MAGIC This script calculates the ratio of days where snow could fall to the number of days with precipitation on a monthly time step for daily ERA5 data and daily NEX-GDDP CMIP6 future and historic data. 
# MAGIC
# MAGIC Cold days are defined as days where the minimum temp is below 0C and wet days are defined as those with more than 1 mm of rain.'
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable);
# MAGIC - NEX_GDDP CMIP6 daily average, maximum, and minimum temperature and precipitation data in tabular format (from notebook 
# MAGIC 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs:
# MAGIC - ERA5 table (snowdays_era5); 
# MAGIC - - x, y, month, snowdays, wet days
# MAGIC - CMIP table (snowdays_cmip); 
# MAGIC - - x, y, month, model, ssp, future, snowdays (future, historic, and difference), wet days(future, historic, and difference)
# MAGIC
# MAGIC
# MAGIC **Last Updated: February 4, 2024**
# MAGIC <br> Created and maintained by E. Menzies Pluer

# COMMAND ----------

# install & load packages
install.packages('dplyr')
install.packages('sparklyr')

# Load Libraries
library(dplyr)
library(sparklyr)
library(dbplyr)

# create spark connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE NOTEBOOK VARIABLES

# COMMAND ----------

#Set variables to be used throughout the notebook
project.number = "XX"
roi = "YY"

# COMMAND ----------

# MAGIC %md
# MAGIC ## ERA5 Calculations
# MAGIC

# COMMAND ----------

# Load in Monthly ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))

# COMMAND ----------

# identify days below freezing (min temp less than or equal to 0C) and days with precip greater than 1mm, identify days where both conditions are met
era5_coldwet <- era5_daily %>%
  dplyr::mutate(below_freeze = ifelse(min_temp < 0, 1, 0), 
                wet_day = ifelse(precip >=1, 1, 0)) %>%
  dplyr::mutate(cold_wet = ifelse(below_freeze ==1 & wet_day ==1, 1, 0))

# COMMAND ----------

#summarize to a monthly time step and calculate a ratio between snow days and wet days
era5_bymonth <- era5_coldwet %>%
  dplyr::group_by(x,y,month,year) %>%
  dplyr::summarize(snow_days = sum(cold_wet), 
                    wet_days = sum(wet_day)) 

# COMMAND ----------

# Aggregate over time period
era5_snow_2010 <- era5_bymonth %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y, month) %>%
  summarize(mean_snowdays_era5 = mean(snow_days),
            mean_wetdays_era5 = mean(wet_days)) %>%
  mutate(future = 2010)

era5_snow_1985 <- era5_bymonth %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(x, y, month) %>%
  summarize(mean_snowdays_era5 = mean(snow_days),
            mean_wetdays_era5 = mean(wet_days)) %>%
  mutate(future = 1985)

# Bind two time periods together
era5_snow_df <- sdf_bind_rows(era5_snow_2010, era5_snow_1985)

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".snowdays_era5", sep = "")
spark_write_table(era5_snow_df,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP Historic Calculations

# COMMAND ----------

# Load in CMIP historical data
cmip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_historical', sep = "")))

# Filter to correct time period
cmip_hist <- cmip_hist %>%
  dplyr::filter(year %in% c(2000:2020))

# identify days below freezing (min temp less than or equal to 0C) and days with precip greater than 1mm, identify days where both conditions are met
cmip_hist_coldwet <- cmip_hist %>%
  dplyr::mutate(below_freeze = ifelse(min_temp < 0, 1, 0), 
                wet_day = ifelse(precip >=1, 1, 0)) %>%
  dplyr::mutate(cold_wet = ifelse(below_freeze ==1 & wet_day ==1, 1, 0))

# COMMAND ----------

#summarize to a monthly time step and calculate a ratio between snow days and wet days
cmip_hist_bymonth <- cmip_hist_coldwet %>%
  dplyr::group_by(x,y,month,year, model) %>%
  dplyr::summarize(snow_days = sum(cold_wet), 
                    wet_days = sum(wet_day)) %>%
  dplyr::mutate(future = 2010, ssp = 0)

# COMMAND ----------

# Aggregate over time period
hist_snow_df <- cmip_hist_bymonth %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y, month, model) %>%
  summarize(mean_snowdays_hist = mean(snow_days),
            mean_wetdays_hist = mean(wet_days))

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP Future Calculations

# COMMAND ----------

# Load in CMIP future data
cmip_future <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_future', sep = "")))


# identify days below freezing (min temp less than or equal to 0C) and days with precip greater than 1mm, identify days where both conditions are met
cmip_future_bind <- cmip_future %>%
  dplyr::mutate(below_freeze = ifelse(min_temp < 0, 1, 0), 
                wet_day = ifelse(precip >=1, 1, 0)) %>%
  dplyr::mutate(cold_wet = ifelse(below_freeze ==1 & wet_day ==1, 1, 0))

# COMMAND ----------

#summarize to a monthly time step and calculate a ratio between snow days and wet days
cmip_future_bymonth <- cmip_future_bind %>%
  dplyr::group_by(x,y,month,year, model, ssp) %>%
  dplyr::summarize(snow_days = sum(cold_wet), 
                    wet_days = sum(wet_day))

# COMMAND ----------

# Aggregated over time periods
fut_snow_2035 <- cmip_future_bymonth %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(x, y, month, model, ssp) %>%
  summarize(mean_snowdays = mean(snow_days),
            mean_wetdays = mean(wet_days)) %>%
  mutate(future = 2035)

fut_snow_2060 <- cmip_future_bymonth %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(x, y, month, model, ssp) %>%
  summarize(mean_snowdays = mean(snow_days),
            mean_wetdays = mean(wet_days)) %>%
  mutate(future = 2060)

fut_snow_df <-  sdf_bind_rows(fut_snow_2035, fut_snow_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC # JOIN HISTORIC AND FUTURE

# COMMAND ----------

# Join future and historic and calculate difference
snow_df_join <- fut_snow_df %>%
  left_join(hist_snow_df, by = c("x", "y", "month", "model")) %>%
  mutate(snowdays_diff = mean_snowdays - mean_snowdays_hist,
          wetdays_diff = mean_wetdays - mean_wetdays_hist)

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".snowdays_cmip", sep = "")
spark_write_table(snow_df_join,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")
