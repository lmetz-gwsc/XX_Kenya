# Databricks notebook source
# MAGIC %md
# MAGIC ## BASIC INFORMATION
# MAGIC This script calculates concurrent runs of dry and hot days over a 20-year timespan for daily ERA5 data and daily NEX-GDDP CMIP6 future and historic maximum temperature and precipitation data. 
# MAGIC
# MAGIC Hot days are defined as 95th percentile days of the maximum temperature and dry days are defined as those with less than 1 mm of rain.'
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily maximum temperature and precipitation data in tabular format (from notebook 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs:
# MAGIC - NOTE: count = run length, freq_xx = number of times run length occurs
# MAGIC - ERA5 table (hot_dry_era5); 
# MAGIC - - x, y, year, count, freq_era5
# MAGIC - CMIP historic table (hot_dry_cmip_hist); 
# MAGIC - - x, y, model, year, count, freq_hist
# MAGIC - CMIP6 precipitation normals table (precipitation_normals_cmip)
# MAGIC - - x, y, model, year, ssp, count, freq_fut
# MAGIC
# MAGIC **Last Updated: February 4, 2025**
# MAGIC <br> Created and maintained by K. Kimmel-Hass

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
run.length = ZZ #should be a number greater than 2. For example, week long streaks would be 7. This will be the minimum run length we keep.

# COMMAND ----------

# MAGIC %md
# MAGIC ## ERA5 Calculations
# MAGIC - Hot days defined as 95th percentile max temp

# COMMAND ----------

# Load in Monthly ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))

# COMMAND ----------

# Calculate a 95th percentile hot day
era5_thresh <- era5_daily %>% 
  filter(year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y) %>%
  dplyr::summarize(hot_thresh = quantile(max_temp, 0.95))

# COMMAND ----------

# bind threshold to daily data, categorize if max temp is above threshold, and if a dry day. create group_var
era5_bind <- era5_daily %>%
  dplyr::left_join(era5_thresh, by = c('x', 'y')) %>%
  dplyr::mutate(above_95th = ifelse(max_temp >= hot_thresh, 1, 0),
                dry_day = ifelse(precip <=1, 1, 0)) %>%
  dplyr::mutate(hot_dry = ifelse(above_95th ==1 & dry_day ==1, 1, 0)) %>%
  dplyr::mutate(group_var = paste(x, y, year, sep = "_"))

# COMMAND ----------

# Run Length Code to determine how common 95th percentile hot days concurrent with dry days are
out <- era5_bind %>%
  dplyr::group_by(x, y) %>%
  window_order(x, y, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     hot_dry != lag(hot_dry, default = first(hot_dry)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         hot_dry = first_value(hot_dry),
         x = first_value(x),
         y = first_value(y),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(hot_dry == 1, count >= run.length) %>%
  group_by(x, y, year, count) %>%
  summarise(freq_era5 = n(), .groups = 'drop')

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".hot_dry_era5", sep = "")
spark_write_table(out,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

table.name.thresh = paste("projects.", project.number, "_", roi, ".hot_dry_era5_thresh", sep = "")
spark_write_table(era5_thresh,
                 name = table.name.thresh,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

rm(out)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP Historic Calculations

# COMMAND ----------

# Load in CMIP historical max temp
cmip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_historical', sep = "")))

# Creat year, month, day columns. Filter to correct time period
cmip_2010 <- cmip_hist %>%
  dplyr::filter(year %in% c(2000:2020))

# Calculate 95th and 90th maximum temp threshold for each grid point and model
cmip_temp_thresh <- cmip_2010 %>%
  dplyr::group_by(x, y, model) %>%
  dplyr::summarize(hot_thresh = quantile(max_temp, 0.95))

# Bind temperature threshold data with temp data to categorize temps
cmip_hist_hotdry <- cmip_2010 %>%
  dplyr::left_join(cmip_temp_thresh, by = c("x", "y", "model")) %>%
  dplyr::mutate(above_95th = ifelse(max_temp >= hot_thresh, 1, 0),
                dry_day = ifelse(precip <= 1, 1, 0))%>%
  dplyr::mutate(hot_dry = ifelse(above_95th ==1 & dry_day ==1, 1, 0)) %>% #classify rows as hot and dry days
  dplyr::mutate(group_var = paste(x, y, model, year, sep = "_")) # create grouping variable

# COMMAND ----------

out <- cmip_hist_hotdry %>%
  dplyr::group_by(x, y, model) %>%
  window_order(x, y, model, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     hot_dry != lag(hot_dry, default = first(hot_dry)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         hot_dry = first_value(hot_dry),
         x = first_value(x),
         y = first_value(y),
         model = first_value(model),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(hot_dry == 1, count >=run.length) %>%
  group_by(x, y, model, year, count) %>%
  summarise(freq_hist = n(), .groups = 'drop')

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".hot_dry_cmip_hist", sep = "")
spark_write_table(out,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

rm(out)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP Future Calculations

# COMMAND ----------

# Load in CMIP future max temp
cmip_future <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_future', sep = "")))

# Bind temperature threshold data with temp data to categorize temps
cmip_future_hotdry <- cmip_future %>%
  dplyr::left_join(cmip_temp_thresh, by = c("x", "y", "model")) %>%
  dplyr::mutate(above_95th = ifelse(max_temp >= hot_thresh, 1, 0),
                 dry_day = ifelse(precip <= 1, 1, 0)) %>%
  dplyr::mutate(hot_dry = ifelse(above_95th ==1 & dry_day ==1, 1, 0)) %>% #classify rows as hot and dry days
  dplyr::mutate(group_var = paste(x, y, model, ssp, year, sep = "_")) # create grouping variable
                  

# COMMAND ----------

out <- cmip_future_hotdry %>%
  dplyr::group_by(x, y, model, ssp) %>%
  window_order(x, y, model, ssp, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     hot_dry != lag(hot_dry, default = first(hot_dry)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         hot_dry = first_value(hot_dry),
         x = first_value(x),
         y = first_value(y),
         model = first_value(model),
         ssp = first_value(ssp),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(hot_dry == 1, count >= run.length) %>%
  group_by(x, y, model, year, count, ssp) %>%
  summarise(freq_fut = n(), .groups = 'drop')

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".hot_dry_cmip", sep = "")
spark_write_table(out,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")
