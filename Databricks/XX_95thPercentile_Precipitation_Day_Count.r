# Databricks notebook source
# MAGIC %md
# MAGIC ## BASIC INFORMATION
# MAGIC This script calculates the number of days that reach the past 5% of wettest days between 1990 and 2010. It counts these days for each year in the future and historic time periods with NEX-GDDP CMIP6 data and for historic time periods with ERA5 data. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily precipitation data in tabular format (from notebook 
# MAGIC 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs:
# MAGIC - ERA5: extreme_precip_days_era5
# MAGIC - - x, y, mean_precip95_era5 (count of days)
# MAGIC - CMIP6: extreme_precip_days_cmip
# MAGIC - - x, y, ssp, future, mean_precip95_fut (count of days), mean_precip95_hist (count of days), precip95_ratio
# MAGIC
# MAGIC **Last Updated: February 4, 2025**
# MAGIC <br> Created and maintained by K. Kimmel-Hass

# COMMAND ----------

# install sparklyr and dplyr to get most updated versions
install.packages('dplyr')
install.packages('sparklyr')

#LOAD LIBRARIES
library(sparklyr)
library(dplyr)
library(dbplyr)

# COMMAND ----------

# Create Spark Connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

project.number = "XX"
roi = "YYYYY"

# COMMAND ----------

# MAGIC %md
# MAGIC # Heavy Precipitation Frequency
# MAGIC - How many days in the future meet a 95th percentile daily precipitation from the past?

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP HISTORIC

# COMMAND ----------

# Load in CMIP Historic Data
cmip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi,'_cmip_historical', sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
hist_extreme <- cmip_hist %>%
  group_by(x, y, model) %>%
  filter(precip >= 1) %>% # remove dry days (days with >= 1 mm of rain)
  summarize(ext_precip_thresh = quantile(precip, 0.95))

# Join back with the daily data
# label as above 95th percentile event or not
# count by year & model for each grid cell
hist_extreme_join <- cmip_hist %>%
  left_join(hist_extreme, by = c("x", "y", "model")) %>%
  mutate(ext_event = ifelse(precip >= ext_precip_thresh, 1, 0)) %>%
  group_by(x, y, model, year) %>%
  summarize(precip_95_hist = sum(ext_event)) %>%
  filter(year %in% c(1990:2010)) %>%
  group_by(x, y, model) %>%
  summarize(mean_precip95_hist = sum(precip_95_hist)/21)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP FUTURE

# COMMAND ----------

# Load in Precipitation Data
cmip_future <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_future', sep = "")))

# COMMAND ----------

# Join back with the daily data
# label as above 95th percentile event or not
# find quantity of precip from 95th percentile events (p95)
# calculate proportional contribution of heavy rain (p95tot)
fut_extreme_join <- cmip_future %>%
  left_join(hist_extreme, by = c("x", "y", "model")) %>%
  mutate(ext_event = ifelse(precip>= ext_precip_thresh, 1, 0)) %>%
  group_by(x, y, model, ssp, year) %>%
  summarize(precip_95_fut = sum(ext_event))

# COMMAND ----------

# Aggregated over time periods
fut_extreme_2035 <- fut_extreme_join %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_precip95_fut = sum(precip_95_fut)/21) %>%
  mutate(future = 2035)

fut_extreme_2060 <- fut_extreme_join %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_precip95_fut = sum(precip_95_fut)/21) %>%
  mutate(future = 2060)

fut_extreme_df <- fut_extreme_2035 %>%
  sdf_bind_rows(fut_extreme_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ### Join CMIP FUTURE AND HISTORIC

# COMMAND ----------

extreme_df_join <- fut_extreme_df %>%
  dplyr::full_join(hist_extreme_join, by = c("x", "y", "model")) %>%
  dplyr::mutate(precip95_ratio = mean_precip95_fut/mean_precip95_hist)

# COMMAND ----------

# Save
table.name = paste("projects.", project.number, "_", roi, ".extreme_precip_days_cmip", sep = "")
spark_write_table(extreme_df_join, name = table.name, mode = 'overwrite')

# COMMAND ----------

# MAGIC %md
# MAGIC ## ERA5 

# COMMAND ----------

# Load in ERA5 Daily Data
era5_precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_dailysummary', sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
era5_extreme <- era5_precip %>%
  filter(precip >= 1, 
         year %in% c(2000:2020)) %>%
  group_by(x, y) %>%
  summarize(ext_precip_thresh = quantile(precip, 0.95))

# Join back with the daily data
# label as above 95th percentile event or not
# count by year & model for each grid cell
era5_extreme_join <- era5_precip %>%
  left_join(era5_extreme, by = c("x", "y")) %>%
  mutate(ext_event = ifelse(precip>= ext_precip_thresh, 1, 0)) %>%
  group_by(x, y, year) %>%
  summarize(precip_95_era5 = sum(ext_event)) 
  
era5_extreme_2010 <- era5_extreme_join %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y) %>%
  summarize(mean_precip95_era5 = mean(precip_95_era5)) %>%
  mutate(future = 2010)

era5_extreme_1985 <- era5_extreme_join %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(x, y) %>%
  summarize(mean_precip95_era5 = mean(precip_95_era5)) %>%
  mutate(future = 1985)

era5_extreme_df <- sdf_bind_rows(era5_extreme_2010, era5_extreme_1985)

# COMMAND ----------

# Save aggregated dataframe
table.name1 = paste('projects.', project.number, "_", roi, ".extreme_precip_days_era5", sep = "")
spark_write_table(era5_extreme_df, name = table.name1, mode = 'overwrite')

# COMMAND ----------

# Save aggregated dataframe
table.name2 = paste('projects.', project.number, "_", roi, ".extreme_precip_days_thresh_era5", sep = "")
spark_write_table(era5_extreme, name = table.name2, mode = 'overwrite')
