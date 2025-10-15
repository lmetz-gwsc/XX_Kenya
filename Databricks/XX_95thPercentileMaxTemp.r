# Databricks notebook source
# MAGIC %md
# MAGIC # EXTREME HEAT DAYS - 95th PERCENTILE MAX TEMP

# COMMAND ----------

# MAGIC %md
# MAGIC ## BASIC INFORMATION
# MAGIC This script caclculates the 95th percentile threshold of maximum temperatures for the historic period (not annually, but the 5% of hottest days over the 20-year period). It then calculates the number of days per year this threshold is reached for the historic and future time periods. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily maximum temperature data in tabular format (from notebook 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs:
# MAGIC - 95thpercentile_heat_era5
# MAGIC - - x, y, mean_heat95_era5 (count of days)
# MAGIC - 95thpercentile_heat_cmip
# MAGIC - - x, y, model, ssp, future, mean_heat95_fut (count of days), mean_heat95_hist (count of days)
# MAGIC
# MAGIC **Last Updated: February 4, 2025**
# MAGIC <br> Created and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # NOTEBOOK SETUP

# COMMAND ----------

# install sparklyr and dplyr to get most updated versions
install.packages('dplyr')
install.packages('sparklyr')

#LOAD LIBRARIES
library(sparklyr)
library(dplyr)
library(dbplyr)

# Create Spark Connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

## SET VARIABLES FOR SCRIPT
project.number = "XX"
roi = "YYYY"

# COMMAND ----------

# MAGIC %md
# MAGIC # CMIP CALCULATIONS
# MAGIC - How many days in the future meet a 95th percentile hot day from the past?

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP HISTORIC

# COMMAND ----------

# Load in CMIP Historic Data
cmip_heat_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi,'_cmip_historical', sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
hist_extreme <- cmip_heat_hist %>%
  group_by(x, y, model) %>%
  summarize(ext_heat_thresh = quantile(max_temp, 0.95))

# Join back with the daily data
# label as above 95th percentile event or not
# count by year & model for each grid cell
hist_extreme_2010 <- cmip_heat_hist %>%
  left_join(hist_extreme, by = c("x", "y", "model")) %>%
  mutate(ext_event = ifelse(max_temp>= ext_heat_thresh, 1, 0)) %>%
  group_by(x, y, model, year) %>%
  summarize(heat_95_hist = sum(ext_event)) %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y, model) %>%
  summarize(mean_heat95_hist = sum(heat_95_hist)/21)

hist_extreme_1985 <- cmip_heat_hist %>%
  left_join(hist_extreme, by = c("x", "y", "model")) %>%
  mutate(ext_event = ifelse(max_temp>= ext_heat_thresh, 1, 0)) %>%
  group_by(x, y, model, year) %>%
  summarize(heat_95_hist = sum(ext_event)) %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(x, y, model) %>%
  summarize(mean_heat95_hist = sum(heat_95_hist)/21) %>%
  mutate(future = 1985)

hist_extreme_join <- hist_extreme_2010 %>%
    mutate(future = 2010) %>%
    sdf_bind_rows(hist_extreme_1985)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP FUTURE

# COMMAND ----------

# Load in Precipitation Data
cmip_heat <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_future', sep = "")))

# COMMAND ----------

# Join back with the daily data
# label as above 95th percentile event or not
# find value of max temp from 95th percentile days (p95)

fut_extreme_join <- cmip_heat %>%
  left_join(hist_extreme, by = c("x", "y", "model")) %>%
  mutate(ext_event = ifelse(max_temp>= ext_heat_thresh, 1, 0)) %>%
  group_by(x, y, model, ssp, year) %>%
  summarize(heat_95_fut = sum(ext_event))

# COMMAND ----------

# Aggregated over time periods
fut_extreme_2035 <- fut_extreme_join %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_heat95_fut = sum(heat_95_fut)/21) %>%
  mutate(future = 2035)

fut_extreme_2060 <- fut_extreme_join %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_heat95_fut = sum(heat_95_fut)/21) %>%
  mutate(future = 2060)

fut_extreme_df <- fut_extreme_2035 %>%
  sdf_bind_rows(fut_extreme_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ## Join CMIP FUTURE AND HISTORIC

# COMMAND ----------

extreme_df_join <- fut_extreme_df %>%
  dplyr::full_join(hist_extreme_2010, by = c("x", "y", "model")) %>%
  dplyr::mutate(heat95_diff = mean_heat95_fut - mean_heat95_hist)

# COMMAND ----------

# Save
table.name = paste("projects.", project.number, "_", roi, ".95thpercentile_heat_cmip", sep = "")
spark_write_table(extreme_df_join, name = table.name, mode = 'overwrite')

# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5 CALCULATIONS

# COMMAND ----------

# Load in ERA5 Daily Data
era5_heat <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_dailysummary', sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
era5_extreme <- era5_heat %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y) %>%
  summarize(ext_heat_thresh = quantile(max_temp, 0.95))

# Join back with the daily data
# label as above 95th percentile event or not
# count by year & model for each grid cell
era5_extreme_join <- era5_heat %>%
  left_join(era5_extreme, by = c("x", "y")) %>%
  mutate(ext_event = ifelse(max_temp>= ext_heat_thresh, 1, 0)) %>%
  group_by(x, y, year) %>%
  summarize(heat_95_era5 = sum(ext_event))

  #filter(year %in% c(2000:2020)) %>%
  #group_by(x, y) %>%
  #summarize(mean_heat95_era5 = mean(heat_95_era5))

# COMMAND ----------

#Summarize for 2010 and 1985 historical time periods
era5_extreme_2010 <- era5_extreme_join %>%
    filter(year %in% c(2000:2020)) %>%
    group_by(x, y) %>%
    summarize(mean_heat95_era5 = mean(heat_95_era5)) %>%
    mutate(future = 2010)

  era5_extreme_1985 <- era5_extreme_join %>%
    filter(year %in% c(1975:1995)) %>%
    group_by(x, y) %>%
    summarize(mean_heat95_era5 = mean(heat_95_era5)) %>%
    mutate(future = 1985)

  era5_extreme_df <- sdf_bind_rows(era5_extreme_2010, era5_extreme_1985)


# COMMAND ----------

# Save
table.name1 = paste('projects.', project.number, "_", roi, ".95thpercentile_heat_era5", sep='')
spark_write_table(era5_extreme_df, name = table.name1, mode = 'overwrite')

# COMMAND ----------

# Save
table.name2 = paste('projects.', project.number, "_", roi, ".95thpercentile_heat_thresh_era5", sep='')
spark_write_table(era5_extreme, name = table.name2, mode = 'overwrite')
