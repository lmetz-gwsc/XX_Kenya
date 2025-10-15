# Databricks notebook source
# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This script caclculates the mean wet day volume (wdv; annual precipitation/number of days with > 1 mm of precipitation) over a 20-year time period for CMIP future projections and historical data. Mean wet day volume is an indicator of precipitation irregularity. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily precipitation data in tabular format (from notebooks 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs:
# MAGIC - wet_day_volume_cmip
# MAGIC - - x, y, model, ssp, future, mean_wdv_future (mm/day), mean_wdv_hist (mm/day), wdv_diff (mm/day)
# MAGIC - wet_day_volume_era5
# MAGIC - - x, y, mean_wdv_era5 (mm/day)
# MAGIC - wet_day_volume_era5_annual
# MAGIC - - x, y, year, nwd (number of wet days), annual_precip (mm), wdv (mm/day)
# MAGIC
# MAGIC **Last Updated: Feb 4, 2025**
# MAGIC <br> Created and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # Notebook Setup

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

# MAGIC %md
# MAGIC ## DEFINE NOTEBOOK VARIABLES

# COMMAND ----------

roi = "XX"
project.number = "YY"

# COMMAND ----------

# MAGIC %md
# MAGIC # CMIP
# MAGIC

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP FUTURE

# COMMAND ----------

# Load in Precipitation Data
cmip_precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, 'cmip_future', sep = "_")))

# COMMAND ----------

fut_intensity <- cmip_precip %>%
  mutate(wet_day = ifelse(precip >= 1, 1, 0)) %>% # Define each daily total as a 'wet day' or no (1 mm + precip = wet day)
  group_by(x, y, model, year, ssp) %>%
  summarize(nwd = sum(wet_day), # Calculate the number of wet days
            annual_precip = sum(precip)) %>% # Calculate total annual precip
  mutate(wdv = annual_precip/nwd) # Calculate wet day volume

# COMMAND ----------

# Aggregated over time periods
fut_intensity_2035 <- fut_intensity %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(x, y, model,ssp) %>%
  summarize(mean_wdv_fut = mean(wdv)) %>%
  mutate(future = 2035)

fut_intensity_2060 <- fut_intensity %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_wdv_fut = mean(wdv)) %>%
  mutate(future = 2060)

fut_intensity_df <- fut_intensity_2035 %>%
  sdf_bind_rows(fut_intensity_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP HISTORIC

# COMMAND ----------

# Load in CMIP Historic Data
cmip_precip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, 'cmip_historical', sep = "_")))

# COMMAND ----------

# Find 95th percentile cut off for each year
hist_intensity <- cmip_precip_hist %>%
  mutate(wet_day = ifelse(precip >= 1, 1, 0)) %>%
  group_by(x, y, model, year) %>%
  summarize(nwd = sum(wet_day), 
            annual_precip = sum(precip)) %>%
  mutate(wdv = annual_precip/nwd)

# COMMAND ----------

# Aggregate over time period
hist_intensity_df <- hist_intensity %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y, model) %>%
  summarize(mean_wdv_hist = mean(wdv))

# COMMAND ----------

# MAGIC %md
# MAGIC ## Join CMIP FUTURE AND HISTORIC

# COMMAND ----------

# Join future and historic and calculate difference
intensity_df_join <- fut_intensity_df %>%
  left_join(hist_intensity_df, by = c("x", "y", "model")) %>%
  mutate(wdv_diff = mean_wdv_fut - mean_wdv_hist)

# COMMAND ----------

# Save
table.name = paste("projects.", project.number, "_", roi, ".wet_day_volume_cmip", sep = "")
spark_write_table(intensity_df_join, name = table.name, mode = 'overwrite')

# COMMAND ----------

# MAGIC %md
# MAGIC #ERA5 

# COMMAND ----------

# Load in ERA5 Daily Data
era5_precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, 'dailysummary', sep = "_")))

# COMMAND ----------

# Calculate Wet Day Volume
era5_intensity <- era5_precip %>%
  mutate(wet_day = ifelse(precip >= 1, 1, 0)) %>%
  group_by(x, y, year) %>%
  summarize(nwd = sum(wet_day), 
            annual_precip = sum(precip)) %>%
  mutate(wdv = annual_precip/nwd)

# COMMAND ----------

# Aggregate over time period
era5_intensity_2010 <- era5_intensity %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y) %>%
  summarize(mean_wdv_era5 = mean(wdv))  %>%
  mutate(future = 2010)

era5_intensity_1985 <- era5_intensity %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(x, y) %>%
  summarize(mean_wdv_era5 = mean(wdv)) %>%
  mutate(future = 1985)

era5_intensity_df <- sdf_bind_rows(era5_intensity_1985, era5_intensity_2010)

# COMMAND ----------

# Save aggregated df
table.name1 = paste("projects.", project.number, "_", roi, ".wet_day_volume_era5", sep = "")
spark_write_table(era5_intensity_df, name = table.name1, mode = 'overwrite')

# COMMAND ----------

# Save annual values
table.name2 = paste("projects.", project.number, "_", roi, ".wet_day_volume_era5_annual", sep = "")
spark_write_table(era5_intensity, name = table.name2, mode = 'overwrite')
