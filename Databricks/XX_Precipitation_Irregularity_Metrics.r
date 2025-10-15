# Databricks notebook source
# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This notebook calculates 3 metrics related to precipitation irregularity (the proportino of rain from heavy events). 
# MAGIC
# MAGIC It calculates: 
# MAGIC <br>(1) **precipitaiton irregularity**: the proportion of rain that falls as heavy rain events (95th percentile event) on average over a 20-year timespan for CMIP future projections and historic data. The more precipitation that falls as heavy events, more 'irregular the precipitation is. Note: The 95th percentile event changes each year in this calculation. The ratio can change because the total precipitation changes, the percentile changes, or the number of days reaching that percentile changes.
# MAGIC
# MAGIC <br>(2) **95th percentile change**: the difference in a 95th percentile event between historic and future time periods. Specifically, the 95th percentile threshold of daily precipitation events on an annual basis and then finds the average 95th percentile event for CMIP historic and future time periods and for the ERA5 historic time period. This notebook also exports a table that looks at the 95th percentile event annually over the era5 historic time period. 
# MAGIC
# MAGIC <br>(3) **total precipitation from heavy events**: the total amount of precipitation that fell from 95th percentile precipitation events each year and is then aggregated over CMIP historic and future time periods and ERA5 historic time periods. This notebook also exports a table that looks at the change through time over the historic period from the ERA5 data.
# MAGIC
# MAGIC <br>
# MAGIC Inputs:
# MAGIC
# MAGIC - CMIP Future and Historic Daily Precipitation Data (from notebook: 00_CMIP_GoldTable_Query)
# MAGIC - ERA5 Daily Precipitation Data (from notebook: 00_ERA5_DailyData_GoldTable)
# MAGIC
# MAGIC Outputs: 
# MAGIC <br>**precipitation_irregularity_metrics_cmip**
# MAGIC - x, y, model, ssp, future,
# MAGIC - mean_p95tot, mean_p95tot_hist, p95tot_diff: (proportion heavy/total precipitation)
# MAGIC - mean_p95, mean_p95_hist, p95_diff: (total precipitation from heavy events)
# MAGIC - mean_threshold, mean_threshold_hist, threshold_diff: (95th percentile event threshold amount)
# MAGIC
# MAGIC **precipitation_irregularity_metrics_era5**
# MAGIC - x, y, mean_p95tot_era5, mean_p95_era5, mean_threshold
# MAGIC
# MAGIC **precipitation_irregularity_metrics_era5_annual**
# MAGIC - x, y, year, p95tot_era5, p95, threshold
# MAGIC
# MAGIC
# MAGIC ** LAST UPDATED FEBRUARY 4, 2025 **
# MAGIC <br>Created and maintained by K. Kimmel-Hass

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

# COMMAND ----------

# Create Spark Connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE NOTEBOOK VARIABLES

# COMMAND ----------

project.number = "XX" #(e.g., "03")
roi = "yyyyy" #(e.g., "mexico_city")

# COMMAND ----------

# MAGIC %md
# MAGIC # Precipitation Irregularity:CMIP
# MAGIC - Proportional contribution of heavy rain: rain quantity from heavy events (95th percentile within a year) divided by total annual precipitation

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP FUTURE

# COMMAND ----------

# Load in Precipitation Data
cmip_precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, "_cmip_future", sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
fut_extreme <- cmip_precip %>%
  filter(precip >= 1) %>%
  group_by(x, y, model, year, ssp) %>%
  summarize(ext_precip = quantile(precip, probs = .95), 
            annual_precip = sum(precip))

# Join back with the daily data
# label as above 95th percentile event or not
# find quantity of precip from 95th percentile events (p95)
# calculate proportional contribution of heavy rain (p95tot)
fut_extreme_join<- cmip_precip %>%
  left_join(fut_extreme, by = c("x", "y", "model", "year", "ssp")) %>%
  mutate(ext_event = ifelse(precip >= ext_precip, 1, 0), 
         ext_quantity = ext_event * precip) %>% # multiply 1 or 0 by the precip quantity to sum over within a year
  group_by(x, y, model, year, annual_precip, ssp) %>%
  summarize(p95 = sum(ext_quantity), 
            threshold = mean(ext_precip)) %>% 
  mutate(p95tot = p95/annual_precip)

# COMMAND ----------

# Aggregated over time periods
fut_extreme_2035 <- fut_extreme_join %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_p95tot = mean(p95tot), 
            mean_p95 = mean(p95), 
            mean_threshold = mean(threshold)) %>%
  mutate(future = 2035)

fut_extreme_2060 <- fut_extreme_join %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_p95tot = mean(p95tot), 
            mean_p95 = mean(p95), 
            mean_threshold = mean(threshold)) %>%
  mutate(future = 2060)

fut_extreme_df <- fut_extreme_2035 %>%
  sdf_bind_rows(fut_extreme_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP HISTORIC

# COMMAND ----------

# Load in CMIP Historic Data
cmip_precip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_historical', sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
hist_extreme <- cmip_precip_hist %>%
  filter(precip >= 1) %>%
  group_by(x, y, model, year) %>%
  summarize(ext_precip = quantile(precip, probs = .95), 
            annual_precip = sum(precip))

# Join back with the daily data
# label as above 95th percentile event or not
# find quantity of precip from 95th percentile events (p95)
# calculate proportional contribution of heavy rain (p95tot)
hist_extreme_join <- cmip_precip_hist %>%
  left_join(hist_extreme, by = c("x", "y", "model", "year")) %>%
  mutate(ext_event = ifelse(precip >= ext_precip, 1, 0), 
         ext_quantity = ext_event * precip) %>% # multiply 1 or 0 by the precip quantity to sum over within a year
  group_by(x, y, model, year, annual_precip) %>%
  summarize(p95 = sum(ext_quantity), 
            threshold = mean(ext_precip)) %>% 
  mutate(p95tot_hist = p95/annual_precip)

# COMMAND ----------

# Aggregate over time period
hist_extreme_df <- hist_extreme_join %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y, model) %>%
  summarize(mean_p95tot_hist = mean(p95tot_hist),
            mean_p95_hist = mean(p95), 
            mean_threshold_hist = mean(threshold))

# COMMAND ----------

# MAGIC %md
# MAGIC ## Join CMIP FUTURE AND HISTORIC

# COMMAND ----------

# Join future and historic and calculate difference
extreme_df_join <- fut_extreme_df %>%
  left_join(hist_extreme_df, by = c("x", "y", "model")) %>%
  mutate(p95tot_diff = mean_p95tot - mean_p95tot_hist, 
          p95_diff = mean_p95 - mean_p95_hist,
          threshold_diff = mean_threshold - mean_threshold_hist)

# COMMAND ----------

# Save
table.name1 = paste("projects.", project.number, "_", roi, ".precipitation_irregularity_metrics_cmip", sep = "")
spark_write_table(extreme_df_join, name = table.name1, mode = 'overwrite')

# COMMAND ----------

# MAGIC %md
# MAGIC ## ERA5 

# COMMAND ----------

# Load in ERA5 Daily Data
era5_precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi,'_dailysummary', sep = "")))

# COMMAND ----------

# Find 95th percentile cut off for each year
era5_extreme <- era5_precip %>%
  filter(precip >= 1) %>%
  group_by(x, y, year) %>%
  summarize(ext_precip = quantile(precip, probs = .95), 
            annual_precip = sum(precip))

# Join back with the daily data
# label as above 95th percentile event or not
# find quantity of precip from 95th percentile events (p95)
# calculate proportional contribution of heavy rain (p95tot)
era5_extreme_join <- era5_precip %>%
  left_join(era5_extreme, by = c("x", "y",  "year")) %>%
  mutate(ext_event = ifelse(precip >= ext_precip, 1, 0), 
         ext_quantity = ext_event * precip) %>% # multiply 1 or 0 by the precip quantity to sum over within a year
  group_by(x, y, year, annual_precip) %>%
  summarize(p95 = sum(ext_quantity), 
            threshold = mean(ext_precip)) %>% 
  mutate(p95tot_era5 = p95/annual_precip)

# COMMAND ----------

# Aggregate over time period
era5_extreme_10 <- era5_extreme_join %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(x, y) %>%
  summarize(mean_p95tot_era5 = mean(p95tot_era5),
            mean_p95_era5 = mean(p95), 
            mean_threshold_era5 = mean(threshold)) %>%
  mutate(future = 2010)

era5_extreme_85 <- era5_extreme_join %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(x, y) %>%
  summarize(mean_p95tot_era5 = mean(p95tot_era5),
            mean_p95_era5 = mean(p95), 
            mean_threshold_era5 = mean(threshold)) %>%
  mutate(future = 1985)

era5_extreme_df <- sdf_bind_rows(era5_extreme_10, era5_extreme_85)

# COMMAND ----------

# Save aggregated data
table.name2 <- paste("projects.", project.number, "_", roi, ".precipitation_irregularity_metrics_era5", sep = "")
spark_write_table(era5_extreme_df, name = table.name2, mode = 'overwrite')

# COMMAND ----------

# Save annnual data
table.name3 <- paste("projects.", project.number, "_", roi, ".precipitation_irregularity_metrics_era5_annual", sep = "")
spark_write_table(era5_extreme_join, name = table.name2, mode = 'overwrite')
