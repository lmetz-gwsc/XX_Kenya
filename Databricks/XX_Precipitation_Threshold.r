# Databricks notebook source
# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This script calculates the number of days over a given daily precipitation threshold over a 20-year timespan for daily ERA5 precipitation data and daily NEX-GDDP CMIP6 future and historic precipitation data.  
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily precipitation data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily precipitation data in tabular format (from notebooks 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 precipitation count table (heavy_event_thresh_era5); 
# MAGIC - - x, y, thresh_count_era5
# MAGIC - CMIP6 precipitation count table (heavy_event_thresh_cmip)
# MAGIC - - x, y, ssp, future, thresh_count, thresh_count_hist, thresh_ratio
# MAGIC
# MAGIC **Last Updated: MARCH 4, 2025**
# MAGIC <br> Created and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # NOTEBOOK SETUP

# COMMAND ----------

# Install dplyr and sparklyr to have most up-to-date versions of the packages
install.packages('dplyr')
install.packages('sparklyr')

# COMMAND ----------

# load libraries
library(dplyr)
library(sparklyr)
library(tidyr)
library(dbplyr)

# COMMAND ----------

# Create a spark connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE VARIABLES

# COMMAND ----------

project.number = "XX"
roi = "YY"
thresh = ZZ # threshold in mm for daily rain events e.g., 10 for 10 mm of daily rainfall. 

# COMMAND ----------

# MAGIC %md
# MAGIC # CALCULATE THE NUMBER OF DAYS ABOVE PRECIP THRESHOLD: CMIP

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP6 Future

# COMMAND ----------

# load in CMIP6 future data
precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_future', sep = "")))

# COMMAND ----------

# Create a column to classify each day if it reaches threshold
precip <- precip %>%
  dplyr::mutate(precip_thresh = ifelse(precip >= thresh, 1, 0))

# Break out by future & aggregate over years
precip_2035 <- precip %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(year, x, y, model, ssp) %>%
  summarize(precip_thresh_count = sum(precip_thresh)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(thresh_count = mean(precip_thresh_count)) %>%
  mutate(future = 2035)

precip_2060 <- precip %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(year, x, y, model, ssp) %>%
  summarize(precip_thresh_count = sum(precip_thresh)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(thresh_count = mean(precip_thresh_count))  %>%
  mutate(future = 2060)

# Create one data frame
precip_bind <- precip_2035 %>%
  sdf_bind_rows(precip_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP6 Historic

# COMMAND ----------

precip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, 'cmip_historical', sep = "_")))

# COMMAND ----------

# Create a column to classify each day if it reaches threshold
precip_hist <- precip_hist %>%
  dplyr::mutate(precip_thresh = ifelse(precip >= thresh, 1, 0))

# Aggregate over years
precip_hist_agg <- precip_hist %>%
  dplyr::filter(year %in% c(2000:2020)) %>%
  dplyr::group_by(year, x, y, model) %>%
  dplyr::summarize(precip_thresh_count = sum(precip_thresh)) %>%
  dplyr::group_by(x, y, model) %>%
  dplyr::summarize(thresh_count_hist = mean(precip_thresh_count))

# COMMAND ----------

# MAGIC %md
# MAGIC ## Join CMIP Historic and Future

# COMMAND ----------

# Join
precip_join <- precip_bind %>%
left_join(precip_hist_agg, by = c("x", "y", "model")) %>%
mutate(thresh_ratio = thresh_count/thresh_count_hist)
# Save
table.name = paste("projects.", project.number, "_", roi, ".precipitation_thresh_cmip", sep = "")
spark_write_table(precip_join,
                 name = table.name,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5

# COMMAND ----------

# Load in data
precip_era5 <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))
# Create year, month, 32 + and 50 + columns.
precip_era5 <- precip_era5 %>%
  dplyr::mutate(precip_thresh = ifelse(precip >= thresh, 1, 0))

# Break out by future (time period) & aggregate over years
precip_era5_2010 <- precip_era5 %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(year, x, y) %>%
  dplyr::summarize(precip_thresh_count = sum(precip_thresh)) %>%
  dplyr::group_by(x, y) %>%
  dplyr::summarize(thresh_count_era5 = mean(precip_thresh_count)) %>%
  dplyr::mutate(future = 2010)

precip_era5_1985 <- precip_era5 %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(year, x, y) %>%
  dplyr::summarize(precip_thresh_count = sum(precip_thresh)) %>%
  dplyr::group_by(x, y) %>%
  dplyr::summarize(thresh_count_era5 = mean(precip_thresh_count)) %>%
  dplyr::mutate(future = 1985)

precip_era5_df <- sdf_bind_rows(precip_era5_2010, precip_era5_1985)

# COMMAND ----------

# Save
table.name1 = paste("projects.", project.number, "_", roi, ".precipitation_thresh_era5", sep = "")
spark_write_table(precip_era5_df,
                 name = table.name1,
                 mode = "overwrite")
