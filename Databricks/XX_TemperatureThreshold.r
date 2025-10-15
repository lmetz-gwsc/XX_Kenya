# Databricks notebook source
# MAGIC %md
# MAGIC ## BASIC INFORMATION
# MAGIC This script calculates normals the number of days over a given temperature threshold over a 20-year timespan for <b>daily ERA5 maximum temperature</b> data and daily NEX-GDDP CMIP6 future and historic<b> maximum temperature data.</b> This code can be modified to include days below a minimum temperature if needed for the project, simply swap maximum temperature inputs for minimum temperature data and change the inequality sign from ">=" to "<=". 
# MAGIC
# MAGIC Inputs: 
# MAGIC - Desired temperature 
# MAGIC - Desired temperature metric "max_temp" , "min_temp" , "mean_temp"
# MAGIC - ERA5 daily maximum data in tabular format (00_CMIP_GoldTable_Query); 
# MAGIC - NEX_GDDP CMIP6 daily maximum temperature data in tabular format (00_ERA5_DailyData_GoldTable)
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 temperature threshold count table (temp_threshold_era5); 
# MAGIC <br>-- x, y, future, over_XX_count, over_YY_count, over_ZZ_count [over_XX_count columns can change based on thresholds for project]
# MAGIC - CMIP6 temperature threshold count table (temp_threshold_cmip)
# MAGIC <br>-- x, y, model, ssp, future, mean_over_XX_count, mean_over_YY_count, mean_over_XX_count_hist, mean_over_YY_count_hist, over_XX_diff, over_YY_diff
# MAGIC
# MAGIC **Last Updated: March 5 , 2025**

# COMMAND ----------

# MAGIC %md
# MAGIC ## NOTEBOOK SETUP

# COMMAND ----------

# Install dplyr and sparklyr to have most up-to-date versions of the packages
install.packages('dplyr')
install.packages('sparklyr')
# load libraries
library(dplyr)
library(sparklyr)
library(tidyr)
library(dbplyr)
# Create a spark connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ### DEFINE SCRIPT VARIABLES

# COMMAND ----------

# INPUT VALUES TO BE USED TO REST OF THE SCRIPT
project.number = "XX"
roi = "YY"
threshold = ZZ
temperature_metric = "ZZ" # choose from "max_temp" , "min_temp" , "mean_temp"

# COMMAND ----------

# MAGIC %md
# MAGIC # CALCULATE THE NUMBER OF DAYS ABOVE A TEMPERATURE THRESHOLD
# MAGIC

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP6 Future

# COMMAND ----------

# load in CMIP 6 daily maximum temperatures
temp <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_future', sep = "")))

# COMMAND ----------

# MAGIC %md
# MAGIC This is calculating these values for 2035 and 2060, alter as needed for timespans in project.

# COMMAND ----------

# Filter data to the temperature metric and identify days where the threshold is exceeded
temp_threshold <- temp %>%
    dplyr:: select(x , y, model, ssp, year, month, day, .data[[temperature_metric]]) %>%
    dplyr::mutate(over_threshold = ifelse(.data[[temperature_metric]] >= threshold, 1, 0))

# COMMAND ----------

# Filter for your selected temperature metric and identify days over the threshold
temp_threshold <- temp %>%
    dplyr:: select(x , y, model, ssp, year, month, day, .data[[temperature_metric]]) %>%
    dplyr::mutate(over_threshold = ifelse(.data[[temperature_metric]] >= threshold, 1, 0))

# Break out by future & aggregate over years
temp_2035 <- temp_threshold %>%
  filter(year %in% c(2025:2045)) %>%
  group_by(year, x, y, model, ssp) %>%
  summarize(over_threshold_count = sum(over_threshold)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_over_threshold_count = mean(over_threshold_count)) %>%
  mutate(future = 2035)

temp_2060 <- temp_threshold %>%
  filter(year %in% c(2050:2070)) %>%
  group_by(year, x, y, model, ssp) %>%
  summarize(over_threshold_count = sum(over_threshold)) %>%
  group_by(x, y, model, ssp) %>%
  summarize(mean_over_threshold_count = mean(over_threshold_count)) %>%
  mutate(future = 2060)

# Create one data frame
temp_bind <- temp_2035 %>%
  sdf_bind_rows(temp_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP6 Historic

# COMMAND ----------

# PULL IN HISTORIC CMIP DATA
temp_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, 'cmip_historical', sep = "_")))

# COMMAND ----------

# Filter to your temperature metric of interest and identify days where the threshold is exceeded
temp_hist_threshold <- temp_hist %>%
    dplyr:: select(x , y, model, ssp, year, month, day, .data[[temperature_metric]]) %>%
   dplyr::mutate(over_threshold = ifelse(.data[[temperature_metric]] >= threshold, 1, 0))

# Aggregate over years
temp_hist_agg <- temp_hist_threshold %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(year, x, y, model) %>%
  summarize(over_threshold_count = sum(over_threshold)) %>%
  group_by(x, y, model) %>%
  summarize(mean_over_threshold_count_hist = mean(over_threshold_count))

# COMMAND ----------

# MAGIC %md
# MAGIC ## Join & Save CMIP Historic and Future

# COMMAND ----------

# Join
temp_join <- temp_bind %>%
left_join(temp_hist_agg, by = c("x", "y", "model")) %>%
mutate(over_threshold_count_diff = mean_over_threshold_count - mean_over_threshold_count_hist)
# Save
table.name = paste("projects.", project.number, "_", roi, ".",temperature_metric,"_", threshold,"_threshold_cmip", sep = "")
spark_write_table(temp_join,
                 name = table.name,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC ## ERA5

# COMMAND ----------

# Load in era5 daily max tempdata
temp_era5 <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))

# Filter data to the temperature metric of interest and identify days where the threshold is exceeded
temp_threshold_era5 <- temp_era5 %>%
select(x , y, year, month, day, .data[[temperature_metric]]) %>%
  dplyr::mutate(over_threshold = ifelse(.data[[temperature_metric]] >= threshold, 1, 0))

# Filter to correct years & aggregate
temp_era5_sum_2010 <- temp_threshold_era5 %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(year, x, y) %>%
  summarize(over_threshold_count = sum(over_threshold)) %>%
  group_by(x, y) %>%
  summarize(mean_over_threshold_count_era5 = mean(over_threshold_count)) %>%
  mutate(future = 2010)

 temp_era5_sum_1985 <- temp_threshold_era5 %>%
  filter(year %in% c(1975:1995)) %>%
  group_by(year, x, y) %>%
  summarize(over_threshold_count = sum(over_threshold)) %>%
  group_by(x, y) %>%
  summarize(mean_over_threshold_count_era5 = mean(over_threshold_count)) %>%
  mutate(future = 1985)

  # Create one data frame
temp_era5_sum <- temp_era5_sum_2010 %>%
  sdf_bind_rows(temp_era5_sum_1985)

# COMMAND ----------

# Save
table.name1 = paste("projects.", project.number, "_", roi, ".",temperature_metric,"_", threshold,"_threshold_era5", sep = "")
spark_write_table(temp_era5_sum,
                 name = table.name1,
                 mode = "overwrite")
