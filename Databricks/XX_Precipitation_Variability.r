# Databricks notebook source
# MAGIC %md
# MAGIC # Precipitation Variability Calculation

# COMMAND ----------

# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This notebook calculates annual precipitation for CMIP historic and future time periods. These values are then combined with 20-year normals (from XX_Normals_Calculations) to create precipitation variability graphs. Make sure that notebook XX_Normals_Calculations is run along with this one before using the R script for further processing. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - NEX_GDDP CMIP6 daily precipitation data in tabular format (from notebook 01_CMIP_DailyData_GoldTable )
# MAGIC
# MAGIC
# MAGIC Outputs: 
# MAGIC - precipitation_variability_cmip
# MAGIC - - x, y, model, future, ssp, annual_precip (mm)
# MAGIC - - NOTE: historic is coded with ssp '0' in order to create a complete dataframe. 
# MAGIC
# MAGIC ** LAST UPDATED: February 3, 2025 **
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
library(tidyr)

# Create Spark Connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE VARAIBLES

# COMMAND ----------

project.number = "XX"
roi = "YY"

# COMMAND ----------

# MAGIC %md
# MAGIC # ANNUAL PRECIPITATION: CMIP HISTORIC

# COMMAND ----------

cmip_precip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep="_"), paste(roi, "_cmip_historical", sep = "")))

# COMMAND ----------

# Calculate annual precipitation
cmip_precip_hist <- cmip_precip_hist %>%
  #mutate(year = year(time), month = month(time)) %>%
  group_by(year, x, y, model) %>%
  summarize(annual_precip = sum(precip))

# split years by time period
cmip_hist_annual_df <- cmip_precip_hist %>%
  filter(year %in% c(2000:2020)) %>%
  mutate(future = 2010, ssp = 0)

# COMMAND ----------

# MAGIC %md
# MAGIC # ANNUAL PRECIPITATION: CMIP6 Future

# COMMAND ----------

cmip_precip <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep="_"), paste(roi, "_cmip_future", sep = "")))

# COMMAND ----------


# Calculate Future Annual Precipitation
fut_precip <- cmip_precip %>%
  #mutate(year = year(time), month = month(time)) %>%
  group_by(x, y, model, year, ssp) %>%
  summarize(annual_precip = sum(precip))

# label by future
fut_precip_2035 <- fut_precip %>%
  filter(year %in% c(2025:2045)) %>%
  mutate(future = 2035)

fut_precip_2060 <- fut_precip %>%
  filter(year %in% c(2050:2070)) %>%
  mutate(future = 2060)

fut_precip_bind <- fut_precip_2035 %>%
  sdf_bind_rows(fut_precip_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC # JOIN HISTORIC AND FUTURE

# COMMAND ----------

cmip_annual_precip <- fut_precip_bind %>%
  sdf_bind_rows(cmip_hist_annual_df)

# COMMAND ----------

#Save Table
table.name = paste("projects.", project.number, "_", roi, ".precipitation_variability_cmip", sep="")
spark_write_table(cmip_annual_precip, name = table.name, mode = "overwrite")
