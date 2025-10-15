# Databricks notebook source
# MAGIC %md
# MAGIC
# MAGIC ## BASIC INFORMATION
# MAGIC This script converts daily ERA5 to an annual summary to facilitate time series analysis. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (00_ERA5_DailyData_GoldTable); 
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 annual summary of temp and precip (annualsummary_era5)
# MAGIC
# MAGIC
# MAGIC **Last Updated: February 3, 2025**

# COMMAND ----------

# Install packages, load necessary libraries, & start a sparklyr connection 

install.packages('sparklyr')
install.packages('dplyr')

library(dplyr)
library(sparklyr)
library(dbplyr)

sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# Set variables used throughout the rest of the script
project.number = "XX"
roi = "YY"

# COMMAND ----------

# MAGIC %md
# MAGIC ## ERA5 Annual Summary
# MAGIC - Total Annual precipitation
# MAGIC - Mean Annual temperature

# COMMAND ----------

# Load in Daily ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))


# COMMAND ----------

# Calculate an annual summary
annual_summary <- era5_daily%>% 
  dplyr::group_by(x, y, year) %>%
  dplyr::summarize(annual_precip = sum(precip),
                  meanannualtemp = mean(mean_temp))

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".annualsummary_era5", sep = "")
spark_write_table(annual_summary,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")
