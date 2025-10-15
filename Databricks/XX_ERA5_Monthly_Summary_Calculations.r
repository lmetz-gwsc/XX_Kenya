# Databricks notebook source
# MAGIC %md
# MAGIC
# MAGIC ## BASIC INFORMATION
# MAGIC This script converts daily ERA5 to a monthly summary to facilitate time series analysis. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (00_ERA5_DailyData_GoldTable); 
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 monthly summary of temp and precip (monthlysummary_era5)
# MAGIC
# MAGIC
# MAGIC **Last Updated: February 4, 2025**
# MAGIC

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
# MAGIC ## ERA5 Monthly Summary
# MAGIC - Mean monthly precipitation
# MAGIC - Mean monthly temperature

# COMMAND ----------

# Load in Daily ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))


# COMMAND ----------

# Calculate a monthly summary
monthly_summary <- era5_daily %>% 
 dplyr::group_by(x, y, year,month) %>%
 dplyr::summarize(monthly_precip = sum(precip),
                  monthly_meantemp =  mean(mean_temp))

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".monthlysummary_era5", sep = "")
spark_write_table(monthly_summary,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")
