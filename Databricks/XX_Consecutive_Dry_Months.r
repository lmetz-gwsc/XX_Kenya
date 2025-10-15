# Databricks notebook source
# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This script calculates lengths of consecutive dry months, defined as months less than on standard deviation below historic mean monthly precipitation, from monthly ERA5 summary data and ERA5 monthly precipitation normal.
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 monthly data in tabular format (from notebook XX_ERA5_Monthly_Summary_Calculations)
# MAGIC - ERA5 monthly normals in tabular format (from notebook XX_MonthlyNormals)
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 Consecutive Dry Month Table (consecutivedrymonths_era5); 
# MAGIC <br>-- x, y, year, month, streak_length
# MAGIC - NOTE: streak_length = the number of dry months in a row,  MONTH and YEAR = month and year that the dry month streak began 
# MAGIC
# MAGIC **Last Updated: February 5, 2025**
# MAGIC <br> Created by E. Menzies Pluer and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # Notebook Setup

# COMMAND ----------

# install & load packages
install.packages('dplyr')
install.packages('sparklyr')
library(sparklyr)
library(dbplyr)
library(dplyr)
library(tidyr)

# Create a spark connection
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE VARIABLES

# COMMAND ----------

## SET VARIABLES FOR SCRIPT
roi = "XX"
project.number = "YY"

# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5

# COMMAND ----------

# Pull in the ERA5 monthly summary
monthly_era5 <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste("monthlysummary_era5", sep = "_")))

# COMMAND ----------

# for each location and calendar month in the reference period, calculate a standard deviation
monthly_era5_sd <- monthly_era5 %>%
  dplyr::filter(year %in% c(2000:2020)) %>%
  dplyr::ungroup() %>%
  dplyr::group_by(x,y,month) %>%
  dplyr::summarize(era5_sd = sd(monthly_precip))

# COMMAND ----------

# Pull in ERA5 monthly normals
monthly_normals <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste("monthlynormals_era5_historic", sep = "_")))

# COMMAND ----------

#Join the 2010 monthly normals to the standard deviation
monthly_normals_sd <- monthly_normals %>%
  filter(future == 2010) %>%
  left_join(monthly_era5_sd, by=c("x","y","month")) %>%
  select(x,y, month, era5_mean_monthly_precip, era5_sd)

# COMMAND ----------

#join the normal and sd to the monthly time series and create a date column (YYYY-MM-01)
monthly_summary <- monthly_era5 %>%
  full_join(monthly_normals_sd, by=c("x","y","month")) %>%
  select(x,y,year,month, monthly_precip, era5_mean_monthly_precip, era5_sd) %>%
  mutate(time=as.POSIXct(paste(year,month,"01", sep="-")))

# COMMAND ----------

# identify a dry month as being less than one standard deviation below the monthly normal for that location 
drymonths <- monthly_summary %>%
  dplyr::mutate(dry_month = ifelse(monthly_precip < era5_mean_monthly_precip-era5_sd, 1, 0))

#add a grouping variable on the location
dm_era5 <- drymonths %>%
  dplyr::mutate(group_var = paste(x, y, sep = "_"))

# COMMAND ----------

# Calculate dry month runs
out <- dm_era5 %>%
  dplyr::group_by(x, y) %>%
  window_order(x, y, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     dry_month != lag(dry_month, default = first(dry_month)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         dry_month = first_value(dry_month),
         x = first_value(x),
         y = first_value(y),
         year = first_value(year),
         month = first_value(month),
         .groups = 'drop') %>%
  filter(dry_month == 1) %>%
  select(x, y, year, month, count) %>%
  rename(streak_length = count)
  


# COMMAND ----------

# Save output
table.name = paste("projects.", project.number, "_", roi, ".consecutivedrymonths_era5", sep = "")
spark_write_table(out, 
                 name = table.name,
                 mode = "overwrite")
