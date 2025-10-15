# Databricks notebook source
# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This notebook queries the ERA5 daily silver table to extract one or more countries. We are querying the approximate silver table in this notebook, which means that the centroid of the grid cell can fall outside of the country border, but some point of the grid cell needs to be in that country. 
# MAGIC
# MAGIC Note: before writing in country names, you can check in the countries shapefile from the [GWSC box](https://alabama.app.box.com/folder/227761683777?s=rfgh252c0957jeu0c0p70y9or4o8c47b). Some countries are named differently than we think (e.g., Russia = Russian Federation).
# MAGIC
# MAGIC inputs : aer_era5_silver_approximate_1950_to_present_staging_interpolation_res5
# MAGIC <br>outputs: ROI_daily summary with the colums: 
# MAGIC - x, y, time, mean_temp, min_temp, max_temp, precip, year, month, day, country
# MAGIC
# MAGIC **Last Updated: Feb 2, 2025**

# COMMAND ----------

#INSTALL PACKAGES & LOAD LIBRARIES

install.packages('sparklyr')
install.packages('dplyr')
library(sparklyr)
library(dplyr)
library(dbplyr)

# CREATE A SPARK CONNECTION
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

roi = "xx" #project region of interest, this matches your folder name
pull_area = "xx"  #this is most often the same as your roi UNLESS you are pulling a bigger area and clipping it down, in that case this is the larger area you are pulling
project.number = "yy" #the number of the project
country.ls = c("XX", "YY", "ZZ") # a vector of countries that need to be pulled
year.ls = c(YYYY:YYYY) #a vector of years that need to be pulled

# COMMAND ----------

era5_daily <- tbl(sc, in_catalog("era5-daily-data","silver_staging","aer_era5_silver_approximate_1950_to_present_staging_interpolation_res5")) %>%
  filter(country %in% country.ls) %>%
  select(time, latitude, longitude, mean_t2m_c, max_t2m_c, min_t2m_c, sum_tp_mm, country) %>%
  mutate(year = year(time), month = month(time), day = day(time)) %>%
  filter(year %in% year.ls) %>%
  rename(y = latitude, x = longitude, mean_temp = mean_t2m_c, min_temp = min_t2m_c, max_temp = max_t2m_c, precip = sum_tp_mm) %>%
  mutate(x = ifelse(x > 180,(x - 360), x)) %>%
  distinct(x, y, time, mean_temp, min_temp, max_temp, precip, year, month, day, .keep_all=TRUE)

table.name = paste("projects.", project.number, "_", roi, ".", pull_area, "_dailysummary", sep = "")
  spark_write_table(era5_daily,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")
