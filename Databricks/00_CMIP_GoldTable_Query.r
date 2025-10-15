# Databricks notebook source
# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This notebook queries the CMIP daily silver table to extract one or more countries. We are querying the approximate silver table in this notebook, which means that the centroid of the grid cell can fall outside of the country border, but some point of the grid cell needs to be in that country. 
# MAGIC
# MAGIC This notebook pulls two future time periods 2035 (2025 - 2045) and 2060 (2050-2070) as well as two historical timeperiods 1985 (1975 - 1995) and 2010 (2000 - 2020). To generate the 2010 time period a portion of the cmip historical data (2000 - 2014) is combined with a portion of cmip future data (2015 - 2020).
# MAGIC
# MAGIC Note: before writing in country names, you can check in the countries shapefile from the [GWSC box](https://alabama.app.box.com/folder/227761683777?s=rfgh252c0957jeu0c0p70y9or4o8c47b). Some countries are named differently than we think (e.g., Russia = Russian Federation).
# MAGIC
# MAGIC inputs :   
# MAGIC cmip6_daily_data_silver_ssp245_approximate_staging_res5
# MAGIC cmip6_daily_data_silver_ssp585_approximate_staging_res5
# MAGIC cmip6_daily_data_silver_historical_approximate_staging_res5
# MAGIC
# MAGIC <br>outputs:   
# MAGIC ROI_cmip_future   
# MAGIC ROI_cmip_historical 
# MAGIC
# MAGIC With columns:  
# MAGIC - time, y, x, model, ssp, min_temp, max_temp, mean_temp, precip, country, year, month, day  
# MAGIC
# MAGIC
# MAGIC **Last Updated: Feb 3, 2025**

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

#Define project specific variables
roi = "xx"    #this matches your folder name
pull_area = "xx"  #this is most often the same as your roi UNLESS you are pulling a bigger area and clipping it down, in that case this is the larger area you are pulling
project.number = "yy"
country.ls = c("XX", "YY", "ZZ")

# COMMAND ----------

# MAGIC %md
# MAGIC # Future Time Periods SSP245
# MAGIC Query tables for your country(ies), the relevant time period, and ssp245. Select for relevant variables and convert them to usable units.

# COMMAND ----------

#Query tables for your country(ies), the 2035 time period, and ssp245. 
#Select for relevant variables and convert them to usable units.
cmip_245 <- tbl(sc, in_catalog("cmip6-daily-data","silver_staging","cmip6_daily_data_silver_ssp245_approximate_staging_res5")) %>%
  filter(country %in% country.ls) %>%
  select(time, lat, lon, model, scenario, tasmin, tasmax, tas, pr, country) %>%
  mutate(year = year(time), month = month(time), day = day(time)) %>%
  filter(year %in% c(2025:2070)) %>%
  rename(y = lat, x = lon, mean_temp = tas, min_temp = tasmin, max_temp = tasmax, precip = pr, ssp = scenario) %>%
  mutate(mean_temp = mean_temp - 273.15, 
         max_temp = max_temp - 273.15, 
         min_temp = min_temp - 273.15,
         precip = precip * 86400,
         x = ifelse(x > 180,(x - 360), x))%>%
  distinct(x, y, time, mean_temp, min_temp, max_temp, precip, year, month, day, ssp, model, .keep_all=TRUE)

# COMMAND ----------

# MAGIC %md
# MAGIC # Future Time Periods SSP585
# MAGIC Query tables for your country(ies), the relevant time period, and ssp585. Select for relevant variables and convert them to usable units.

# COMMAND ----------

cmip_585 <- tbl(sc, in_catalog("cmip6-daily-data","silver_staging","cmip6_daily_data_silver_ssp585_approximate_staging_res5")) %>%
  filter(country %in% country.ls) %>%
  select(time, lat, lon, model, scenario, tasmin, tasmax, tas, pr, country) %>%
  mutate(year = year(time), month = month(time), day = day(time)) %>%
  filter(year %in% c(2025:2070)) %>%
  rename(y = lat, x = lon, mean_temp = tas, min_temp = tasmin, max_temp = tasmax, precip = pr, ssp = scenario)%>%
  mutate(mean_temp = mean_temp - 273.15, 
         max_temp = max_temp - 273.15, 
         min_temp = min_temp - 273.15,
         precip = precip * 86400,
         x = ifelse(x > 180,(x - 360), x)) %>%
  distinct(x, y, time, mean_temp, min_temp, max_temp, precip, year, month, day, ssp, model, .keep_all=TRUE)

# COMMAND ----------

# MAGIC %md
# MAGIC Bind the two ssps into one table

# COMMAND ----------

cmip_bind <- sdf_bind_rows(cmip_245, cmip_585) %>%
      mutate(ssp= if_else(ssp=='ssp585', 585,245))

# COMMAND ----------

# MAGIC %md
# MAGIC Write the combined table to the catalog

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".", pull_area, "_cmip_future", sep = "")

spark_write_table(cmip_bind,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

# MAGIC %md
# MAGIC # Historic Time Period 2010
# MAGIC Query tables for your country(ies), the relevant time period, combining historical data with data from ssp245. Select for relevant variables and convert them to usable units.

# COMMAND ----------

cmip_hist <- tbl(sc, in_catalog("cmip6-daily-data", "silver_staging","cmip6_daily_data_silver_historical_approximate_staging_res5")) %>%
  filter(country %in% country.ls) %>%
  select(time, lat, lon, model, scenario, tasmin, tasmax, tas, pr, country) %>%
  mutate(year = year(time), month = month(time), day = day(time)) %>%
  filter(year %in% c(2000:2014)) %>%
  rename(y = lat, x = lon, mean_temp = tas, min_temp = tasmin, max_temp = tasmax, precip = pr, ssp = scenario)%>%
  mutate(mean_temp = mean_temp - 273.15, 
         max_temp = max_temp - 273.15, 
         min_temp = min_temp - 273.15,
         precip = precip * 86400,
         x = ifelse(x > 180,(x - 360), x))%>%
  distinct(x, y, time,  mean_temp, min_temp, max_temp, precip, year, month, day, ssp, model, .keep_all=TRUE)

cmip_245_hist <- tbl(sc, in_catalog("cmip6-daily-data","silver_staging","cmip6_daily_data_silver_ssp245_approximate_staging_res5")) %>%
  filter(country %in% country.ls) %>%
  select(time, lat, lon, model, scenario, tasmin, tasmax, tas, pr, country) %>%
  mutate(year = year(time), month = month(time), day = day(time)) %>%
  filter(year %in% c(2015:2020)) %>%
  rename(y = lat, x = lon, mean_temp = tas, min_temp = tasmin, max_temp = tasmax, precip = pr, ssp = scenario) %>%
  mutate(mean_temp = mean_temp - 273.15, 
         max_temp = max_temp - 273.15, 
         min_temp = min_temp - 273.15,
         precip = precip * 86400, 
         x = ifelse(x > 180,(x - 360), x))%>%
  distinct(x, y, time, mean_temp, min_temp, max_temp, precip, year, month, day, ssp, model, .keep_all=TRUE)

 
cmip_historical <- sdf_bind_rows(cmip_hist, cmip_245_hist)

# COMMAND ----------

# MAGIC %md
# MAGIC Write combined table to the catalog

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".", pull_area, "_cmip_historical", sep = "")

spark_write_table(cmip_historical,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")
