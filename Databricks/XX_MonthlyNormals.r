# Databricks notebook source
# MAGIC %md
# MAGIC #BASIC INFORMATION
# MAGIC This script calculates monthly normals (aka long-term average climatology) over a 20-year timespan from daily ERA5 data and daily NEX-GDDP CMIP6 future and historic average, maximum, and minimum temperature and precipitation data. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily average, maximum, and minimum temperature and precipitation data in tabular format (from notebook 
# MAGIC 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 normals table (monthlynormals_era5_historic);
# MAGIC - - x, y, month, future, era5_mean_monthly_temp (C), era5_max_monthly_temp (C), era5_min_monthly_temp (C), era5_mean_monthly_precip (mm),  era5_cv_precip, era5_sd_meantemp, era5_sd_mintemp, era5_sd_maxtemp
# MAGIC - CMIP6 normals table (monthlynormals_cmip); 
# MAGIC - - x, y, model, month, ssp, future_mean_monthly_temp (C), future_meantemp_sd, future_max_monthly_temp (C), future_maxtemp_sd, future_min_monthly_temp (C), future_mintemp_sd, future_mean_monthly_precip (mm), future_cv_precip, future, hist_mean_monthly_temp (C), hist_meantemp_sd, hist_max_monthly_temp (C), hist_maxtemp_sd, hist_min_monthly_temp (C), hist_mintemp_sd, hist_monthly_precip (mm), hist_cv_precip, cmip_meantemp_diff (C), cmip_maxtemp_diff (C), cmip_mintemp_diff (C), cmip_precip_ratio
# MAGIC
# MAGIC Compute Cluster: <br>The temperature code takes up to two hours to run on the cluster normally used for metric calculation. Calculation time does scale with cluster size. We recommend using the same cluster that is used for converting rasters to tables - 32 GB memory, 4 cores, scaling from 1-6 workers. 
# MAGIC
# MAGIC **Last Updated: February 3, 2025**
# MAGIC <br> Created by E. Menzies Pluer and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # NOTEBOOK SETUP

# COMMAND ----------

install.packages('dplyr')
install.packages('sparklyr')
library(dplyr)
library(sparklyr)
library(dbplyr)
sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# MAGIC %md
# MAGIC ## DEFINE SCRIPT VARIABLES

# COMMAND ----------

project.number = "XX"
roi = "YY"

# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5 Normals Calculations
# MAGIC - Mean annual precipitation
# MAGIC - Mean annual temperature

# COMMAND ----------

# Load in Daily ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_dailysummary", sep = "")))

# COMMAND ----------

# Calculate a monthly summary
monthly_summary <- era5_daily %>% 
  dplyr::group_by(x, y, month,year) %>%
  dplyr::summarize(mean_monthly_temp = mean(mean_temp), 
                  max_monthly_temp=mean(max_temp),
                  min_monthly_temp=mean(min_temp),
                  monthly_precip = sum(precip))

# COMMAND ----------

# Calculate normals
historic_normals_2010 <- monthly_summary %>% 
  filter(year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y,month) %>%
  dplyr::summarize(era5_mean_monthly_temp =  mean(mean_monthly_temp),
                   era5_max_monthly_temp =  mean(max_monthly_temp),
                   era5_min_monthly_temp =  mean(min_monthly_temp), 
                   era5_mean_monthly_precip = mean(monthly_precip), 
                   era5_cv_precip = sd(monthly_precip)/mean(monthly_precip), 
                   era5_sd_meantemp = sd(mean_monthly_temp),
                   era5_sd_maxtemp = sd(max_monthly_temp),
                   era5_sd_mintemp = sd(min_monthly_temp)) %>%
  dplyr::mutate(future = 2010)

historic_normals_1985 <- monthly_summary %>% 
  filter(year %in% c(1975:1995)) %>%
  dplyr::group_by(x, y,month) %>%
  dplyr::summarize(era5_mean_monthly_temp =  mean(mean_monthly_temp),
                   era5_max_monthly_temp =  mean(max_monthly_temp),
                   era5_min_monthly_temp =  mean(min_monthly_temp), 
                   era5_mean_monthly_precip = mean(monthly_precip), 
                   era5_cv_precip = sd(monthly_precip)/mean(monthly_precip), 
                   era5_sd_meantemp = sd(mean_monthly_temp),
                   era5_sd_maxtemp = sd(max_monthly_temp),
                   era5_sd_mintemp = sd(min_monthly_temp))%>%
  dplyr::mutate(future = 1985)

historic_normals <- sdf_bind_rows(historic_normals_2010, historic_normals_1985)

# COMMAND ----------

table.name = paste("projects.", project.number, "_", roi, ".monthlynormals_era5_historic", sep = "")
spark_write_table(historic_normals,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

# MAGIC %md
# MAGIC #CMIP Normals Calculations

# COMMAND ----------

# MAGIC %md
# MAGIC ### CMIP Future Normals

# COMMAND ----------

cmip_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_cmip_future", sep = "")))

# COMMAND ----------

future_normals_2035 <- cmip_daily %>% 
  dplyr::group_by(x, y, month, year, model, ssp) %>%
  dplyr::summarize(mean_monthly_temp = mean(mean_temp),
                  max_monthly_temp = mean(max_temp), 
                  min_monthly_temp = mean(min_temp),
                  monthly_precip = sum(precip)) %>%
  dplyr::filter(year %in% c(2025:2045)) %>%
  dplyr::group_by(x, y, month, model, ssp) %>%
  dplyr::summarize(future_mean_monthly_temp = mean(mean_monthly_temp),
                   future_meantemp_sd = sd(mean_monthly_temp),
                   future_max_monthly_temp = mean(max_monthly_temp),
                   future_maxtemp_sd = sd(max_monthly_temp),
                   future_min_monthly_temp = mean(min_monthly_temp),
                   future_mintemp_sd = sd(min_monthly_temp),
                   future_mean_monthly_precip = mean(monthly_precip),
                   future_cv_precip = sd(monthly_precip)/mean(monthly_precip)) %>%
  dplyr::mutate(future = 2035)
future_normals_2060 <- cmip_daily %>% 
  dplyr::group_by(x, y, month, year, model, ssp) %>%
  dplyr::summarize(mean_monthly_temp = mean(mean_temp),
                  max_monthly_temp = mean(max_temp), 
                  min_monthly_temp = mean(min_temp),
                  monthly_precip = sum(precip)) %>%
  dplyr::filter(year %in% c(2050:2070)) %>%
  dplyr::group_by(x, y,month, model, ssp) %>%
  dplyr::summarize(future_mean_monthly_temp = mean(mean_monthly_temp),
                   future_meantemp_sd = sd(mean_monthly_temp),
                   future_max_monthly_temp = mean(max_monthly_temp),
                   future_maxtemp_sd = sd(max_monthly_temp),
                   future_min_monthly_temp = mean(min_monthly_temp),
                   future_mintemp_sd = sd(min_monthly_temp),
                   future_mean_monthly_precip = mean(monthly_precip),
                   future_cv_precip = sd(monthly_precip)/mean(monthly_precip)) %>%
  dplyr::mutate(future = 2060)


future_normals <- sdf_bind_rows(future_normals_2035, future_normals_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC ### CMIP Historic Normals

# COMMAND ----------

cmip_daily_hist <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "_cmip_historical", sep = "")))

# COMMAND ----------

historic_cmip_normals <- cmip_daily_hist %>% 
  dplyr::filter(year %in% 2000:2020) %>%
  dplyr::group_by(x, y, month, year, model) %>%
  dplyr::summarize(mean_monthly_temp = mean(mean_temp),
                    max_monthly_temp = mean(max_temp),
                    min_monthly_temp = mean(min_temp),
                    monthly_precip = sum(precip)) %>%
  dplyr::filter(year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y, month, model) %>%
  dplyr::summarize(hist_mean_monthly_temp = mean(mean_monthly_temp),
                   hist_meantemp_sd = sd(mean_monthly_temp),
                   hist_max_monthly_temp = mean(max_monthly_temp),
                   hist_maxtemp_sd = sd(max_monthly_temp),
                   hist_min_monthly_temp = mean(min_monthly_temp),
                   hist_mintemp_sd = sd(min_monthly_temp),
                   hist_monthly_precip = mean(monthly_precip), 
                   hist_cv_precip = sd(monthly_precip)/mean(monthly_precip))

# COMMAND ----------

# MAGIC %md
# MAGIC ### Joining CMIP Future and Historic

# COMMAND ----------

cmip_join <- future_normals %>%
  dplyr::left_join(historic_cmip_normals, by = c("x", "y", "month","model")) %>%
  dplyr::mutate(cmip_meantemp_diff = future_mean_monthly_temp - hist_mean_monthly_temp,
                cmip_maxtemp_diff = future_max_monthly_temp - hist_max_monthly_temp,
                cmip_mintemp_diff = future_min_monthly_temp - hist_min_monthly_temp,
                cmip_precip_ratio = future_mean_monthly_precip/hist_monthly_precip)

# COMMAND ----------

table.name1 = paste("projects.", project.number, "_", roi, ".monthlynormals_cmip", sep = "")
spark_write_table(cmip_join,
                 name = table.name1,
                 mode = "overwrite", mergeSchema = "true")
