# Databricks notebook source
# MAGIC %md
# MAGIC # NORMALS

# COMMAND ----------

# MAGIC %md
# MAGIC # BASIC INFORMATION
# MAGIC This script calculates normals (aka long-term average climatology) over a 20-year timespan for monthly ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 monthly data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily average temperature and precipitation data in tabular format (from notebook 00_CMIP_GoldTable_Query)
# MAGIC
# MAGIC Outputs: 
# MAGIC - ERA5 normals table (normals_era5_historic); 
# MAGIC <br>-- x, y, era5_mean_annual_temp (C), era5_mean_annual_precip (mm), er5_cv_precip, era5_sd_temp, future
# MAGIC - CMIP6 normals table (annuals_normals_cmip); 
# MAGIC <br>-- x, y, model, ssp, future_mean_annual_temp (C), future_temp_sd, future_map (mm), future_cv_precip, future, hist_mean_annual_temp, hist_temp_sd, hist_map, hist_cv_precip,cmip_temp_diff, cmip_precip_ratio
# MAGIC - map == 'mean annual precipitation'
# MAGIC
# MAGIC **Last Updated: February 3, 2025** <br> Notebook developed and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # NOTEBOOK SETUP

# COMMAND ----------

# Install packages, load necessary libraries, & start a sparklyr connection 

install.packages('dplyr')
install.packages('sparklyr')
library(dplyr)
library(sparklyr)
library(dbplyr)

sc <- spark_connect(method = 'databricks')

# COMMAND ----------

# Set variables used throughout the rest of the script

project.number = "XX" #e.g. for romania, '18'
roi = "YY" #e.g., for romania, 'romania'

# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5 Normals Calculations
# MAGIC - Mean annual precipitation
# MAGIC - Mean annual temperature

# COMMAND ----------

# Load in Monthly ERA5 data
era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi,"_dailysummary", sep = "")))

# COMMAND ----------

# Create a year and a month column
monthly_sum <- era5_daily %>%
  dplyr::group_by(x, y, month, year) %>%
  summarize(mean_temp = mean(mean_temp), precip = sum(precip))

# COMMAND ----------

# Calculate a yearly summary
yearly_summary <- monthly_sum %>% dplyr::group_by(x, y, year) %>%
  dplyr::summarize(mean_annual_temp = mean(mean_temp), annual_precip = sum(precip))

# COMMAND ----------

# Calculate normals
historic_normals_2010<- yearly_summary %>% 
  filter(year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y) %>%
  dplyr::summarize(era5_mean_annual_temp =  mean(mean_annual_temp), 
                   era5_mean_annual_precip = mean(annual_precip), 
                   era5_cv_precip = sd(annual_precip)/mean(annual_precip), 
                   era5_sd_temp = sd(mean_annual_temp))%>%
  dplyr::mutate(future = 2010)

historic_normals_1985<- yearly_summary %>% 
  filter(year %in% c(1975:1995)) %>%
  dplyr::group_by(x, y) %>%
  dplyr::summarize(era5_mean_annual_temp =  mean(mean_annual_temp), 
                   era5_mean_annual_precip = mean(annual_precip), 
                   era5_cv_precip = sd(annual_precip)/mean(annual_precip), 
                   era5_sd_temp = sd(mean_annual_temp)) %>%
  dplyr::mutate(future = 1985)

historic_normals <- sdf_bind_rows(historic_normals_2010, historic_normals_1985)

# COMMAND ----------

# save output to delta table
table.name = paste("projects.", project.number, "_", roi, ".normals_era5_historic", sep = "")
spark_write_table(historic_normals,
                 name = table.name,
                 mode = "overwrite", mergeSchema = "true")

# COMMAND ----------

# MAGIC %md
# MAGIC # CMIP FUTURE Normals

# COMMAND ----------

# Pull in future cmip data
cmip_fut <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi,'_cmip_future', sep = "")))

# COMMAND ----------

# Calculate normals over two future time periods
future_2035 <- cmip_fut %>% 
  dplyr::group_by(x, y, year, model, ssp) %>%
  dplyr::summarize(mean_annual_temp = mean(mean_temp), 
                   annual_precip = sum(precip)) %>%
  dplyr::filter(year %in% c(2025:2045)) %>%
  dplyr::group_by(x, y, model, ssp) %>%
  dplyr::summarize(future_mean_annual_temp = mean(mean_annual_temp),
                   future_temp_sd = sd(mean_annual_temp),
                   future_map = mean(annual_precip), 
                   future_cv_precip = sd(annual_precip)/mean(annual_precip)) %>%
  dplyr::mutate(future = 2035)

future_2060 <- cmip_fut %>% 
  dplyr::group_by(x, y, year, model, ssp) %>%
  dplyr::summarize(mean_annual_temp = mean(mean_temp), 
                   annual_precip = sum(precip)) %>%
  dplyr::filter(year %in% c(2050:2070)) %>%
  dplyr::group_by(x, y, model, ssp) %>%
  dplyr::summarize(future_mean_annual_temp = mean(mean_annual_temp),
                   future_temp_sd = sd(mean_annual_temp),
                   future_map = mean(annual_precip), 
                   future_cv_precip = sd(annual_precip)/mean(annual_precip)) %>%
  dplyr::mutate(future = 2060)

# Bind two time periods together
future_normals <- sdf_bind_rows(future_2035, future_2060)

# COMMAND ----------

# MAGIC %md
# MAGIC # CMIP Historic Normals

# COMMAND ----------

#Pull in CMIP historic temperature data
cmip_hist <- tbl(sc, in_catalog('projects', paste(project.number, roi, sep = "_"), paste(roi, '_cmip_historical', sep = "")))

# COMMAND ----------

# Calculate historic normals for 2010 time period
historic_cmip_normals <- cmip_hist %>% 
  dplyr::group_by(x, y, year, model) %>%
  dplyr::summarize(mean_annual_temp = mean(mean_temp), 
                   annual_precip = sum(precip)) %>%
  dplyr::filter(year %in% c(2000:2020)) %>%
  dplyr::group_by(x, y, model) %>%
  dplyr::summarize(hist_mean_annual_temp = mean(mean_annual_temp),
                   hist_temp_sd = sd(mean_annual_temp),
                   hist_map = mean(annual_precip), 
                   hist_cv_precip = sd(annual_precip)/mean(annual_precip))

# COMMAND ----------

# MAGIC %md
# MAGIC ## Joining CMIP Future and Historic

# COMMAND ----------

cmip_join <- future_normals %>%
  dplyr::left_join(historic_cmip_normals, by = c("x", "y", "model")) %>%
  dplyr::mutate(cmip_temp_diff = future_mean_annual_temp - hist_mean_annual_temp, 
                cmip_precip_ratio = future_map/hist_map)

# COMMAND ----------

# Save table
table.name1 = paste("projects.", project.number, "_", roi, ".annual_normals_cmip", sep = "")
spark_write_table(cmip_join,
                 name = table.name1,
                 mode = "overwrite", mergeSchema = "true")
