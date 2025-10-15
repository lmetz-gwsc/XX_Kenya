# Databricks notebook source
# MAGIC %md
# MAGIC #BASIC INFORMATION
# MAGIC This script calculates heatwaves (days continuously at or over a given temperature threshold) over a 20-year timespan for daily ERA5 temperature data and daily NEX-GDDP CMIP6 future and historic temperature data. The script is currently set up to calculate heatwaves looking at maximum temperature runs and minimum temperature runs of 5-days. Notes are within code blocks on how to change the length of runs or to include the distribution of heatwave lengths instead. 
# MAGIC
# MAGIC Inputs: 
# MAGIC - ERA5 daily maximum and minimum temperature data in tabular format (from notebook 00_ERA5_DailyData_GoldTable); 
# MAGIC - NEX_GDDP CMIP6 daily maximum and minimum temperature data in tabular format (from notebooks )
# MAGIC
# MAGIC Outputs: 
# MAGIC - count = RUN LENGTH, freq_xxx = NUMBER OF TIMES RUN LENGTH OCCURS
# MAGIC - ERA5 heatwave (max temp) table (heatwave_era5); 
# MAGIC <br> -- x, y, year, count, freq_era5
# MAGIC - ERA5 heatwave (mintemp) table (mintemp_heatwave_ERA5); 
# MAGIC <br> -- x, y, year, count, freq_era5
# MAGIC - CMIP6 heatwave (max temp) future table (heatwave_cmip);
# MAGIC <br> -- x, y, model, ssp, year, count, freq_fut
# MAGIC - CMIP6 heatwave (max temp) historic table (heatwave_cmip_historic); 
# MAGIC <br> -- x, y, model, year, count, freq_hist
# MAGIC - CMIP6 heatwave (min temp) future table (mintemp_heatwave_cmip);
# MAGIC <br> -- x, y, model, ssp, year, count, freq_fut
# MAGIC - CMIP6 heatwave (min temp) historic table (mintemp_heatwave_cmip_hist)
# MAGIC <br> -- x, y, model, year, count, freq_hist
# MAGIC
# MAGIC **Last Updated: FEB 2, 2025** <br> Created and maintained by K. Kimmel-Hass

# COMMAND ----------

# MAGIC %md
# MAGIC # Notebook Setup

# COMMAND ----------

# Install packages and load necessary libraries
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
# MAGIC ## DEFINE NOTEBOOK VARIABLES

# COMMAND ----------

# Input project specifics
project.number = "XX"
roi = "YYY"
max_threshold = XX #for example, 40 if looking to calculate heatwaves where max is at least 40
min_threshold = YY #for example, 25, if looking to calculate heatwaves where min is at least 25
count_length = ZZ #for example, 5, if looking for heatwaves of 5 days or longer ** it can be benefitical to set this lower than the initial threshold in case you want to look at shorter runs

# COMMAND ----------

# MAGIC %md
# MAGIC # CMIP MAX TEMP HEATWAVE CALCULATION

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP6 FUTURE MAX TEMP

# COMMAND ----------

# Load in CMIP future maximum temperature data
heat_cmip_fut <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "cmip_future", sep = "_")))

# COMMAND ----------

heat_cmip_fut <- heat_cmip_fut %>%
  dplyr::mutate(temp_thresh = ifelse(max_temp >= max_threshold, 1, 0),# adding a column to categorize as days over given threshold as 1 and other days as 0
                min_thresh = ifelse(min_temp >= min_threshold, 1, 0))%>%
  dplyr::mutate(group_var = paste(x, y, year, model,ssp, sep = "_")) # Adding a group variable that consists of the centroid, year, ssp, and model

# COMMAND ----------

# Calculate number of 5 day heat waves
out <- heat_cmip_fut %>%
  dplyr::group_by(x, y, model,ssp) %>% # need to group by point and model
  window_order(x, y, model, ssp, time) %>% # order rows by time
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                   temp_thresh != lag(temp_thresh, default = first(temp_thresh)))) %>% #TRUE/FALSE VALUE FOR IF ROW IS WITHIN THE GROUP VARIABLE AND OVER TEMP THRESH
  mutate(change = as.numeric(change)) %>% # Go from T/F to 1/0
  group_by(run = cumsum(change), group_var) %>% #Group by run length and group variabls
  summarise(count = n(), # find number of runs of specific length
         temp_thresh= first_value(temp_thresh), # Find if values is over temp_thresh (1) or not (0)
         x = first_value(x), # pull x coordinate
         y = first_value(y), # pull y coordinate
         model = first_value(model), # pull model
         ssp = first_value(ssp), # pull ssp
         year = first_value(year), # pull year
         .groups = 'drop') %>%
  filter(temp_thresh == 1, #get only values associated with a heat wave
         count >= count_length) %>% #select heatwaves of given count length or longer ** IF WANT ALL COUNTS REMOVE THIS LINE
  group_by(x, y, model, year, ssp, count) %>% # Group output *** IF WANT COUNT OF ALL 5+ day heatwaves regardless of length, DO NOT NEED TO GROUP BY COUNT
  summarise(freq_fut = n(), .groups = 'drop') # Calculate future frequency of counts

# COMMAND ----------

# Save output
table.name = paste("projects.", project.number, "_", roi, ".heatwave_cmip_future", sep = "")
spark_write_table(out, 
                 name = table.name,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC ## CMIP HISTORIC MAXTEMP
# MAGIC

# COMMAND ----------

heat_cmip_hist <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep = "_"), paste(roi, "cmip_historical", sep = "_")))

# COMMAND ----------

heat_cmip_hist <- heat_cmip_hist %>%
  dplyr::mutate(temp_thresh = ifelse(max_temp >= max_threshold, 1, 0),
                min_thresh = ifelse(min_temp >= min_threshold, 1, 0))%>%
  dplyr::mutate(group_var = paste(x, y, year, model, sep = "_"))

# COMMAND ----------

out_hist <- heat_cmip_hist %>%
  dplyr::group_by(x, y, model) %>%
  window_order(x, y, model, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                   temp_thresh != lag(temp_thresh, default = first(temp_thresh)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         temp_thresh= first_value(temp_thresh),
         x = first_value(x),
         y = first_value(y),
         model = first_value(model),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(temp_thresh == 1, 
         count >= count_length) %>% #select only heatwaves of count length or longer ** IF WANT ALL COUNTS REMOVE THIS LINE
  group_by(x, y, model, year, count) %>% # Group output *** IF WANT COUNT OF ALL 5+ day heatwaves regardless of length, DO NOT NEED TO GROUP BY COUN
  group_by(x, y, model, year, count) %>%
  summarise(freq_hist = n(), .groups = 'drop')

# COMMAND ----------

table.name1 = paste("projects.", project.number, "_", roi, ".heatwave_cmip_hist", sep = "")
spark_write_table(out_hist, 
                 name = table.name1,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC # CMIP MIN TEMP HEATWAVE CALCULATION

# COMMAND ----------

# MAGIC %md
# MAGIC ### CMIP FUTURE MINTEMP

# COMMAND ----------

out_mintemp <- heat_cmip_fut %>%
  group_by(x, y, model, ssp) %>%
  window_order(x, y, model, ssp, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                   min_thresh != lag(min_thresh, default = first(min_thresh)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         min_thresh = first_value(min_thresh),
         x = first_value(x),
         y = first_value(y),
         model = first_value(model),
         ssp = first_value(ssp),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(min_thresh == 1, 
         count >= count_length) %>%
  group_by(x, y, model, year, ssp, count) %>%
  summarise(freq_fut = n(), .groups = 'drop')

# COMMAND ----------

table.name2 = paste("projects.", project.number, "_", roi, ".mintemp_heatwave_cmip", sep = "")
spark_write_table(out_mintemp, 
                 name = table.name2,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC ### CMIP HISTORIC MINTEMP

# COMMAND ----------

out_mintemp_hist <- heat_cmip_hist %>%
  window_order(x, y, model, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     min_thresh != lag(min_thresh, default = first(min_thresh)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         min_thresh= first_value(min_thresh),
         x = first_value(x),
         y = first_value(y),
         model = first_value(model),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(min_thresh == 1, 
         count >= count_length) %>%
  group_by(x, y, model, year, count) %>%
  summarise(freq_hist = n(), .groups = 'drop')

# COMMAND ----------

table.name3 = paste("projects.", project.number, "_", roi, ".mintemp_heatwave_cmip_hist", sep = "")
spark_write_table(out_mintemp_hist, 
                 name = table.name3,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC # ERA5 HEATWAVE CALCULATIONS

# COMMAND ----------

# MAGIC %md
# MAGIC ### ERA5 MAX TEMP

# COMMAND ----------

era5_daily <- tbl(sc, in_catalog("projects", paste(project.number, roi, sep ="_"), paste(roi, "dailysummary", sep = "_")))

# COMMAND ----------

heat_era5 <- era5_daily %>%
  filter(year %in% c(1975:2020)) %>%
  dplyr::mutate(temp_thresh = ifelse(max_temp >= max_threshold, 1, 0), 
                min_thresh = ifelse(min_temp >= min_threshold, 1, 0)) %>%
  dplyr::mutate(group_var = paste(x, y, year, sep = "_"))

# COMMAND ----------

out_era5 <- heat_era5 %>%
  dplyr::group_by(x, y, year) %>%
  window_order(x, y, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     temp_thresh != lag(temp_thresh, default = first(temp_thresh)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         temp_thresh = first_value(temp_thresh),
         x = first_value(x),
         y = first_value(y),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(temp_thresh == 1, 
         count >= count_length) %>%
  group_by(x, y,  year, count) %>%
  summarise(freq_era5 = n(), .groups = 'drop')

# COMMAND ----------

table.name5 = paste("projects.", project.number, "_", roi, ".heatwave_era5", sep = "")
spark_write_table(out_era5, 
                 name = table.name5,
                 mode = "overwrite")

# COMMAND ----------

# MAGIC %md
# MAGIC ### ERA5 MINTEMP

# COMMAND ----------

out_mintemp_era5 <- heat_era5 %>%
  group_by(x, y) %>%
  window_order(x, y, time) %>%
  mutate(change = (group_var != lag(group_var, default = first(group_var)) |
                     min_thresh != lag(min_thresh, default = first(min_thresh)))) %>%
  mutate(change = as.numeric(change)) %>%
  group_by(run = cumsum(change), group_var) %>%
  summarise(count = n(), 
         min_thresh= first_value(min_thresh),
         x = first_value(x),
         y = first_value(y),
         year = first_value(year),
         .groups = 'drop') %>%
  filter(min_thresh == 1, 
         count >= count_length) %>%
  group_by(x, y, year, count) %>%
  summarise(freq_era5 = n(), .groups = 'drop')

# COMMAND ----------

table.name4 = paste("projects.", project.number, "_", roi, ".mintemp_heatwave_era5", sep = "")
spark_write_table(out_mintemp_era5, 
                 name = table.name4,
                 mode = "overwrite")
