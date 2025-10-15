#USDA PS&D Data Graphs
#Production and Trade Data
#Last Updated June 9, 2025

# This script loads USDA FAS PS&D data from a folder on your local machine
# can be acquired from here: https://apps.fas.usda.gov/psdonline/app/index.html#/app/home

library(here)
library(dplyr)
library(ggplot2)
library(tidyr)

#Inputs: Global Dam Watch IDs
# MOGWAI data from Databricks

#Outputs: Line chart(s) of reservoir extent through time (smoothed with a rolling average)


#Project Specific Notes:
#

# Session Initialization -----------------------------------------