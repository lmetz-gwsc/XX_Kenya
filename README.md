# Analysis Templates

## These templates were developed and are maintained by Erin Menzies Pluer and Kaitlin Kimmel-Hass.

## Purpose

These templates are used to complete analyses of climate metrics using primarily temperature and precipitation data. These templates are to be used after initial processing in Databricks is complete.

Each template contains a head which specifies the analysis conducted or metric calculated, the input dataset from Databricks, and the output figures or values.

## Example header

#Templates #Annual Temperature Normals #Last Updated October 4, 2024

#This script plots annual normals for ERA5 data and daily NEX-GDDP CMIP6 future and historic average temperature and precipitation data.

#Inputs: - ERA5 normals in tabular format - NEX_GDDP CMIP6 normal average temperature and precipitation data in tabular format both from notebook XX_Normals_Calculations

#Outputs: - rasters and graphs of mean annual temperature and total annual precipitation comparing the historical reference period to the future projections

## Use of the templates

It is expected that you will need to modify these templates to meet your needs, they are a starting point and are meant to be flexible. There are placeholders throughout where you can input your categorical variable(s) such as Koppen-Geiger zones, countries, watersheds, etc. Locations where project specific information needs to be input you will find an example to help guide you.

era5_proj_1 \<- era5_normals %\>%\
group_by(INSERT YOUR CATEGORICAL VARIABLE) %\>% #example: group_by(Country, climate_zo)\
filter(!is.na(INSERT YOUR CATEGORICAL VARIABLE)) %\>% \# example: filter(!is.na(Country))\
summarize(med_mat = mean(era5_mean_annual_temp),\
med_map = mean(era5_mean_annual_precip)) %\>%\
mutate(future = 2000, ssp = 0)

## Maintaining and Updating Templates

If you would like to propose an addition or change to the templates please consult with the Data Scientist team before making the change.

------------------------------------------------------------------------

# Methods Template

# \<QUICKLOOK NAME\> Methods

## SCOPE

\< Main purpose of the Quicklook based on client’s RFI, include information on geographic and temporal scope. 3-5 sentences. This is not a manuscript. \>

\*\* Perhaps go in methods documentation for client \*\*

## PRIMARY FINDINGS

\< 3-5 bullets of main outcomes from data analysis in this Quicklook\>

\*\* Purpose is to jog memory of what was done before digging into the weeds \*\*

## KEY FIGURES

\<1-3 figures that were important for Quicklook with captions\>

## DATA SETS

-   ERA5 Historical Weather Data 1950-2024

    -   daily precipitation

    -   daily average temperature, daily maximum temperature & daily minimum temperature.

-   NASA Earth Exchange Global Daily Downscaled Projection CMIP6.

    -   Climate change scenarios: SSP245 & SSP585 \| years: 2025 – 2045 & 2050-2070.

    -   Historical: 1975 - 1995 & 2000 - 2020.

    -   17 models were used: ACCESS-ESM1-5, BCC-CSM2-MR, CanESM5, CMCC-ESM2, FGOALS-g3, GISS-E2-1-G, MIROC-ES2L, MPI-ESM1-2-HR, MRI-ESM2-0, NESM3, NorESM2-MM, CNRM-ESM2-1, EC-Earth3-Veg-LR, GFDL-ESM4, INM-CM5-0, IPSL-CM6A-LR, KIOST-ESM.

## METRIC CALCULATION

Baseline (sometimes called “normal”) and representative future values for each year of interest are calculated using 21-year time intervals around the date of interest. Our historic normal periods are based on the years 1985 (1975 – 1995) and 2010 (2000 - 2020) using ERA5 data. To bias correct future values, we calculate the difference or ratio between NEX-GDDP-CMIP6 modeled future [2035 (2025-2045) and/or 2060 (2050-2070)] and modeled historic [2010 (2000-2020)] values and apply this difference to the 2010 historic baseline value for each metric of interest. All calculations are spatially distributed (quarter-degree grid cells) and aggregated as the final step.

We grouped our results based on XX. We looked at seasonal trends by splitting the year into XX (month-month) and YY (month-month).

***Important note: Values reported are median values based on the 17 model outputs. Error bars are the 95% confidence interval around the median.***

### **Precipitation**

-   Mean Annual Precipitation:The sum of the total daily precipitation for each year, averaged over the time period of interest. Also referred to as the “normal precipitation” for the time period of interest.

-   Total Annual Precipitation: The sum of the total daily precipitation for each year.

-   Seasonal Precipitation: The sum of the total daily precipitation within each season (defined above) for each year, averaged over the time period of interest.

-   Normal Monthly Precipitation:The sum of the total daily precipitation within each month for each year, averaged over the time period of interest.

-   Total Monthly Precipitation:The sum of the total daily precipitation within each month for each year.

-   Consecutive Dry Days:The number of times in a year that there were XX days in a row that received less than 1 mm of rain, averaged over the time period of interest.\
    To calculate the average frequency, we normalized run lengths of XX or more days to multiples of XX-day streaks. To do this, each run length was then divided by XX to get how many multiples of XX were in that particular run length and floored to the nearest whole number. The multiple of XX was multiplied by its frequency of occurrence within the given year. To calculate the frequency within a country, we took the mean frequency within the country for a given year, then averaged over the timespan (including years with a frequency of 0) to get the average frequency over the time period of interest.

-   95^th^ Percentile Precipitation Day Count:The number of days reaching the 95th percentile of historic dailyprecipitation events, excluding days with less than 1 mm of precipitation. For future extreme precipitation, we calculated the average number of days that reached or exceeded the historic 95th percentile value.

-   Precipitation Irregularity:The proportion of precipitation that falls from heavy events. The sum of daily precipitation on days during a year that reached or exceeded the time period’s 95^th^ percentile divided by total precipitation for that year. This is then averaged over the time period of interest.

-   The following two metrics (along with mean annual precipitation) can change leading to changes in precipitation irregularity:

    -   Total Precipitation from Heavy Events:The sum of daily precipitation on days that reached or exceeded the time period’s 95\^th\^ percentile daily event for each year, averaged over the time period of interest.

    -   95th Percentile Event Threshold:The 95th percentile of daily precipitation for a given time period, excluding days with less than 1mm of precipitation.

-   Mean Wet Day Volume:The sum of the wet day (\>1 mm precipitation) daily precipitation for each year divided by the number of wet days in that year, averaged over the time period of interest.

-   (Interannual) Precipitation Variability:The coefficient of variation (ratio of standarddeviation to the mean) of total annual precipitation within a time period of interest.

-   Precipitation Threshold Count:The number of days that precipitation reached or exceeded XX mm in a year, averaged over the time period of interest.

-   Consecutive Dry Months: The number of consecutive months during the historical time period in which precipitation was at least one standard deviation below the 2010 normal.

### **Temperature**

-   Mean Annual Temperature: The mean of the daily average temperature for each year, averaged over the time period of interest. Also referred to as the “normal temperature” for the time period of interest.

-   Mean Seasonal Temperature: The average of the daily average, maximum and/or minimum temperature within a season (defined as above), averaged over the time period of interest.

-   Monthly Normal Temperature: The average of the daily average, maximum, and/or minimum temperature within each month, averaged for each month over the time period of interest.

-   Temperature Threshold Count: The number of days where the maximum/minimum/average temperature reached or exceeded XX°C within a year, averaged over the time period of interest.

-   95^th^ Percentile Maximum: The frequency with which future projections for daily maximum temperature reach or exceed the 95^th^ percentile daily maximum temperature within the historic 21-year time period.

-   Heatwaves: The number of times in a year that there were XX days in a row where the average/maximum/minimum did not drop below the historic 90^th^ percentile daily average/maximum/minimum temperature during the historic 21-year time period. To find the frequency of X-day long heatwaves, we calculated frequency of each run length of X or more days. The run length was then divided by X and floored to get the number of multiples of X in that particular run length. The multiple of X was multiplied by the frequency. Thus, all of the frequencies were normalized to X-day lengths. To calculate the frequency within a country, we took the mean frequency of all pixel within the country for a given year, then averaged over the timespan (including years with a frequency of 0) to get a yearly frequency.

### **Precipitation and Temperature**

-   Concurrent Hot and Dry Days: The number of times in a year that there were X or more days in a row where the maximum temperature exceeded the 95^th^ percentile maximum temperature in the historic period and received less than 1mm of rain.\
    To find the frequency of X- day long hot and dry streaks, we calculated frequency of each run length of X or more days. The run length was then divided by X and floored to get how many multiples of X were in that particular run length. The multiple of X was multiplied by the frequency. Thus, all of the frequencies were normalized to X-day lengths. To calculate the frequency within a country, we took the mean frequency of any pixel within the country for a given year, then averaged over the timespan (including years with a frequency of 0) to get a yearly frequency.

-   Concurrent Cold and Wet Days (Snow days): The number of days with more than 1mm of precipitation and a minimum daily temperature below 0 °C averaged for each of the winter months over the time period of interest.

## STATISTICAL ANALYSIS

Historic trends (1990-2023) through time were examined for mean annual temperature and total annual precipitation. For each of these metrics, we used values averaged over XXX. Linear models were applied to these metrics over time with a significance threshold of p\<0.05.

## SOFTWARE PACKAGES AND VERSIONS USED

-   R version 4.3.2

-   forcats_1.0.0

-   ggpubr_0.6.0

-   terra_1.7-78

-   tidyterra_0.5.0

-   colorspace_2.1-0

-   ggplot2_3.5.0

-   here_1.0.1

-   dbplyr_2.4.0

-   dplyr_1.1.4

-   sparklyr_1.8.4

## CODE ARCHIVAL LINKS

[Github](https://github.com/Global-Water-Security-Center)

[Databricks](https://dbc-9c907c32-f434.cloud.databricks.com)

## ANALYSIS LIMITATIONS & POTENTIAL NEXT STEPS

\< How did we deal with uncertainty and low-confidence data?\
    What data limitations did we have to work around?

    Were there analyses you didn’t have time to explore?\>

## DATABRICKS COMPUTE SETTINGS

For most analyses, I used a personal cluster with 122 GB Memory and 16 Cores (4DBU/h).

I also used a multi-node cluster (DBx runtime version 15.4 LTS) with a worker type of 128 GB memory and 16 cores that scaled from 1 to 6 workers with a driver that had 128 GB memory and 16 cores (14-51 DBU/h).

## REFERENCES

Hersbach H, Bell B, Berrisford P, et al. (2020). The ERA5 global reanalysis. *Q J R Meteorol Soc*. 146: 1999–2049. <https://doi.org/10.1002/qj.3803>

R Core Team (2023). \_R: A Language and Environment for Statistical Computing\_. R Foundation for Statistical Computing, Vienna, Austria. [https://www.R-project.org/](https://www.r-project.org/)

Thrasher, B., Wang, W., Michaelis, A. et al. (2022) NASA Global Daily Downscaled Projections, CMIP6. *Sci Data 9*, 262, <https://doi.org/10.1038/s41597-022-01393-4>

Tye, M. R., Ge, M., Richter, J. H., Gutmann, E. D., Rugg, A., Bruyère, C. L., Haupt, S. E., Lehner, F., McCrary, R., Newman, A. J., and Wood, A. (2023)Evaluating an Earth system model from a water user perspective, *EGUsphere [preprint]*, <https://doi.org/10.5194/egusphere-2023-2326>
