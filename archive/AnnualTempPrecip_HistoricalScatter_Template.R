#Templates
#ERA5 Time Series Scatter
#Last Updated February 20, 2024

##This script generates a scatter plot of historical mean annual temperature and total annual precip
#Uses a linear model with an interaction term between year and
#the categorical variable to analyze the trend over time 

#Inputs: 
# ERA5 annual summaries from 19XX to 2023 in tabular format 
# from notebook XX_ERA5_Annual_Summary_Calculations
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# scatter plots of mean annual temperature and total annual precipitation over the historical record 

#Project Specific Notes:
#


# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_dat <- tbl(sc, in_catalog('projects', project.folder, 'annualsummary_era5'))

# Collect data into R Session
era5_dat <- collect(era5_dat)

## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)
  #insert the name of the column that categorizes the data in cat.var
# example 'koppenzones'

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_normals %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"


## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
era5_dat <- era5_dat %>%
  left_join(cat.var, by=c("x","y"))

# Linear Model Visualizations: Historical Trends  ---------------------------------

#### Data Aggregation -----
era5_means <- era5_dat %>%
  group_by(year,.data[[category_name]]) %>% # example: group_by(year, Country, climate_zo) %>%
  filter(!is.na(.data[[category_name]])) %>% # example: filter(!is.na(Country)) %>%
  summarize(MAT=mean(meanannualtemp), 
            TAP=mean(annual_precip))

#### TEMPERATURE -----
#plot the data with the linear model

ggsave(here('Figures/MeanAnnualHistoricalScatterbyClass.png'), height = 6, width =7, units = 'in',
       ggplot(era5_means, aes(x=year, y=MAT, color = .data[[category_name]]))+ #example: aes(x=year, y=MAT, color=climate_zo)
         geom_point()+
         theme_classic()+
         scale_color_brewer(palette =  "Set1")+
         labs(x = 'Year', y = 'Mean Annual Temperature (C)', color = 'Category') + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))+
         geom_smooth(method=lm, se=TRUE)
)


#use linear model to examine trends
lmTemp = lm(MAT~year*era5_means[[category_name]], data = era5_means) #Create the linear regression
#example: lm(MAT~year+Country+climate_zo, data = MAT_means)
summary(lmTemp) 
#all trends significant

#Table output with mean annual temp over the whole time period for each country and climate zone combo
MeanAnnualTemp <- era5_means %>%
  group_by(.data[[category_name]]) %>% #example:group_by(Country, climate_zo)
  summarize(MAT= mean(MAT))

#### PRECIPITATION -----

#plot the data with the linear model
ggsave(here('Figures/TotalAnnualPrecipHistoricalScatterbyClass.png'), height = 6, width =7, units = 'in',
       ggplot(era5_means, aes(x=year, y=TAP, color = .data[[category_name]]))+ #example: aes(x=year, y=MAT, color=climate_zo)
         geom_point()+
         theme_classic()+
         scale_color_brewer(palette =  "Set1")+
         labs(x = 'Year', y = 'Total Annual Precip (mm)', color = 'Category') + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))+
         geom_smooth(method=lm, se=TRUE)
)

#plot linegraph of the precipitation through time
ggsave(here('Figures/TotalAnnualPrecipHistoricalLineGraphbyClass.png'), height = 6, width =7, units = 'in',
       ggplot(era5_means, aes(x=year, y=TAP, color = .data[[category_name]]))+ #example: aes(x=year, y=MAT, color=climate_zo)
         geom_line()+
         theme_classic()+
         scale_color_brewer(palette =  "Set1")+
         labs(x = 'Year', y = 'Total Annual Precip (mm)', color = 'Category') + 
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)

#use linear model to examine trends
lmPrecip = lm(TAP~year*era5_means[[category_name]], data =era5_means) #Create the linear regression
#example: lm(TAP~year+Country+climate_zo, data = TAP_means)
summary(lmPrecip) 
#significant results

#Table output with mean annual PRECIP over the whole time period for each country and climate zone combo
MeanAnnualPrecip <- era5_means %>%
  group_by(.data[[category_name]]) %>% #example:group_by(Country, climate_zo)
  summarize(TAP= mean(TAP))

