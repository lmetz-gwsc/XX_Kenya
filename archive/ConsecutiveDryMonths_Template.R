#Templates
#Consecutive Dry Months 
#Last Updated February 21, 2025

#This script plots a timeline of streaks of dry months for ERA5 data 

#Inputs: 
# ERA5 streaks of dry months in tabular format
# both from notebook XX_Consecutive_Dry_Months
# insert your project information where you see [FILL THIS IN]

#Outputs: 
# time series of consecutive dry months

#Project Specific Notes:
#

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_drymonths <- tbl(sc, in_catalog('projects', project.folder, 'consecutivedrymonths_era5'))

# Collect data into R Session
era5_drymonths <- collect(era5_drymonths)


## Categorical Variables --------------------------------------

#if you have a geographic classifier run the below code to import it and identify the column name
cat.var <- tbl(sc, in_catalog('projects', project.folder,cat.var.table)) # example: 'jordan_countries_kz'
cat.var <- collect(cat.var)

#if you dont have a categorical variable to apply run the below code to create a dummy dataframe 
# cat.var <- era5_normals %>%
#   select(x, y) %>%
#   mutate(category = "None")
# 
# category_name = "category"


#### Data Aggregation -----

minimum_streak = [FILL THIS IN] # <- what is the minimum streak you want to include? 6 months? example: minimum_streak = 6

#identify the longest dry streak each location experienced
era5_max <- era5_drymonths %>%
  group_by(x,y) %>%
  summarize(max_streak = max(streak_length)) 

#identify the longest dry streak, keep streaks longer than 6 months and streaks in the last year
era5_max_annual <- era5_drymonths %>%
  group_by(year, month, .data[[category_name]]) %>%
  summarize(max_streak = max(streak_length)) %>%
  filter(max_streak>= minimum_streak | year==2024) %>%
  mutate(startdate=as.Date(paste(year,month,"01", sep="-"), format = "%Y-%m-%d"),
         enddate = startdate %m+% months(max_streak)) %>%
  ungroup() %>%
  mutate(UniqueID=consecutive_id(year, month))

# Graph Visualizations: Bubble Chart of Dry Streaks  ---------------------------------

# Quantify the number of streaks of each length in each year
AnnualCount <- era5_drymonths %>%
  filter(!is.na(.data[[category_name]])) %>%
  group_by(year, month, .data[[category_name]], streak_length) %>%
  summarize(PixelNumber=n()) %>%
  filter(count>= minimum_streak) %>%
  mutate(startdate=as.Date(paste(year,month,"01", sep="-")))

ggsave(here('Figures/DryMonthStreaks_bubbles.png'), height = 4, width = 7, units = 'in',
       ggplot(AnnualCount, aes(x=startdate, y=as.factor(count)))+
         geom_point(aes(size = PixelNumber, color=PixelNumber))+
         theme_bw()+
         labs(x = 'Start Date', y = 'Streak Length (days)', color = 'Number of Locations', size = 'Number of Locations') + 
         theme_classic() + 
         facet_wrap(~.data[[category_name]])+
         theme(panel.grid.major.y = element_line(color = '#8e908f', linetype = 'dotted'))
)
