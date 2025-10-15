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

# File Structure -----------------------------
#Create folders for figure outputs 

dir.create(here("Figures/ConsecutiveDryMonths/PDF"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_drymonths <- tbl(sc, in_catalog('projects', project.folder, 'consecutivedrymonths_era5'))

# Collect data into R Session
era5_drymonths <- collect(era5_drymonths)


## Data Aggregation-------

#identify the longest dry streak each location experienced
era5_max <- era5_drymonths %>%
  group_by(x,y) %>%
  summarize(max_streak = max(streak_length)) 

#identify the longest dry streak, keep streaks longer than 6 months and streaks in the last year
era5_max_annual <- era5_drymonths %>%
  group_by(year, month, across(all_of(category_names))) %>%
  summarize(max_streak = max(streak_length)) %>%
  filter(max_streak>= minimum_streak | year==2024) %>%
  mutate(startdate=as.Date(paste(year,month,"01", sep="-"), format = "%Y-%m-%d"),
         enddate = startdate %m+% months(max_streak)) %>%
  ungroup() %>%
  mutate(UniqueID=consecutive_id(year, month))

# Graph Visualizations: Bubble Chart of Dry Streaks  ---------------------------------

# Determine if one or two categorical variables for faceting of graphs
facet1 <- sym(category_name)
facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL

# Quantify the number of streaks of each length in each year
AnnualCount <- era5_drymonths %>%
  drop_na()%>%
  group_by(year, month, across(all_of(category_names)), streak_length) %>%
  summarize(PixelNumber=n()) %>%
  filter(streak_length>= minimum_streak) %>%
  mutate(startdate=as.Date(paste(year,month,"01", sep="-")))


ConsecutiveDryMonths_hold <- ggplot(AnnualCount, aes(x=startdate, y=as.factor(count)))+
  geom_point(aes(size = PixelNumber, color=PixelNumber))+
  labs(x = 'Start Date', y = 'Streak Length (days)', color = 'Number of Locations', size = 'Number of Locations') + 
  theme_classic() + 
  theme(text = element_text(family = "sans", size =10),
               panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
               axis.title = element_text(family ="mono", size=11,  color ="#000000", face = 'bold'),
               axis.text = element_text(size=10, color = "#636363"),
               legend.position="none",
               axis.line.y = element_blank(),
               axis.line.x = element_line(color="#636363"),
               strip.background = element_blank(),
               axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
               plot.background = element_rect(fill='transparent', color=NA),
               legend.background = element_rect(fill='transparent'))

if (is.null(facet2)) {
  ConsecutiveDryMonths<- ConsecutiveDryMonths_hold  +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  ConsecutiveDryMonths <- ConsecutiveDryMonths_hold  + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
}
ggsave(here('Figures/ConsecutiveDryMonths/PDF/ConsecutiveDryMonths_bubbles.pdf'), MAT, height = 5, width =7, units = 'in', bg = "transparent")

