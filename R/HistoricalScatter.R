#Templates
#ERA5 Time Series Scatter
#Last Updated April 28, 2025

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

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/HistoricScatters/PDF"),recursive = TRUE)
dir.create(here("Figures/HistoricScatters/Tables"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
era5_dat <- tbl(sc, in_catalog('projects', project.folder, 'annualsummary_era5'))


# Collect data into R Session
era5_dat <- collect(era5_dat)

## Join to Categorical Variable ------------------------

#join the temp and precip data to the categorical variable
era5_dat <- era5_dat %>%
  left_join(cat.var, by=c("x","y"))

# Linear Model Visualizations: Historical Trends  ---------------------------------

#### Data Aggregation -----
era5_means <- era5_dat %>%
  group_by(year,across(all_of(category_names))) %>% # example: group_by(year, Country, climate_zo) %>%
  drop_na()%>% # example: filter(!is.na(Country)) %>%
  summarize(MAT=mean(meanannualtemp), 
            TAP=mean(annual_precip))

facet1 <- sym(category_name)
facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL

#### TEMPERATURE -----
#plot the data with the linear model

TempScatter_hold <- ggplot(era5_means, aes(x=year, y=MAT, color = .data[[category_name]]))+ 
  geom_point()+
  scale_y_continuous(labels = ~ paste0(.x, "°"))+
  scale_color_manual(values = temp_colors_discrete)+
  labs(x = 'Year', y = 'Mean Annual Temperature (°C)') + 
  geom_smooth(method=lm, se=TRUE)+
  theme_classic()+ 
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
  TempScatter <- TempScatter_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  TempScatter <- TempScatter_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
  
}


ggsave(here('Figures/HistoricScatters/PDF/MeanAnnualTemp_HistoricalScatter.PDF'), height = 6, width =7, units = 'in',  bg = "transparent")


#use linear model to examine trends
lmTemp <- if(cat.no == 1){
  lm(MAT~year, data =era5_means)
}else if (cat.no >1 & is.na(category_name2)){
  lm(MAT~year*era5_means[[category_name]], data =era5_means)
}else{
  lm(MAT~year*era5_means[[category_name]]*era5_means[[category_name2]], data =era5_means)
}

# write output to table
modelsummary(lmTemp, statistic = 'p.value', output = here("Figures/Tables/temp_lm_table.csv"))

#Table output with mean annual temp over the whole time period for each country and climate zone combo
MeanAnnualTemp <- era5_means %>%
  group_by(across(all_of(category_names))) %>% #example:group_by(Country, climate_zo)
  summarize(MAT= mean(MAT))

write.csv(MeanAnnualTemp, here('Figures/HistoricScatters/Tables/MeanAnnualTemp.csv'))

#### PRECIPITATION -----

#plot the data with the linear model
PrecipScatter_hold <- ggplot(era5_means, aes(x=year, y=TAP, color = .data[[category_names]]))+ 
  geom_point()+
  scale_color_manual(values = precip_colors_discrete)+
  labs(x = 'Year', y = 'Total Annual Precipitation (mm)') + 
  geom_smooth(method=lm, se=TRUE)+
  theme_classic()+ 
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
  PrecipScatter <- PrecipScatter_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  PrecipScatter <- PrecipScatter_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
  
}

ggsave(here('Figures/HistoricScatters/PDF/TotalAnnualPrecip_HistoricalScatter.PDF'), height = 6, width =7, units = 'in',  bg = "transparent")

PrecipLine_hold <- ggplot(era5_means, aes(x=year, y=TAP, color = .data[[category_name]]))+ 
  geom_line()+
  scale_color_manual(values = precip_colors_discrete)+
  labs(x = 'Year', y = 'Total Annual Precipitation (mm)') + 
  geom_smooth(method=lm, se=TRUE)+
  theme_classic()+ 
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
  PrecipLine <- PrecipLine_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  PrecipLine <- PrecipLine_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
  
}

ggsave(here('Figures/HistoricScatters/PDF/TotalAnnualPrecip_HistoricalLinegraph.PDF'), height = 6, width =7, units = 'in',  bg = "transparent")


#use linear model to examine trends
lmPrecip <- if(cat.no == 1){
  lm(TAP~year, data =era5_means)
}else if (cat.no >1 & is.na(category_name2)){
  lm(TAP~year*era5_means[[category_name]], data =era5_means)
}else{
  lm(TAP~year*era5_means[[category_name]]*era5_means[[category_name2]], data =era5_means)
}

# write output to table
modelsummary(lmPrecip, statistic = 'p.value', output = here("Figures/Tables/precip_lm_table.csv"))

#Table output with mean annual PRECIP over the whole time period for each country and climate zone combo
MeanAnnualPrecip <- era5_means %>%
  group_by(across(all_of(category_names))) %>% #example:group_by(Country, climate_zo)
  summarize(TAP= mean(TAP))

write.csv(MeanAnnualPrecip, here("Figures/HistoricScatters/Tables/MeanAnnualPrecip.csv"))

# Difference from 2010 normals bar chart
MAP_df <- era5_means %>%
  filter(year %in% c(2000:2020)) %>%
  group_by(across(all_of(category_names))) %>%
  summarize(MAP = mean(TAP))

write.csv(MAP_df, here('Figures/HistoricScatters/Tables/MAP_out.csv'))

dat_means <- era5_means %>%
  full_join(MAP_df) %>%
  mutate(diff_norm = TAP-MAP) %>%
  mutate(color_val = ifelse(diff_norm < 0, 'goldenrod', '#1d74b9'))

diff_plot_hold <-ggplot() + 
  geom_bar(data = dat_means, aes(x = year, y = diff_norm, fill = color_val), stat = 'identity') + 
  geom_hline(yintercept = 0)+ 
  geom_text(data = MAP_df, aes(x = max(dat_means$year)-2, y = max(dat_means$diff_norm)*0.1, 
                               label = paste0(round(MAP), " mm"), group = .data[[category_names]], 
                               size = 3))+
  labs(x = "Year", y = "Difference from 2000-2020 Average (mm)")+
  scale_fill_manual(values = c('#1d74b9', 'goldenrod'))+
  theme_classic()+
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
  diff_plot <- diff_plot_hold +
    facet_wrap(vars(!!facet1), ncol = cat.no/2)
} else {
  diff_plot <- diff_plot_hold + 
    facet_grid(rows = vars(!!facet1),
               cols = vars(!!facet2)) 
  
}

ggsave(here('Figures/HistoricScatters/PDF/Precip_DifferencefromNormal.pdf'), height = 6, width =7, units = 'in',  bg = "transparent")


