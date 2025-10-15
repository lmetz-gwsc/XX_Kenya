#MOGWAI Data Graphs
#Reservoir Extents
#Last Updated May 8, 2025

# This script loads Reservoir extent data from Databricks template XX_MOGWAI_Query 
#and plots the trend over time

#Inputs: Global Dam Watch IDs
# MOGWAI data from Databricks

#Outputs: Line chart(s) of reservoir extent through time (smoothed with a rolling average)


#Project Specific Notes:
#

# File Structure -----------------------------
#Create folders for figure outputs 
dir.create(here("Figures/MOGWAI/PDF"),recursive = TRUE)

# Data Acquisition ---------------------------------------
# Pull in data from Databricks
mogwai_dat <- tbl(sc, in_catalog('projects', project.folder, '[FILL THIS IN]'))

# Collect data into R Session
mogwai_dat <- collect(mogwai_dat)

#dams <- c([FILL THIS IN]) #list of GDW_IDs for the dams you are interested in

#Data Formatting --------------------------------------
  # Combine with dam_dat
  fin_dat <- mogwai_dat %>%
  mutate(Dates = as.Date(Dates, format = "%Y-%m-%d"))

# Process Extent Data ----------------------------------
fin_dat <- fin_dat %>%
  group_by(GDW_ID) %>%
  mutate(smooth_extent = zoo::rollmean(Extent, k = 10, fill = NA)) %>%
  mutate(GDW_ID = as.factor(GDW_ID))


# Graph ----------------------------------------------

All <- ggplot() + 
  geom_line(data = fin_dat, aes(x = Dates, y = smooth_extent, color = GDW_ID)) +
  theme_classic()+
  labs(x = 'Date', y = 'Reservoir Extent (km2)', color = 'Reservoir ID') +
  theme_classic() + 
  theme(text = element_text(family = "sans", size =10),
        panel.grid.major.y = element_line(color =alpha("#8e908f", 0.7) , linetype = '15', size = 1),
        axis.title = element_text(family ="mono", size=11,  color ="#000000", face = 'bold'),
        axis.text = element_text(size=10, color = "#636363"),
        #legend.position="none",
        axis.line.y = element_blank(),
        axis.line.x = element_line(color="#636363"),
        strip.background = element_blank(),
        axis.ticks = element_blank())+
  theme(panel.background = element_rect(fill='transparent'),
        plot.background = element_rect(fill='transparent', color=NA),
        legend.background = element_rect(fill='transparent'))

ggsave(here('Figures/MOGWAI/PDF/Extents_AllGraph.pdf'), All, height = 5, width =7, units = 'in', bg = "transparent")



Grid <- ggplot() + 
  geom_line(data = fin_dat, aes(x = Dates, y = smooth_extent)) +
  facet_wrap(~GDW_ID)+
  scale_x_date(breaks = "2 year", date_labels =  "%Y")+
  theme_classic()+
  labs(x = 'Date', y = 'Reservoir Extent (km2)', color = 'Reservoir ID') +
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

ggsave(here('Figures/MOGWAI/PDF/Extents_GridGraph.pdf'), Grid, height = 5, width =7, units = 'in', bg = "transparent")

#Save each Reservoir as it's own figure

for (i in 1:length(dams)){
  MGW_sub <- fin_dat %>%
    filter(GDW_ID == dams[i])
  
  Figure <- ggplot() + 
    geom_line(data = MGW_sub, aes(x = Dates, y = smooth_extent)) +
    theme_classic()+
    labs(x = 'Date', y = 'Reservoir Extent (km2)') +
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
  
  ggsave(here(paste('Figures/MOGWAI/PDF/Extents_',dams[i],'.pdf',sep='')), Figure, height = 5, width =7, units = 'in', bg = "transparent")
  
}

