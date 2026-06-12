#' clean working environment
rm(list = ls())

#### Set Working Directory ####
## Working Directory should call location where DARC .txt files are stored on computer
## All .txt files need to conform to the following naming convention: Expedition number + "_DARC_Annotations_BAG.txt"

wd <- "C:/Users/ashley.marranzino/Documents/ASPIRE Water Column Synthesis"
setwd(wd)

library(ggplot2)

dive_hist <- read.csv(paste0(wd, "/00_raw-data/EX Water Column Dashboard_Water Column Dive Metrics_Bar chart.csv"))

str(dive_hist)


ggplot(dive_hist, aes(x = Year, y = DiveID)) +
  geom_col(fill = "#1D3D7C")+ 
  scale_x_continuous(breaks = seq(2014,2025, by = 1))+
  scale_y_continuous(expand = c(0,0), limits = c(0, 20))+
  geom_text(aes(label = DiveID, 
                vjust = 1.5, 
                fontface = "bold",
                family = "sans"), 
            size = 10 /.pt,
            color = "white")+
    labs(x = "Year", 
       y = "Number of Dives")+
  theme(axis.title.x = element_text(size = 12 /.pt),
        axis.title.y = element_text(size = 12/.pt))+
  theme_bw()

ggsave(filename = paste0(wd, "/02_plots/DivesperYear.png"), dpi = 300, width = 5.6, height = 2.5, units = "in")


transect_hist <-read.csv(paste0(wd, "/00_raw-data/Transect_Depths_Dashboard.csv"))
dat <- read.csv(paste0(wd, "/00_raw-data/EX Midwater dives inventory - Dashboard.csv"))


transect_dat <-dat |> 
  filter(!is.na(TransectID))
         
ggplot(transect_dat, aes(x = TransectDepth)) +
  geom_histogram(fill = "#1D3D7C",color = "white", binwidth =  50)+ 
  scale_x_continuous(breaks = seq(0, 4100, by = 200),
                     minor_breaks = seq(100, 4000, by = 100),
                     guide = guide_axis(angle = 45, 
                                        minor.ticks = TRUE))+
  scale_y_continuous(expand = c(0,0), limits = c(0, 35))+
  # geom_text(aes(label = DiveID, 
  #               vjust = 1.5, 
  #               fontface = "bold",
  #               family = "sans"), 
  #           size = 10 /.pt,
  #           color = "white")+
  labs(x = "Transect Depth", 
       y = "Number of Transects")+
  theme(axis.title.x = element_text(size = 12 /.pt),
        axis.title.y = element_text(size = 12/.pt),
        axis.text.x = element_text(angle = 45))+
  theme_bw()

ggsave(filename = paste0(wd, "/02_plots/TransectDepths_ALL.png"), dpi = 300, width = 5.6, height = 2.5, units = "in")
