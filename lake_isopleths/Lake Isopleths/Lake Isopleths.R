#Code Specifically for Parameters Other Than RTRM
#To get outputs change your parameter of interest on line 32, 34, 48, 49. In addition remove/add comment (#) on line 54/55 depending on the parameter of interest.

library(tidyverse)
library(reshape2)
library(colorRamps)
library(scales)
library(MBA)

rm(list = ls()) #Clear R Environment
cat("\014")     #Clear Console
getwd()         #Get Working Directory

# Import spatial timeseries data.

Sample<- read.csv('data/LakeWashington2017.csv',header=TRUE, blank.lines.skip = TRUE,na.strings = "NA",stringsAsFactors=FALSE); 
#Sample<-Sample[order( Sample[,3], Sample[,1],Sample[,2]),] #If you need to sort by columns. 

##Make sure to scrub your dataset. I didnt clean the dataset but just by seeing the limits I knew there was some issues with a meter for a few readings.
# colnames(Sample)
# max(Sample$Temperature_C)
# max(Sample$DO_mg.L)
# max(Sample$pH)

####Creating Contours. Rerun with different parameter inputs Temperature_C, DO_mg.L, etc. Keep in mind you need to change parameters in ggplot as well
mba <- mba.surf(Sample[,c('Month_Day', 'Depth_m', 'Temperature_C')], 100, 100)

dimnames(mba$xyz.est$z) <- list(mba$xyz.est$x, mba$xyz.est$y)

SampleMelt <- melt(mba$xyz.est$z, varnames = c('Month_Day', 'Depth_m'), value.name = 'Temperature_C')

#ggplot2 theme function
themebox <- function(base_family = "sans", ...){
  theme_bw(base_family = base_family, ...) +
    theme( plot.title = element_text(color="#000000",size = 14,  face = "bold"),
           axis.title.x = element_text(colour = "#000000", family="sans",size=12),
           axis.title.y = element_text(colour = "#000000", family="sans", size=12),
           axis.text.x = element_text(color="#000000", size=10.5, family="sans"),
           axis.text.y = element_text(color="#000000", size=10.5, family="sans"))}


Fig <-
  ggplot(data=SampleMelt, aes(Month_Day, Depth_m))+
  geom_raster(aes(fill = Temperature_C), interpolate = F, hjust = 0.5, vjust = 0.5) +  #Temperature_C, DO_mg.L
  geom_contour(aes(z = Temperature_C)) +  #Temperature_C, DO_mg.L
  scale_x_continuous(expand =c(0,0), limits = c(1,12), breaks=c(1,2,3,4,5,6,7,8,9,10,11,12))+
  scale_y_reverse(expand = c(0, 0), breaks=c(0,1,5,10,15,20,25,30,35,40,45,50,55)) +
  
  ##Dissolved Oxygen  Limit (0,15); Temperature Limit (0,30); 
  #scale_fill_gradientn(colours=rev(matlab.like2(7)),limits=c(0,15), breaks=c(0,2.5,5,7.5,10,12.5,15), name="DO (mg/L)")+ #Outputting Dissolved Oxygen
  scale_fill_gradientn(colours=matlab.like2(7),limits=c(0,30),breaks=c(0,5,10,15,20,25,30), name="Temperature (C)")+    #Outputing Temperature
  ## Since the palette is a vector use colours = rev(matlab.like2(7)) change to red2green2blue
  
  labs(title='Lake Washington (##Water Temperature or Dissolved Oxygen)') + 
  #subtitle="", tags="A", caption="()" 
  xlab("Month")+
  ylab("Water Depth (m)")+
  themebox()
Fig

#ggsave(filename="~/##########.pdf", Fig, width=11, height=6.5)
