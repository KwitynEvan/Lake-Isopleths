#Code Specifically for RTRM Outputs

library(tidyverse)
library(reshape2)
library(colorRamps)
library(scales)
library(MBA)

rm(list = ls()) #Clear R Environment
cat("\014") #Clear Console
getwd() #Get Working Directory

# Import spatial timeseries data.
Sample<- read.csv('data/LakeWashington2017.csv',header=TRUE, blank.lines.skip = TRUE,na.strings = "NA",stringsAsFactors=FALSE); 
#Sample<-Sample[order( Sample[,3], Sample[,1],Sample[,2]),] #If you need to sort. 

##Make sure to scrub your dataset. I didnt clean the dataset but just by seeing the limits I knew there was some issues with a meter for a few readings. This gets cleaned up on line 39
# colnames(Sample)
# max(Sample$Temperature_C)
# max(Sample$DO_mg.L)
# max(Sample$pH)

#Function to calculate water density (mg/m^3) from water temperature (celsius).  
WaterDensityCalc <- function(x) { 
  Density=(1000*(1-((Temperature+288.9414)/(508929.2*(Temperature+68.12963)))*(Temperature-3.9863)^2)/1000) #output is water density in mg/m^3
}

Temperature<-Sample$Temperature_C
Sample$Water_Density<-WaterDensityCalc(Temperature)  ###Creating dataframe with outputs

##Calculate RTRM using a simple loop. This loop took about a minute for this dataset of 60,000 rows.
Sample$RTRM_OUTPUT= NA
for(i in seq(1, nrow(Sample))){
  Sample[i,"RTRM_OUTPUT"] = Sample[i,"RTRM_OUTPUT"] = ((Sample[i+1,"Water_Density"] - Sample[i,"Water_Density"])/(1-0.9999919))
}

Sample$RTRM_OUTPUT[Sample$RTRM_OUTPUT<0]<-0 #Removing negative values and changing to zero
Sample$RTRM_OUTPUT[is.na(Sample$RTRM_OUTPUT)] <- 0 #Removing na values and changing to zero
Sample$RTRM_OUTPUT[Sample$RTRM_OUTPUT > 200] <- 0  #Replaced RTRM values that were greater than 200 with zero
#View(Sample)
#colnames(Sample)
#Depth_m
#RTRM_OUTPUT

####Creating Contours 
mba <- mba.surf(Sample[,c('Month_Day', 'Depth_m', 'RTRM_OUTPUT')], 100, 100)
dimnames(mba$xyz.est$z) <- list(mba$xyz.est$x, mba$xyz.est$y)
SampleMelt <- melt(mba$xyz.est$z, varnames = c('Month_Day', 'Depth_m'), value.name = 'RTRM_OUTPUT')

##******!!!!!!!!!! Only for RTRM. You might not need to transform depending on your dataset
SampleMelt$RTRM_OUTPUT<-sqrt(SampleMelt$RTRM_OUTPUT)
SampleMelt$RTRM_OUTPUT[is.na(SampleMelt$RTRM_OUTPUT)] <- 0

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
  geom_raster(aes(fill = RTRM_OUTPUT), interpolate = F, hjust = 0.5, vjust = 0.5) +
  geom_contour(aes(z = RTRM_OUTPUT)) + 
  scale_x_continuous(expand =c(0,0), limits = c(1,12), breaks=c(1,2,3,4,5,6,7,8,9,10,11,12))+
  scale_y_reverse(expand = c(0, 0), breaks=c(0,1,5,10,15,20,25,30,35,40,45,50,55)) +
  
  ##Sqrt(RTRM) Limit (0,13)
  scale_fill_gradientn(colours=matlab.like2(7),limits=c(0,14),breaks=c(0,2,4,6,8,10,12,14), name="RTRM (mg/m^3")+
  ## Since the palette is a vector use colours = rev(matlab.like2(7)) change to red2green2blue
  
  labs(title='Lake Washington (##RTRM)') + 
  #subtitle="", tags="A", caption="()" 
  xlab("Month")+
  ylab("Water Depth (m)")+
  themebox()
Fig

#ggsave(filename="~/##########.pdf", Fig, width=11, height=6.5)
