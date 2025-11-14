#-----------------------------------------------------------------------------------------
#This script takes the geodatabase provided by ADFG, pulls in district polygons,
#and maps catch rates from the winter troll fishery by stat week for each area going back to 2021.

#The geodatabase is included as a folder within this project but can be downloaded from ADFG's
#website at https://soa-adfg.opendata.arcgis.com/search?q=Southeast%20Alaska%2C%20Closed%20Waters%2C%20salmon&tags=commercial%2520fisheries%2Csalmon%2Csoutheast%2520alaska

###READ ME
#I consistently rename objects in this code so I don't overwrite objects with the same name.  
#If you find your system struggling, you can drop objects using the rm(object_name) command to lower the memory required.
#If you are struggling to get the animations to run, increase the dTolerance value on line 128

#Date created: 11/10/25
#Last modified: 11/13/25
#Author: Andrew Dimond; jadimond2@gmail.com
#-----------------------------------------------------------------------------------------

########
#necessary libraries to load
#for sf object mapping
library(sf)
#data wrangling/ggplot
library(tidyverse)
#expanded plot functions for sp objects
library(sp)
#for color palletes for maps
library(RColorBrewer)
#for animations
library(gganimate)
#library(gifski) #this is optional.  I don't use the renderer=gifski argument in the animations but it's worth including here 
########

########
#set working directory to location of R script
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
#read the layers of the geodatabase to select the one you want
st_layers("SEAK_Yakutat_SalmonDistricts_Sections_StatAreas.gdb")
########
# Select the layer we want
mymap <- read_sf(dsn=gdb,layer="PVB_Southeast_Salmon_Districts_GCS_WGS1984")
########

########
#clean up data issue in the my_map sf object by correcting District 15 from 112 to 115.
mymap_sf <- mymap %>%
  filter(DISTRICT_CODE!="NA") %>%
  mutate(DISTRICT_CODE=ifelse(DISTRICT_NAME=="District 15","115",DISTRICT_CODE))
#if you want to quickly plot the layer to view before continuing
#mymap_sp <- as_Spatial(mymap)
#plot(mymap_sp)
########

########
#read in troll CPUE
data <- read.csv("Winter Troll CPUE.csv") 
#convert year to factor for plotting purposes (R will treat numeric as continuous, plots better as factor or character)
data$winter.year <- as.factor(data$winter.year)
#removes ,s from harvest field and converts to a numeric value
data$Harvest <- gsub(",","",data$Harvest)
data$Harvest <- as.numeric(data$Harvest)
data$District <- as.character(data$District)
#creates winter.week field from stat week so we have a consecutive numeric variable.  This isn't perfect but it works
#by making Winter Week 1 the start of the Winter Troll fishery.  
data <- data %>%
  mutate(Winter.Week=(ifelse(Stat.Week<41,Stat.Week+53,Stat.Week))-40)


########
#Creates a plot of total harvest by stat week for each year plus smoothed average
#groups CPUE and harvest data to year for plotting
plot_df <- data %>%
  group_by(winter.year,Winter.Week) %>%
  summarise(CPUE=mean(CPUE),HARVEST=sum(Harvest)) %>%
  arrange(Winter.Week) %>%
  ungroup()
#creates a plot of summed CPUE by year.  This should realistically be done with number of fish caught, but seeing
#as effort is defined as number of trips, 
effort_plot <- ggplot() +
  geom_line(data=plot_df,aes(x=Winter.Week,y=HARVEST,colour=winter.year)) +
  geom_point(data=plot_df,aes(x=Winter.Week,y=HARVEST,colour=winter.year)) +
  geom_vline(xintercept=c(1,5,10,14,19,23,28)) +
  annotate("text",label="October",x=1,y=-400,angle=30) +
  annotate("text",label="November",x=5,y=-400,angle=30) +
  annotate("text",label="December",x=10,y=-400,angle=30) +
  annotate("text",label="January",x=14,y=-400,angle=30) +
  annotate("text",label="February",x=19,y=-400,angle=30) +
  annotate("text",label="March",x=23,y=-400,angle=30) +
  annotate("text",label="April",x=28,y=-400,angle=30) +
  coord_cartesian(clip="off",ylim=c(0,4649)) +
  geom_smooth(data=plot_df,aes(x=Winter.Week,y=HARVEST,color="Smoothed Average"),method="loess") +
  labs(x="Winter Week",y="Harvest",title="Winter Troll Fishery Harvest",colour="Winter Week") +
  theme_classic() 
#save plot
ggsave(filename="Winter Chinook Harvest by Stat Week By Year.jpg",plot=effort_plot,width=12,height=8,dpi=300)
########

########
#creates a plot of CPUE by district by year
district_CPUE <- ggplot() +
  geom_line(data=data,aes(x=Winter.Week,y=CPUE,colour=winter.year)) +
  geom_point(data=data,aes(x=Winter.Week,y=CPUE,colour=winter.year)) +
  geom_vline(xintercept=c(1,5,10,14,19,23,28)) +
  labs(x="Winter Week",y="CPUE (fish per trip)",title="Winter Troll Fishery CPUE by Stat Week",colour="Winter Week") +
  theme_classic() +
  facet_wrap(~District,scales="free")
#save plot
ggsave(filename="CPUE By District By Year.jpg",plot=district_CPUE,width=12,height=8,dpi=300)
########

########
#Creates a map of all districts
#create a color palette with 15 colors to highlight district extent
get_brewer_palette <- colorRampPalette(brewer.pal(max(3, brewer.pal.info["Paired", "maxcolors"]), "Paired"))
pal <- get_brewer_palette(16)
district_map <- ggplot() +
  geom_sf(data=mymap_sf,aes(fill=DISTRICT_CODE)) +
  geom_sf_label(data=mymap_sf,aes(label=DISTRICT_CODE)) +
  scale_fill_manual(values=pal) +
  labs(x="Longitude",y="Latitude",title="ADFG SEAK Winter Troll Districts",fill="District Code")+
  theme_bw()
#save plot
ggsave(filename="District Map.jpg",plot=district_map,width=12,height=8,dpi=300)
########

########  
#fixes the overlapping polygons to use the st_simplify command below
mymap_fix <- st_make_valid(mymap_sf)
#Simplifies the detail of the sf objects for animation.  The resolution of the polygons is super high so the memory load
#is extremely high for generating these animations.  If your system is struggling to begin the rendering process, increase the dTolerance more.
mymap_simple <- st_simplify(mymap_fix,preserveTopology=TRUE,dTolerance=500) %>%
  subset(select=c("DISTRICT_CODE","Shape"))
#creates a full data frame of all combinations of year, district, and winter week, then joins the troll data in.
df_full <- expand.grid(unique(data$winter.year),unique(data$Winter.Week),unique(data$District)) %>%
  rename(winter.year=Var1,Winter.Week=Var2,District=Var3) %>%
  left_join(data) %>%
  mutate(across(everything(),replace_na,0))
#join the sf object with the winter chinook data
sfdf <- left_join(mymap_simple,df_full,by=c("DISTRICT_CODE"="District")) 
#create sf data frames for each year
sf21 <- subset(sfdf,winter.year=="2021")
sf22 <- subset(sfdf,winter.year=="2022")
sf23 <- subset(sfdf,winter.year=="2023")
sf24 <- subset(sfdf,winter.year=="2024")
sf25 <- subset(sfdf,winter.year=="2025")
sf26 <- subset(sfdf,winter.year=="2026")
########  

########  
#2021 plot
#check min and max of CPUE for plot scale range
min(sf21$CPUE)
max(sf21$CPUE)
plot<- ggplot() +
  geom_sf(data=sf21,aes(fill=CPUE)) +
  scale_fill_distiller(palette="Spectral",limits=range(0,12),breaks=c(0,3,6,9,12),name="CPUE") +
  labs(title="2021 Winter Troll Fishery Week {round(frame_time,0)} CPUE",x="Longitude",y="Latitude") +
  theme_bw() +
  transition_time(Winter.Week) 
my_anim <- animate(plot,nframes=600,fps=10,width=800,height=600)
anim_save("2021 Winter Troll CPUE by District.gif",animation=my_anim)
########  

########  
#2022 plot
min(sf22$CPUE)
max(sf22$CPUE)
plot<- ggplot() +
  geom_sf(data=sf22,aes(fill=CPUE)) +
  scale_fill_distiller(palette="Spectral",limits=range(0,26.5),breaks=c(0,10,20),name="CPUE") +
  labs(title="2022 Winter Troll Fishery Week {round(frame_time,0)} CPUE",x="Longitude",y="Latitude") +
  theme_bw() +
  transition_time(Winter.Week) 
my_anim <- animate(plot,nframes=600,fps=10,width=800,height=600)
anim_save("2022 Winter Troll CPUE by District.gif",animation=my_anim)
########  

########  
#2022 plot
min(sf23$CPUE)
max(sf23$CPUE)
plot<- ggplot() +
  geom_sf(data=sf23,aes(fill=CPUE)) +
  scale_fill_distiller(palette="Spectral",limits=range(0,16),breaks=c(0,5,10,15),name="CPUE") +
  labs(title="2023 Winter Troll Fishery Week {round(frame_time,0)} CPUE",x="Longitude",y="Latitude") +
  theme_bw() +
  transition_time(Winter.Week) 
my_anim <- animate(plot,nframes=600,fps=10,width=800,height=600)
anim_save("2023 Winter Troll CPUE by District.gif",animation=my_anim)
########  

########  
#2024 plot
min(sf24$CPUE)
max(sf24$CPUE)
plot<- ggplot() +
  geom_sf(data=sf24,aes(fill=CPUE)) +
  scale_fill_distiller(palette="Spectral",limits=range(0,32.8),breaks=c(0,10,20,30),name="CPUE") +
  labs(title="2024 Winter Troll Fishery Week {round(frame_time,0)} CPUE",x="Longitude",y="Latitude") +
  theme_bw() +
  transition_time(Winter.Week) 
my_anim <- animate(plot,nframes=600,fps=10,width=800,height=600)
anim_save("2024 Winter Troll CPUE by District.gif",animation=my_anim)
########  

########  
#2025 plot
min(sf25$CPUE)
max(sf25$CPUE)
plot<- ggplot() +
  geom_sf(data=sf25,aes(fill=CPUE)) +
  scale_fill_distiller(palette="Spectral",limits=range(0,30.5),breaks=c(0,10,20,30),name="CPUE") +
  labs(title="2025 Winter Troll Fishery Week {round(frame_time,0)} CPUE",x="Longitude",y="Latitude") +
  theme_bw() +
  transition_time(Winter.Week) 
my_anim <- animate(plot,nframes=600,fps=10,width=800,height=600)
anim_save("2025 Winter Troll CPUE by District.gif",animation=my_anim)
########  

########  
#2026 plot
sf26 <- subset(sf26, Winter.Week < 6)
min(sf26$CPUE)
max(sf26$CPUE)
plot<- ggplot() +
  geom_sf(data=sf26,aes(fill=CPUE)) +
  scale_fill_distiller(palette="Spectral",limits=range(0,10),breaks=c(0,5,10),name="CPUE") +
  labs(title="2026 Winter Troll Fishery Week {round(frame_time,0)} CPUE",x="Longitude",y="Latitude") +
  theme_bw() +
  transition_time(Winter.Week) 
my_anim <- animate(plot,nframes=300,fps=10,width=800,height=600)
anim_save("2026 Winter Troll CPUE by District.gif",animation=my_anim)
########  