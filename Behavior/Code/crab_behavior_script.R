#crab swimming behavior script
library(here)
library(readxl)
library(tidyverse)

#read in data
data<-read_excel(here("Behavior/Data/alex_crabs.xlsx"))

#'data' curation
str(data)
data$treatment<-factor(data$treatment)
data$day_night<-factor(data$day_night)
data$tides<-factor(data$tides)

#need to differentiate among trials, no current distinction?

hist(data$larvae_20a)
hist(data$larvae_20b)
hist(data$larvae_50a)
hist(data$larvae_50b)

#eda
ggplot(data,aes(x=timestamp, y=larvae_20a))+geom_point()+facet_grid(.~treatment)
ggplot(data,aes(x=timestamp, y=larvae_50a))+geom_point()+facet_grid(.~treatment)
ggplot(data,aes(x=timestamp, y=larvae_20b))+geom_point()+facet_grid(.~treatment)
ggplot(data,aes(x=timestamp, y=larvae_50b))+geom_point()+facet_grid(.~treatment)

#think I would only trust 20b and 50b, the "a" variables have extremely low counts

ggplot(data,aes(x=timestamp, y=larvae_20b))+geom_point()+geom_line()+facet_grid(.~treatment)

data2<-filter(data,treatment == "allLight")

ggplot(data2,aes(x=timestamp, y=larvae_20b))+geom_line()
ggplot(data2,aes(x=timestamp, y=larvae_50b))+geom_line()


#tides
tide<-read_excel(here("Behavior/Data/provincetown_xtide.xlsx"))
tide$timestamp<-tide$datetime
tide$tide.m<-tide$tide.ft*0.3048 #convert ft to m
combined<-inner_join(data2,tide)
combined_long<-gather(combined,key=variable_type,value=amplitude, larvae_20b,tide.m)

str(tide)
ggplot(combined,aes(x=datetime, y=larvae_20b))+geom_line()
ggplot(combined,aes(x=datetime, y=tide.m))+geom_line()

combined_long %>% 
  ggplot(aes(x=datetime,y=amplitude))+
  geom_line(size=1)+
  facet_grid(variable_type~., scales="free_y")+
  theme_classic()+
  theme(strip.text.y = element_blank(), text=element_text(size=26))+
  ylab('')+
  xlab('Time')
  


















