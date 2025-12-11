##Buoy analysis- Water temperature time series
##Buoy b0142
#Jordanna Barley
#2020-06-09

require(here)
require(tidyverse)
require(lubridate)

here<-here::here #assigns here function to be the one from here package

source(here('Buoy Analyses', 'BuoyA01_B01_datacleanup.R'))

##Buoy A01 temp time series EDA----------------------------------------------------------------

a01 %>% #this takes about a minute to run
  ggplot(aes(x=time, y=temp))+
  geom_point(alpha=0.5)+
  geom_point(data=b01, aes(x=time, y=temp, color='red', alpha=0.5))+
  geom_jitter(position = position_jitter()) +
  ylab('Ocean temperature (C)')+
  xlab('Time') #not pretty but it works for now
#there are some gaps in data for both datasets

#lets look at mean summer temperature 

#extracting year from date column
a01$year<-substring(a01$date,1,4)
str(a01)
a01$year<-as.numeric(a01$year) #making sure that year is numeric and not character string

#making new dateframe with just summer days
a01$date<-ymd(a01$date) #tells R that date column is in Year-month-day format

a01_mean<- a01 %>% #summarizes all variables by day
  group_by(date) %>% 
  summarize(mean_speed=mean(current_speed),
            mean_direction=mean(current_direction),
            mean_temp=mean(temp),
            mean_u=mean(current_u),
            mean_v=mean(current_v))
str(a01_mean)
a01_mean$date<- ymd(a01_mean$date) #again making sure R knows format of the date column

a01_mean$year<-substring(a01_mean$date,1,4) #above code to make a01_mean got rid of year column, had to re-do it here

a01_summer<- a01_mean %>% #trying to average all variables with only the summer months from each year
  group_by(month=month(date)) %>% 
  filter(month>=06) %>% 
  filter(month<=08) ## now only has the summer months (June-August) for each year
(levels(droplevels(as.factor(a01_summer$month)))) #checking to make sure that only summer months are kept
str(a01_summer)
a01_summer$year<-as.numeric(a01_summer$year) #changing year column to numeric because I want to use geom_smooth to quicly put an lm on my plot

#making plot to summarize mean summer temp for each year
a01_summer %>% #this is average for June-August for each year
  group_by(year) %>% 
  summarise(mean_summer=mean(mean_temp)) %>% 
  ggplot(aes(x=year, y=mean_summer)) +
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  ylab('Summer mean temperature (C)')+
  xlab('Year')

a01 %>% #this is average temp for the whole year
  group_by(year) %>% 
  summarise(mean_summer=mean(temp), sd=sd(temp)) %>% 
  ggplot(aes(x=year, y=mean_summer))+
  geom_point()+
  theme_classic()+
  geom_smooth(method = 'lm')+
  ylab('Mean summer ')

##Buoy B01 temp time series EDA---------------------------------------------------------------

#same as above

#lets look at mean summer temperature 

#extracting year from date column
b01$year<-substring(b01$date,1,4)
str(b01)
b01$year<-as.numeric(b01$year) #making sure that year is numeric and not character string

#making new dateframe with just summer days
b01$date<-ymd(b01$date) #tells R that date column is in Year-month-day format

b01_mean<- b01 %>% #summarizes all variables by day
  group_by(date) %>% 
  summarize(mean_speed=mean(current_speed),
            mean_direction=mean(current_direction),
            mean_temp=mean(temp),
            mean_u=mean(current_u),
            mean_v=mean(current_v))
str(b01_mean)
b01_mean$date<- ymd(b01_mean$date) #again making sure R knows format of the date column

b01_mean$year<-substring(b01_mean$date,1,4) #above code to make b01_mean got rid of year column, had to re-do it here

b01_summer<- b01_mean %>% #trying to average all variables with only the summer months from each year
  group_by(month=month(date)) %>% 
  filter(month>=06) %>% 
  filter(month<=08) ## now only has the summer months (June-August) for each year
(levels(droplevels(as.factor(b01_summer$month)))) #checking to make sure that only summer months are kept
str(b01_summer)
b01_summer$year<-as.numeric(b01_summer$year) #changing year column to numeric because I want to use geom_smooth to quicly put an lm on my plot

#making plot to summarize mean summer temp for each year
b01_summer %>% #interesting, buoy B01 does not tell the same story
  group_by(year) %>% 
  summarise(mean_summer=mean(mean_temp)) %>% 
  ggplot(aes(x=year, y=mean_summer)) +
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  ylab('Summer mean temperature (C)')+
  xlab('Year')

b01_summer %>% #actually it does when you take 2017 out- because of the gap in data the mean was too low
  filter(year!=2017) %>% 
  group_by(year) %>% 
  summarise(mean_summer=mean(mean_temp)) %>% 
  ggplot(aes(x=year, y=mean_summer)) +
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  ylab('Summer mean temperature (C)')+
  xlab('Year')


##Exploring differeces between buoys-----------------------------------------------------------------------

#Beacuse B01 looks to be pretty level, lets take a closer look
summary(b01_summer)
summary(a01_summer)

#what are the actual averages for each summer 
b01_summer %>% 
  group_by(year) %>% 
  summarise(mean_summer=mean(mean_temp)) #what is going on in 2017?

b01_summer %>% 
  filter(year==2017) 
  summarise(mean_temp=mean(mean_temp)) 
#There seems to be a gap in data for the year 2017, which means there is only data from
#May and June for that year. This is the reason for the low mean for the summer of 2017.
#I am going to take 2017 out of EDA for now

a01_summer %>% 
  group_by(year) %>% 
  summarise(mean_summer=mean(mean_temp))
#hmmm these definitely are similar, different

#Putting data from both buoys on one plot
ggplot()+
  geom_point(
    data=(a01_summer %>% 
      group_by(year) %>% 
      summarise(mean_summer=mean(mean_temp))),
    aes(x=year, y=mean_summer, color='blue'))+
  geom_point(
    data=(b01_summer %>% 
            filter(year!=2017) %>% 
            group_by(year) %>% 
            summarise(mean_summer=mean(mean_temp))),
    aes(x=year, y=mean_summer, color='red'))+
  geom_smooth(method='lm')+
  theme_classic()
#currently, this does not haave a legend, or lm lines, which will be added soon


##Calculating Days above 18C for both buoys-----------------------------------------------------------
a01_summer %>% 
  filter(mean_temp>=18) %>% 
  group_by(year) %>% 
  tally() %>% 
  ggplot(aes(x=year,y=n))+
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  xlab('Year')+
  ylab('Number of summer days above 18 (C)')+
  ggtitle('Buoy A01')

b01_summer %>% 
  filter(mean_temp>=18) %>% 
  group_by(year) %>% 
  tally() %>% 
  ggplot(aes(x=year,y=n))+
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  xlab('Year')+
  ylab('Number of summer days above 18 (C)')+
  ggtitle('Buoy B01')





































