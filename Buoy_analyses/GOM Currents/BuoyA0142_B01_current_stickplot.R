##Buoy analysis- current direction data reading and EDA
#Jordanna Barley
#2020-06-08

require(here)
require(oce)
require(chron)
require(tidyverse)
require(lubridate)
require(ggquiver)

here<-here::here #assigns here function to be the one from here package

source(here('Buoy Analyses', 'BuoyA01_B01_datacleanup.R'))

#Test-using recent current data----------------------------------------------------
current<- read.csv(here('Buoy analyses', 'GOM Currents', 'A0142_aanderaa_tilt_realtime.csv'))
str(current)


current2<- current %>% 
  rename(time=Time.GMT.) %>% 
  rename(current_speed=current_speed.cm.s..2m.) %>% 
  rename(current_direction=current_direction.angular_degrees..2m.) %>% 
  rename(temp=temperature.C..2m.) %>% 
  rename(current_u=current_u.cm.s..2m.) %>% 
  rename(current_v=current_v.cm.s..2m.)

str(current2)
current2$time<-as.POSIXct(as.character(current2$time),  format = '%Y-%m-%d %H:%M')
str(current2)  

#lets see what happens

#current2$time<-chron(as.character(current2$time))

#above line of code does not work. I am just going to use subset to see if this is actually working
#maybe later I can take the average of each day?

current3<-current2[1:200,]
plotSticks(x=current3$time, 
           y=current3$current_speed, 
           u=current3$current_u, 
           v=current3$current_v,
           yscale = 20,
           ylim=c(0,50))

#lets try averaging each day, using aggregate for now

str(current2)


current_mean<-aggregate(current2, by=list(current2$date), FUN=mean) #creating data frame with averages from each day for each variable
current_mean<-current_mean %>% 
  select(-date) %>% #taking out old date column
  rename(date=Group.1) #renaming column from aggregate funtion to new date column

str(current_mean)

current_mean$date<-as.Date(current_mean$date)
range(current_mean$current_speed)

#Stick plot where origin of each arrow is the average current velocity for that day
plotSticks(x=current_mean$date, 
           y=current_mean$current_speed, 
           u=current_mean$current_u, 
           v=current_mean$current_v,
           yscale = 10,
           ylim=c(0,70), 
           ylab = 'Average current velocity (cm/s)',
           xlab='Date')

#Stick plot where all arrows have an origin of 0
plotSticks(x=current_mean$date, 
           u=current_mean$current_u, 
           v=current_mean$current_v,
           yscale = 55,
           ylab= 'Average relative current velocity',
           xlab='Date')

plotSticks(x=current_mean$date, 
           y=current_mean$current_speed, 
           u=current_mean$current_u, 
           v=current_mean$current_v,
           yscale = 10,
           ylim=c(0,70), 
           ylab = 'Average current velocity (cm/s)',
           xlab='Date')

#Historical data from Buoys A01 and B01------------------------------------------------------------

summary(a01)
summary(b01)

#aggregate by day because of the volume of observations per day

#Buoy A01

#creating data frame to average each variable by day
a01_mean<- a01 %>%
  group_by(date) %>% 
  summarize(mean_speed=mean(current_speed),
            mean_direction=mean(current_direction),
            mean_temp=mean(temp),
            mean_u=mean(current_u),
            mean_v=mean(current_v))
str(a01_mean)
a01_mean$date<- as.Date(a01_mean$date)
a01_mean$year<-substring(a01_mean$date,1,4)#extracting year from each row and creating a new column

#can now use daily mean data frame for plotting

#PlotSticks needs finite ylim values, so checking what the range of mean_speed is
range(a01_mean$mean_speed)
sum(is.na(a01_mean$mean_speed)) #apparantly we have some NAs here
a01_mean<-na.omit(a01_mean) #getting rid of NAs
range(a01_mean$mean_speed)

#Stick plot where the origin of each arrow in the daily mean velocity
  plotSticks(
    x=a01_mean$date,
    y=a01_mean$mean_speed,
    u=a01_mean$mean_u,
    v=a01_mean$mean_v,
    yscale = 15,
    ylim=c(0,100)
  )

#stick plot where the origin for all arrows is 0
plotSticks(
  x=a01_mean$date, 
  u=a01_mean$mean_u, 
  v=a01_mean$mean_v,
  yscale = 55,
  ylab= 'Average relative current velocity',
  xlab='Date') #yikes, maybe we can go by week instead?

#facet by year
a01_mean$year<-factor(a01_mean$year)
a01_mean %>% #this does not work: I think that plotSticks does not work well with the tidyverse
  filter(year==2001) %>% 
  plotSticks(
    x=date, 
    u=mean_u, 
    v=mean_v,
    yscale = 55,
    ylab= 'Average relative current velocity',
    xlab='Date')

a01_mean_01<-filter(a01_mean, year==2001)
plotSticks(
  x=a01_mean_01$date, 
  u=a01_mean_01$mean_u, 
  v=a01_mean_01$mean_v,
  yscale = 55,
  ylab= 'Average relative current velocity',
  xlab='Date')

##Current reversal calculation
#trying to figure out what degree means
a01_mean_reversal<- a01_mean %>% 
  filter(mean_v>0) #takes out all southward current data 
plotSticks(
  x=a01_mean_reversal$date, 
  u=a01_mean_reversal$mean_u, 
  v=a01_mean_reversal$mean_v,
  yscale = 55,
  ylab= 'Average relative current velocity',
  xlab='Date') #test

#I don't think plotSticks plays well with the tidyverse, unfortunately
a01_mean_reversal01<- a01_mean_reversal %>% 
  filter(year=='2001')
plotSticks(
  x=a01_mean_reversal01$date, 
  u=a01_mean_reversal01$mean_u, 
  v=a01_mean_reversal01$mean_v,
  yscale = 55,
  ylab= 'Average relative current velocity',
  xlab='Date') #test to look at one year, for now

#lets sum the number of of days for each year there was a reversal and see if it has increased over time: 
#first, the full year
a01_mean_reversal %>% 
  group_by(year) %>% 
  tally() %>% 
  ggplot(aes(x=year, y=n))+
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  ylab('Number of days per year of current reversal')+
  xlab('Year')

#looking into 2014, 2018, and 2019
#2014
a01_mean_reversal %>% 
  filter(year=='2014') #only 19 days
a01_mean %>% 
  filter(year=='2014') #missing several months of data overall, might throwout
#2018
a01_mean_reversal %>% 
  filter(year=='2018') #30 days in current reversal 
a01_mean %>% 
  filter(year=='2018') %>% 
  print(n=270) #ends in september
#2019
a01_mean_reversal %>% 
  filter(year==2019) #50 days
a01_mean %>% 
  filter(year==2019) %>% 
  print(n=179) #starts in June

##Below is an easier way to do what I was trying to do above

#taking a look at which months are missing from each year/summer
test<- a01_mean %>% 
  group_by(month=month(date)) 
test$month<-as.integer(test$month)

test %>% 
  group_by(year) %>% 
  distinct(month) %>% 
  print(n=203) #gives which months are present in each year

#do above for just years 2014, 2018, and 2019
test %>% 
  filter(year==2014|year==2018|year==2019) %>% 
  group_by(year) %>% 
  distinct(month) %>% 
  print(n=21)
#2014: June-Dec
#2018: Jan-Sept
#2019: June-Nov
#we can use all three for summer analysis, however may need to be taken out of full year plot
a01_mean_reversal$year<-as.numeric(a01_mean_reversal$year)
a01_mean_reversal %>% 
  filter(year!=2014) %>% 
  filter(year!=2018) %>% 
  filter(year!=2019) %>% 
  group_by(year) %>% 
  tally() %>% 
  ggplot(aes(x=year, y=n))+
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  ylab('Number of days per year of current reversal')+
  xlab('Year')


#now lets just do the summers
a01_mean_reversal$date<-ymd(a01_mean_reversal$date)
a01_mean_reversal %>% 
  filter(year!=2001) %>% #took out 2001 because dataset starts in July
  group_by(month=month(date)) %>% 
  filter(month>=6) %>% 
  filter(month<=8) %>% 
  group_by(year) %>% 
  tally() %>% 
  ggplot(aes(x=year, y=n))+
  geom_point()+
  geom_smooth(method='lm')+
  theme_classic()+
  xlab('Year')+
  ylab('Number of summer current reversal days')


#lets facet this by year- using geom_quiver
a01_mean$year<-substring(a01_mean$date,1,4) #creating a year column so that the data can be faceted
a01_mean %>% 
  filter(year==2001) %>% 
  ggplot(aes(x=date, y=mean_speed, u=mean_u, v=mean_v))+
  geom_quiver(rescale = TRUE)
  
#can I group by week?

a01_mean %>% 
  group_by(week=week(date)) #yes

a01_weekmean<- a01_mean %>% 
  group_by(week=week(date)) %>% 
  summarise(mean_speed=mean(mean_speed),
            mean_direction=mean(mean_direction),
            mean_temp=mean(mean_temp),
            mean_u=mean(mean_u),
            mean_v=mean(mean_v)) #Date is not trasnferred here, will have to fix later
#currently, this does not do what I want it to

##Event Finder code: figuring out duration of reversals-------------------------------------------

#parameters (things to change depending on desired outcome)
threshold = 0                               #set threshold value
index<-which(a01_mean$mean_v >= threshold)  #index of all values greater than threshold (we want greater than
                                            #threshold because positive mean_v means reversal)

#general solution
l <- length(index)                          #calculate length
index2<-which((index[2:l]- index[1:l-1])>1) #holds the end time of each event
l2 <- length(index2)                        #calculate length of end points

eventDurations<- a01_mean$date[index[index2[1]]] - a01_mean$date[index[1]] 
#index has indices of elements from orginal dataframe
#index2 has indices of the elements of index (which are the endpoints of each event)

for (i in 2:l2)
{
  eventDurations[i]<- a01_mean$date[index[index2[i]]] - a01_mean$date[index[index2[i-1]+1]] #this has the length of time for each event
} 
eventDurations[l2+1] <- a01_mean$date[index[index2[l2]]] - a01_mean$date[index[index2[l2-1]+1]] #this is the last event (because it can't find all of them)

#results
eventDurations         #prints vector of event lengths, here they are length = 2
length(eventDurations) #number of events
plot(eventDurations)
#curently (6/25/20) I have calculated the length of the reversal events but I have not been able to keep the dates of those events for ploting purposes






















