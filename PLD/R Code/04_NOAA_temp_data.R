### Temperature grabbing and plotting

require(here)
require(rnoaa)
require(leaflet)
require(lubridate)
source(here('PLD','R Code','00_dataclean.R'))

#rnoaa package code from Luke- not working right now####

options(noaakey= 'gisQaugcpMgQzrwhiBmOLCSSXaunpYno')
x<-buoy_stations()
leaflet(data = na.omit(x))
leaflet::addTiles() %>%
  leaflet::addCircles(~lon, ~lat, opacity = 0.5)
buoys(dataset = 'stdmet')  
data<-buoy(dataset= 'stdmet', buoyid = 44013, year = 2000)

data<-as.data.frame(do.call(cbind, data$data)) #convert to data frame

data$time<-gsub('[TZ]',' ',data$time) #taking out the T and Z and adding a space so that its in right format

data$time<- as.POSIXct(data$time,format="%Y-%m-%d %H:%M:%S") #converting to date/time object
str(data)

data %>% 
  filter(time >'2000-04-30 23:00:00', 
         time <='2000-09-30 23:00:00') %>% 
  select(time, lat, lon, sea_surface_temperature)

#right now, the rnoaa package seems to be only able to pull data from one year at a time
#for loop to pull all of the data and subset it for the summer moneths only

x= c(2000:2021) #years I want to pull data for
sst<-data[0,]

for(i in x) {
  data<-buoy(dataset= 'stdmet', buoyid = 44013, year = i)

  data<-as.data.frame(do.call(cbind, data$data)) #convert to data frame

  data$time<-gsub('[TZ]',' ',data$time) #taking out the T and Z and adding a space so that its in right format

  data$time<- as.POSIXct(data$time,format="%Y-%m-%d %H:%M:%S") #converting to date/time object

  sst<-rbind(sst, data)
}

str(sst)
sst$lat<-as.numeric(as.character(sst$lat))
sst$lon<-as.numeric(as.character(sst$lon))
sst$sst<-as.numeric(as.character(sst$sea_surface_temperature))

sst<-sst %>% 
  select(time, lat, lon, sst) %>% 
  mutate(year=lubridate::year(time), 
         month=lubridate::month(time), 
         day=lubridate::day(time))
#sst$year<-as.factor(sst$year)
#sst$month<-as.factor(sst$month)
#sst$day<-as.factor(sst$day)
#str(sst)

summer<- sst %>% 
  filter(month >=5, 
         month <=9) %>% 
  mutate(date=as.Date(time),
         month_name=)
 
str(summer)

summer %>%                          #general plot
  ggplot(aes(x=time, y=sst))+
  geom_point()

summer %>% 
  group_by(date, month) %>% 
  summarise(daily_mean=mean(sst)) %>% 
  ggplot(aes(x=date, y=daily_mean, color=month))+
  geom_point()

summer %>% 
  group_by(date,year, month) %>% 
  summarise(daily_mean=mean(sst)) %>% 
  filter(daily_mean >=18) %>%
  group_by(year) %>% 
  summarise(n=n()) %>% 
  ggplot(aes(x=year, y=n))+
  geom_point()+
  geom_smooth(method = 'lm')+
  labs(x='Year', 
       y='Number of above 18C', 
       title = 'Number of days per summer with mean temp above 18C')

#checking into 2011
summer %>% 
  filter(year==2011) %>% 
  ggplot(aes(x=time, y=sst))+
  geom_point()
summer %>% 
  filter(year==2021) %>% 
  ggplot(aes(x=time, y=sst))+
  geom_point()

options(noaakey='gisQaugcpMgQzrwhiBmOLCSSXaunpYno')
ncdc_datatypes()












