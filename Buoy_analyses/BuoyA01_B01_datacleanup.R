##Buoy A01 and B01 environmental variables and data clean up
#Jordanna Barley
#2020-06-09

require(here)
require(tidyverse)

select<- dplyr::select

#loading historical data
a01<-read.csv(here('Buoy analyses','GOM currents','A01_aanderaa_o2_historical.csv'))


a01<- a01 %>% 
  rename(time=Time.GMT.) %>% #changing annoying names to sensible names
  rename(current_speed=current_speed.cm.s..2m.) %>% 
  rename(current_direction=current_direction.angular_degrees..2m.) %>% 
  rename(temp=temperature.C..2m.) %>% 
  rename(current_u=current_u.cm.s..2m.) %>% 
  rename(current_v=current_v.cm.s..2m.) %>% 
  select(1:7) #getting rid of dummy variables
 
#Time gets readin weird, have to change format so it recognizes that it is a date and time column
a01$time<-as.POSIXct(as.character(a01$time), format = '%Y-%m-%d %H:%M')
a01$date<-as.Date(a01$date)


b01<-read.csv(here('Buoy analyses', 'GOM currents', 'B01_aanderaa_historical.csv'))
b01<- b01 %>% 
  rename(time=Time.GMT.) %>% #changing annoying names to sensible names
  rename(current_speed=current_speed.cm.s..2m.) %>% 
  rename(current_direction=current_direction.angular_degrees..2m.) %>% 
  rename(temp=temperature.C..2m.) %>% 
  rename(current_u=current_u.cm.s..2m.) %>% 
  rename(current_v=current_v.cm.s..2m.)

#same as above, changing the format of time column
b01$time<-as.POSIXct(as.character(b01$time), format = '%Y-%m-%d %H:%M')
b01$date<-as.Date(b01$date) #making sure date solumn is right format


#getting rid of NAs
sum(is.na(a01$temp))
sum(is.na(b01$temp))

a01<-na.omit(a01)
b01<-na.omit(b01)

