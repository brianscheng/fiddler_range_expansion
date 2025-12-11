##checking larval surivival 6/23/2022

require(here)
require(tidyverse)
require(readxl)
require(lubridate)

#larval survival####
data<-read_xlsx('Larvae survival tracking sheet.xlsx')

#full####
data<-data %>% 
  select(-...8) 

data %>% 
  ggplot(aes(x=water_change_date, y=count))+
  geom_point(size=3, alpha=0.5, position = position_jitter(w = 0.1, h = 0.3))+
  facet_wrap(~population)

data %>% 
  ggplot(aes(x=water_change_date, y=count, color=population))+
  geom_point(size=3, alpha=0.5, position = position_jitter(w = 0.1, h = 0.3))+
  facet_wrap(~group)

str(data)

#7/13/22####
samp.size<- aggregate(data$count, by=list(data$population), FUN=sum)

samp.size %>%
  ggplot(aes(x=Group.1, y=x))+
  geom_bar(stat='identity')+ 
  xlab('population')+
  ylab('Sample Size')+
  theme_classic()

data %>%
  mutate(percent_survival=count/40*100) %>%
  ggplot(aes(x=jar_ID, y=percent_survival, color=population))+
  geom_bar(stat='identity')+
  facet_grid(~population)

data %>%
  mutate(percent_survival=count/40*100) %>%
  ggplot(aes(x=population, y=percent_survival))+
  geom_boxplot()
 
data %>%
  ggplot(aes(x=population, y=group))+
  geom_point(position = position_jitter())+
  coord_flip()
  
  
















#Meg settlement tracking####
#8/3/22
meg<-read_xlsx('Megalopae_tracking_sheet.xlsx')

#sample size per population

meg %>%
  group_by(population) %>% 
  summarise(samp.size=sum(num_meg))

meg %>%
  filter(population=='dennis') %>% 
  print(n=43)


#mean date for all megs- ish
mean.Date(as.Date(meg$date))

#calculating PLD
meg1<-meg %>%
  mutate(pld=difftime(date, date_started)) 

cushman<- meg1 %>%
  filter(population=='cushman')
painter<-meg1 %>% 
  filter(population=='painter')
scituate<-meg1 %>% 
  filter(population=='scituate')
dennis<-meg1 %>% 
  filter(population=='dennis')

#all pops pld weighted average, weighted by the number of megs found
weighted.mean(meg1$pld, meg1$num_meg)

weighted.mean(cushman$pld, cushman$num_meg)
weighted.mean(painter$pld, painter$num_meg)
weighted.mean(scituate$pld, scituate$num_meg)
weighted.mean(dennis$pld, dennis$num_meg)

meg1 %>%
  ggplot(aes(x=population, y=pld))+
  geom_boxplot()

#8/4/22
meg<-read_xlsx('Megalopae_tracking_sheet.xlsx')
data<-read_xlsx('Larvae survival tracking sheet.xlsx')

meg1<-meg %>%
  mutate(pld=difftime(date, date_started)) 

meg1$pld<-as.numeric(as.character(meg1$pld))
str(meg1)

meg1 %>%
  ggplot(aes(x=pld))+
  geom_histogram()+
  facet_wrap(~population)

meg1 %>% 
  group_by(population) %>% 
  summarise(max_pld=max(pld))
which(meg1$pld==52)

data$water_change_date<-as.Date(data$water_change_date)
data$date_started<- as.Date(data$date_started)

data %>% 
  filter(water_change_date=='2022-08-04') %>%
  mutate(age=difftime(water_change_date, date_started)) %>% 
  select(jar_ID, population, count, age) 

meg1 %>% 
  group_by(population) %>% 
  filter(pld>=50)

#code below is weirdly not working- something went wrong with the data expansion and will deal with later
#expanded data NEED TO CLEAN UP LATER- changing to meg1
meg1<- dataset.expanded %>%
  mutate(pld=difftime(date, date_started))
meg1$pld<-as.numeric(as.character(meg1$pld))
str(meg1)

meg1 %>% 
  ggplot(aes(x=pld))+
  geom_histogram(binwidth = 1)+
  facet_wrap(~population)+
  theme_bw()

meg1 %>% 
  filter(jar_id=='CU6') %>% 
  print(n=38)
  
  
  


#8/9/22####
data<-read.csv('Larvae survival tracking sheet.csv')
str(data)
levels(data$population)

today<-data %>% 
  filter(water_change_date=='2022-08-09') %>%
  mutate(age=difftime(water_change_date, date_started)) 

today$age<-as.numeric(as.character(today$age))
today<- as.data.frame(unclass(today), stringsAsFactors=TRUE)
str(today)

today %>% 
  ggplot(aes(x=jar_ID, y=age, color=population))+
  geom_point(size=3)+
  theme_classic()

today%>%
  group_by(population, age) %>%
  summarise(Larvae_count=sum(count))

today %>% 
  group_by(population) %>% 
  summarise(larvae_count=sum(count))
  

  





#8/10/22####
data<- read_xlsx('Larvae survival tracking sheet.xlsx')
str(data)
data<- as.data.frame(unclass(data), stringsAsFactors=TRUE)
data$population<-droplevels(data$population)

today<-data %>% 
  filter(water_change_date>'2022-08-09') %>% 
  mutate(age=difftime(water_change_date, date_started)) 

today$age<-as.numeric(as.character(today$age))
today<- as.data.frame(unclass(today), stringsAsFactors=TRUE)
str(today)

today %>% 
  ggplot(aes(x=jar_ID, y=age, color=population))+
  geom_point(size=3)+
  theme_classic()

today%>%
  group_by(population, age) %>%
  summarise(Larvae_count=sum(count))

today %>% 
  group_by(population) %>% 
  summarise(larvae_count=sum(count))

#meg count
meg<-read_xlsx("Megalopae_tracking_sheet.xlsx")

meg %>% 
  group_by(population) %>% 
  summarise(samp.size=sum(num_meg))

meg %>% 
  group_by(jar_id, population) %>% 
  summarise(samp.size=sum(num_meg)) %>% 
  print(n=33)
  
  
  
  
  
  

