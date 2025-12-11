#Respirometry preliminary EDA

require(here)
require(tidyverse)
require(ggpubr)

#July 15####
july15<-read.csv(here('Respirometry', 'JULY_15_JB.csv'))

str(july15)
july15$Value<-as.numeric(as.character(july15$Value))

july15 %>% 
  filter(sensor_name=='CRAB1_JB') %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 6.5, aes(label = ..eq.label..))+
  ggtitle('Control readings')+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

july15 %>% 
  filter(sensor_name=='CRAB2_JB') %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 6.8, aes(label = ..eq.label..))+
  ggtitle('Experimental readings')+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

#July 16####
july16<-read.csv(here('Respirometry', 'JULY_16_JB.csv'))
july16$Value<- as.numeric(as.character(july16$Value))

str(july16)
levels(july16$sensor_name)


july16 %>% 
  filter(sensor_name=='CONTROL_JB') %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 6.5, aes(label = ..eq.label..))+
  ggtitle('Control readings')+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

#data were weird for the last 1-2 readings, so I took them out for this plot:
july16 %>% 
  filter(sensor_name!='CRAB3_JB', delta_t<1300) %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 6.5, aes(label = ..eq.label..))+
  facet_wrap(~sensor_name, ncol = 3, nrow = 3)+
  ggtitle('Experimental readings')+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

#same plot, but with the weird data:
july16 %>% 
  filter(sensor_name!='CRAB3_JB') %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 5.5, aes(label = ..eq.label..))+
  facet_wrap(~sensor_name, ncol = 3, nrow = 3)+
  ggtitle('Experimental readings-weird data included')+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

#July 18####
july18<-read.csv(here('Respirometry','JULY_18_JB.csv'))

str(july18)

july18 %>% 
  filter(sensor_name!='CRAB3_JB', sensor_name!='CRAB9_JB') %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 5.5, aes(label = ..eq.label..))+
  facet_wrap(~sensor_name)+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

  

#July 20####

july20<- read_xlsx(here('Respirometry', 'JULY_20_JB.xlsx'))

#I messed up and forgot to make a new group on the sensor thing so I am subtracting the first delta_t
#so that dt_new starts at 0
july20<-july20 %>% 
  mutate(dt_new=delta_t-2866.40)

july20 %>%
  ggplot(aes(x=dt_new, y=Value))+
  geom_point()+
  facet_wrap(~SensorName)+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 6.0, aes(label = ..eq.label..))+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  ggtitle('July20')+
  theme_classic()


#July 21####
july21<-read.csv(here('Respirometry','JULY_21_JB.csv'))

july21 %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point()+
  facet_wrap(~SensorName)+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 5.5, aes(label = ..eq.label..))+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()

#July 25####
july25<-read_xlsx(here('Respirometry', 'JULY_25_JB.xlsx'))

july25 %>% 
  ggplot(aes(x=delta_t, y=Value))+
  geom_point()+
  facet_wrap(~meg_id)+
  geom_point(size=3)+
  geom_smooth(method='lm')+
  stat_regline_equation(label.y = 5.5, aes(label = ..eq.label..))+
  xlab('Time (minutes)')+
  ylab('O2 (mg/L)')+
  theme_classic()







