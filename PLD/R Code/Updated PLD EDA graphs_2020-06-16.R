##PLD graphs for NSF dispersal proposal
#Jordanna Barley
#2020-06-16

require(here)
require(tidyverse)
require(plotrix)
require(viridis)

uca<-read.csv(here('PLD','Data','sanford_barley_combined.csv'))
head(uca)
levels(as.factor(uca$mom))
str(uca)
uca$mom<-as.factor(uca$mom)
uca$year<-as.factor(uca$year)

#Boxplot of PLD for each population with mean PLD for each jar overlayed-----------------------------

jar_mean<- uca %>% 
  group_by(year, population, mom) %>% 
  summarise(mean_pld=mean(pld), sem=std.error(pld)) %>% 
  ungroup %>% 
  mutate(population=factor(population, levels=c('Wellfleet','Dennis','Harwich','Duxbury','Scituate','Gloucester'))) 
  
  


#data from 2019
uca %>% 
  filter(year==2019) %>% 
  ggplot(aes(x=population, y=pld))+
  geom_boxplot(outlier.shape = NA)+
  geom_point(data=jar_mean %>% 
               filter(year==2019), 
             aes(x=population, y=mean_pld, color='red'))+
  theme_classic()+
  xlab('Population')+
  ylab('Pelagic Larval Duration (Days)')

jar_mean %>% 
  filter(year==2019) %>% 
  ggplot(aes(x=population, y=mean_pld, color=population))+
  scale_color_viridis(discrete = TRUE)+
  geom_pointrange(aes(ymin=mean_pld-sem, ymax=mean_pld+sem), position = position_jitter())+
  coord_flip()+
  theme_classic()+
  theme(legend.position = 'none')+
  xlab('Population')+
  ylab('Pelagic Larval Duration (Days)')


#data from 2019 and 2004
uca %>% 
  filter(year==2004|year==2019) %>% 
  ggplot(aes(x=population, y=pld, color=year))+
  geom_boxplot(width=0.75, outlier.shape = NA)+
  geom_point(data=jar_mean %>% 
               filter(year==2004|year==2019), 
             aes(x=population, y=mean_pld, color=year),
             position = position_dodge(width = 0.75))+
  theme_classic()+
  ylab('Pelagic Larval Duration (days)')+
  xlab('Population')

#Data from 2003

uca %>% 
  filter(year==2003) %>% 
  ggplot(aes(x=population, y=pld))+
  geom_boxplot(width=0.75, outlier.shape = NA)+
  geom_point(data=jar_mean %>% 
               filter(year==2003),
             aes(x=population, y=mean_pld),
             position = position_dodge(width = 0.75))+
  theme_classic()+
  ylab('Pelagic Larval Duration (Days)')+
  xlab('Population')














