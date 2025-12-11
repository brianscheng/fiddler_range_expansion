###Minuca EDA

require(here)
require(R2admb)
require(glmmADMB)
require(lubridate)
source(here('PLD','R Code','00_dataclean.R')) #calling environmental vars 

#Dataset annotation: 
#data- all PLD data from all years
#larvae- larvae survival data from 2022
#minuca03- PLD data for 2003
#minuca04- PLD data for 2004
#minuca19- PLD data for 2019
#minuca22- PLD data for 2022


#2022 data####
#histogram wrap of pld by population
minuca22 %>%
  ggplot(aes(x=pld))+
  geom_histogram()+
  facet_wrap(~population)
  
#looking at the spread of pld by population with mean
minuca22 %>% 
  ggplot(aes(x=population, y=pld, color=population))+
  geom_point(position='jitter', alpha=0.5)+
  geom_pointrange(mapping = aes(x = population, y = pld),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se, 
                  size = 1, 
                  fatten = 2)+
  coord_flip()+
  theme_classic()
  
#difference in pld by date started?
minuca22$date_started<-factor(minuca22$date_started)
minuca22 %>% 
  ggplot(aes(x=date_started, y=pld, color=date_started))+
  geom_point(position='jitter')+
  facet_wrap(~population, scales = 'free')+
  theme(axis.text.x = element_text(angle = 45))

minuca22 %>% 
  ggplot(aes(x=date_started, y=pld, color=population))+
  geom_jitter(height = 2, width = 1)+
  coord_flip()
minuca22$date_started<-as.factor(minuca22$date_started)
minuca22 %>% 
  mutate(date_started2=case_when(date_started='2022-06-13'~'6/13', 
                                 date_started='2022-06-14'~'6/14', 
                                 date_started='2022-06-15'~'6/15', 
                                 date_started='2022-06-16'~'6/16', 
                                 date_started='2022-06-17'~'6/17', 
                                 date_started='2022-06-19'~'6/19', 
                                 date_started='2022-05-20'~'6/20', 
                                 date_started='2022-06-21'~'6/21', 
                                 date_started='2022-06-22'~'6/22', 
                                 date_started='2022-06-23'~'6/23', 
                                 date_started='2022-06-24'~'6/24'))
  ggplot(aes(x=date_started, y=pld, color=date_started))+
  geom_boxplot()+
  geom_jitter(height=1, width=0.5, alpha=0.4)+
  facet_wrap(~population, scales = 'free_x')+
  theme(legend.position = 'none')
  


#difference in pld by jar
minuca22$jar_id<-as.factor(minuca22$jar_id)
minuca22$jar_id<-as.character(minuca22$jar_id)
minuca22 %>%
  filter(jar_id!='PA7') %>% #getting rid of jar PA7 because there was only one meg 
  mutate(jar=case_when(
    endsWith(jar_id, '1') ~ '1', 
    endsWith(jar_id, '2') ~ '2', 
    endsWith(jar_id, '3') ~ '3', 
    endsWith(jar_id, '4') ~ '4', 
    endsWith(jar_id, '5') ~ '5', 
    endsWith(jar_id, '6') ~ '6',
    endsWith(jar_id, '7') ~ '7', 
    endsWith(jar_id, '8') ~ '8', 
    endsWith(jar_id, '9') ~ '9', 
    endsWith(jar_id, '10')~'10', 
    endsWith(jar_id, '11')~'11')) %>% 
  mutate_at(c('jar'), as.factor)%>% 
  ggplot(aes(x=jar, y=pld, color=jar))+
  #geom_point(alpha=0.3)+
  geom_jitter(alpha=0.5, height = 2, width = 0.3)+
  geom_pointrange(mapping = aes(x = jar, y = pld),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se, 
                  size = 1, 
                  fatten = 2)+
  facet_wrap(~population, scales = 'free_x')+
  xlab('Jar')+
  ylab('PLD')+
  theme(legend.position = 'none')
 


#2019 data####
str(minuca19)
minuca19$PLD<-as.numeric(minuca19$PLD)
#histograms
minuca19 %>%
  ggplot(aes(x=PLD))+
  geom_histogram(bins = 15)+
  facet_wrap(~Population)

#spread of pld by population with mean
minuca19 %>% 
  ggplot(aes(x=Population, y=PLD, color=Population))+
  geom_point(position = 'jitter', alpha=0.5)+
  geom_pointrange(mapping = aes(x = Population, y = PLD),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se, 
                  size = 1, 
                  fatten = 2)+
  coord_flip()

#pld by start date
minuca19 %>% 
  ggplot(aes(x=Experiment.Start.Date, y=PLD, color=Experiment.Start.Date))+
  geom_point()+
  geom_jitter(height = 2, width = 0.5)+
  facet_wrap(~Population)

#pld by jar
minuca19$ID.Number<-as.factor(minuca19$ID.Number)

minuca19<-minuca19 %>%                        #rename population names for clarity
  mutate(population=recode(Population, 
                           UGL='Gloucester', 
                           UHA='Harwich', 
                           UNS='Scituate', 
                           UWD='Dennis', 
                           UWT='Wellfleet'))

minuca19 %>%
  ggplot(aes(x=ID.Number, y=PLD, color=ID.Number))+
  geom_point(position = 'jitter', alpha=0.5)+
  facet_grid(~population, scales = 'free_x')+
  geom_point(data=minuca19 %>% 
               group_by(ID.Number, population) %>% 
               summarise(mean_pld=mean(PLD)), 
             mapping = aes(x=ID.Number, y=mean_pld), 
             size=3)
  


#2004 data- Sanford et al. 2006####
#all larvae in experiment were spawned on the same

minuca04<- minuca04 %>% #renaming population names
  mutate(population=recode(population, C='Scituate', 
                           D='Dennis', 
                           DX='Duxbury', 
                           H='Harwich', 
                           W='Welfleet'))

mean(minuca04$pld) #38.26991- mean pld

#histogram of pld
minuca04 %>% 
  ggplot(aes(x=pld))+
  geom_histogram()+
  geom_vline(xintercept = 38.26991, color = 'blue', size = 1.5)

#histogram of pld by population
minuca04 %>% 
  ggplot(aes(x=pld))+
  geom_histogram()+
  facet_wrap(~population)+
  geom_vline(data = minuca04 %>% 
               group_by(population) %>% 
               summarise(mean_pld=mean(pld)),
             color = 'blue', size = 1.5, 
             aes(xintercept = mean_pld))

#PLD by population with mean PLD
minuca04 %>% 
  ggplot(aes(x=population, y=pld, color=population))+
  geom_jitter(height=2, width=0.5, alpha=0.3)+
  coord_flip()+
  theme_classic()+
  theme(legend.position = 'none')+
  geom_pointrange(mapping = aes(x = population, y = pld),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se, 
                  size = 1, 
                  fatten = 2)

#PLD by jar and population
minuca04$mom<-as.factor(minuca04$mom)
minuca04 %>% 
  ggplot(aes(x=mom, y=pld, color=mom))+
  geom_jitter(height = 2, weight=0.3, alpha=0.4)+
  facet_grid(~population, scales = 'free_x')+
  geom_point(data = minuca04 %>% 
               group_by(population, mom) %>% 
               summarize(mean_pld=mean(pld)), 
             mapping = aes(x=mom, y=mean_pld), 
             size = 3)+
  theme(legend.position = 'none')+
  ylab('PLD')+
  xlab('Jar')+
  geom_pointrange(mapping = aes(x = mom, y = pld),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se,
                  size = 1, 
                  fatten = 2)



            

#2003 data- Sanford et al. 2006####

mean(minuca03$pld) #mean= 23.86026

#pld hisotgram
minuca03 %>% 
  ggplot(aes(x=pld))+
  geom_histogram()+
  geom_vline(xintercept = 23.86026, color = 'blue', size = 1.5)

#pld histogram by population
minuca03 %>% 
  ggplot(aes(x=pld))+
  geom_histogram()+
  facet_grid(rows = vars(population)) + 
  geom_vline(data = minuca03 %>% 
               group_by(population) %>% 
               summarise(mean_pld=mean(pld)),
             color = 'blue', size = 1.5, 
             mapping = aes(xintercept = mean_pld))

#pld by population
minuca03 %>% 
  ggplot(aes(x=population, y=pld, color=population))+
  geom_jitter(height = 2, width = 0.3, alpha=0.4)+
  geom_pointrange(mapping = aes(x = population, y = pld),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se, 
                  size = 1, 
                  fatten = 2)+
  coord_flip()
  

#pld by jar and population
minuca03 %>% 
  ggplot(aes(x=jar, y=pld, color=jar))+
  geom_jitter(height = 2, width = 0.3, alpha=0.4)+
  facet_wrap(~population, scales = 'free_x')+
  geom_point(data=minuca03 %>% 
               group_by(population, jar) %>% 
               summarise(mean_pld=mean(pld)), 
             mapping = aes(x=jar, y=mean_pld), 
             size=3)+
  geom_pointrange(mapping = aes(x = jar, y = pld),
                  stat = "summary",
                  fun.ymin = min,
                  fun.ymax = max,
                  fun.y = mean_se, 
                  size = 1, 
                  fatten = 2)
  



#All years####

data$year<-as.factor(data$year)

data %>% 
  ggplot(aes(x=population, y=pld, color=population))+
  geom_jitter(height = 2, width=0.3, alpha=0.3)+
  facet_wrap(~year, scales = 'free_x')

data %>% 
  ggplot(aes(x=population, y=pld, color=population))+
  geom_boxplot()+
  facet_wrap(~year, scales = 'free_x')

#general histogram
data %>% 
  ggplot(aes(x=pld))+
  geom_histogram()+
  facet_wrap(~year)

#looking at Dennis- all years

data %>% 
  filter(population=='Dennis') %>% 
  ggplot(aes(x=year, y=pld))+
  geom_boxplot()

#looking at Scituate-all years

data %>% 
  filter(population=='Scituate') %>% 
  ggplot(aes(x=year, y=pld))+
  geom_boxplot()

#pld relationship between dennis and scituate across 15 years

data %>% 
  filter(population=='Dennis' | population=='Scituate') %>% 
  ggplot(aes(x=population, y=pld))+
  geom_boxplot()+
  facet_grid(~year)



#surival by jar and population
larvae %>% 
  ggplot(aes(x=water_change_date, y=count, color=jar_ID))+
  geom_jitter(height = 2, width = 2, alpha=0.5, size=1.5)+ 
  facet_wrap(~population)+
  geom_line(size=1)+
  ylab('Larvae count')+
  xlab('Date')+
  theme_bw()+
  theme(legend.position = 'none')






