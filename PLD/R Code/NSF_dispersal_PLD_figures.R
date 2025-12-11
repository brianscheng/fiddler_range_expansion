###Plots for dispersal grant
require(here)
require(tidyverse)
require(usmap)
require(raster)
require(maps)
require(mapdata)
require(viridis)
require(lubridate)
require(plotrix)
require(gridExtra)
require(ggpubr)

crab<-read.csv(here('PLD','Data','uca_sesarma_survival.csv')) #survival data for figure 2a
minuca<-read.csv(here('PLD','Data','erics data','Sanford_Uca_2003_long_format.csv'))
sesarma<- read.csv(here('PLD','Data','Sesarma Development Data Expanded.csv'))
crab1<-read.csv(here('PLD','Data','Uca_brooding_Sanford.csv'))
crab1<- crab1 %>% 
  dplyr::select(site, sampling_start_date, ovig, total, percent_brooding) %>% 
  drop_na()

#Figure 1-----------------------------------------------------------------
#Map of the Gulf of Maine
us<-getData('GADM',country='US',level=1)
#plotting maps always takes a minute
#played around a little to get the different options with white space
plot(us, xlim=c(-69.4,-68.6), ylim=c(41.5, 44.0), col='gray80',border='gray40',axes=T,las=1)

jpeg(file= here('Output', 'Plots','GOM_map.jpg'), width = 1024, height = 768)
plot(us, xlim=c(-71.5,-69), ylim=c(41.2, 44.0), col='gray80',border='gray40',axes=T,las=1)
dev.off()

#Figure 2a----------------------------------------------------------------
#Survival for Minuca and Sesarma across temperature
#start with number of megalopae settled at each temperature
str(crab)
crab$treatment<-factor(crab$treatment, levels=c('10','14','16','18','20','22','24','26'))

#total number of megalopae for each species across temperature treatment
png('minuca_sesarma_survival.png', height = 900, width = 900)
crab %>% 
  group_by(species, treatment) %>% 
  summarise(count=sum(count)) %>% 
  ggplot(aes(x=treatment, y=count, fill=species))+
  geom_bar(stat='identity', position = 'dodge')+
  scale_fill_discrete(drop=FALSE)+ 
  scale_x_discrete(drop=FALSE)+
  theme_classic()+
  theme(text=element_text(size=26))+
  ylab('Number of megalopae')+
  xlab('Temperature treatment (C)')
dev.off()

#proportional survival per jar for each species across temperature treatment

png('minuca_sesarma_propsurvival_jar.png', height = 900, width = 900) #using this one!!
crab %>% 
  mutate(prop_survival=count/40) %>% 
  group_by(species, treatment, mom) %>% 
  ggplot(aes(x=treatment, y=prop_survival, fill=species))+
  geom_boxplot()+
  geom_point(aes(x=treatment, y=prop_survival, fill=species), 
             size=2, shape=21, position = position_dodge(width = 0.75))+
  scale_fill_discrete(drop=FALSE)+ 
  scale_x_discrete(drop=FALSE)+
  ylab('Proportional survival')+
  xlab('Temperature Treatment (\u00B0C)')+
  theme_classic()+
  scale_fill_grey()+
  theme(text=element_text(size=26))
dev.off()

#currently, this has some greater than 100% for minuca

#boxplot
png(file=here('Output','Plots','minuca_sesarma_propsurvival_jar.png', height = 900, width = 900))
crab %>% 
  mutate(prop_survival=count/40) %>% #creates new column for proportional survival
  mutate(prop_survival=replace(prop_survival, prop_survival>1, 1)) %>%  #makes sure that all proportions above 1 are 1
  ggplot(aes(x=treatment, y=prop_survival, fill=species))+
  geom_boxplot()+
  geom_point(aes(x=treatment, y=prop_survival, fill=species), 
             size=2, shape=21, position = position_dodge(width = 0.75))+
  scale_fill_discrete(drop=FALSE)+ 
  scale_x_discrete(drop=FALSE)+
  ylab('Proportional survival')+
  xlab('Temperature Treatment (\u00B0C)')+
  theme_classic()+
  theme(text=element_text(size=26))
dev.off()

#proportional survival for total amount of larvae
png('minuca_sesarma_propsurvival_total.png', height = 900, width = 900)
crab %>% 
  group_by(treatment, population) %>% 
  mutate(jar_number= length(count)) %>% 
  mutate(tot_propsurvival=count/(jar_number*40)) %>% 
  ggplot(aes(x=treatment, y=tot_propsurvival, fill=species))+
  geom_boxplot()+
  geom_point(aes(x=treatment, y=tot_propsurvival, fill=species), 
             shape=21, size=2, position = position_dodge(width = 0.75))+
  scale_fill_discrete(drop=FALSE)+ 
  scale_x_discrete(drop=FALSE)+
  theme_classic()+
  theme(text=element_text(size=26))+
  ylab('Total proportional survival')+
  xlab('Temperature Treatment (\u00B0C)')
dev.off()

##this one##
#geom_point


png(file=here('Output','Plots','minuca_sesarma_propsurvival_jar_new.png', height = 900, width = 900))
crab %>% 
  mutate(prop_survival=count/40) %>% #creates new column for proportional survival
  mutate(prop_survival=replace(prop_survival, prop_survival>1, 1)) %>%  #makes sure that all proportions above 1 are 1
  ggplot(aes(x=treatment, y=prop_survival, color=species))+
  geom_point(aes(x=treatment, y=prop_survival), 
             size=3, position = position_dodge(width = 0.75), alpha=0.2)+
  scale_color_manual(values = c('blue','green'))+
  scale_fill_discrete(drop=FALSE)+ 
  scale_x_discrete(drop=FALSE)+
  stat_summary_bin(fun.args = list(mult=1), size=1.5, position=position_dodge(width=0.75))+
  scale_y_continuous(limits = c(0,1))+
  ylab('Proportional survival')+
  xlab('Temperature (\u00B0C)')+
  theme_classic()+
  theme(text=element_text(size=26))
dev.off()



#Figure 2b----------------------------------------------------------------
str(minuca)
minuca$temperature<- factor(minuca$temperature)

#start by graphing just minuca PLD
minuca %>% 
  ggplot(aes(x=temperature, y=pld))+
  geom_boxplot()

#Sesarma PLD
str(sesarma)
sesarma$treatment<-factor(sesarma$treatment)

sesarma %>% 
  ggplot(aes(x=treatment, y=pld))+
  geom_boxplot()

#together
#first need to combine datasets
sesarma<- sesarma %>% 
  dplyr::select(treatment, population, mom, pld) %>% 
  rename(temperature=treatment) %>% 
  add_column(species='Sesarma')

minuca<- minuca %>% 
  dplyr::select(temperature, site, mother.ID, pld) %>% 
  rename(population=site, mom=mother.ID) %>% 
  add_column(species='Minuca')

data<-bind_rows(minuca, sesarma) #making one dataframe
dim(data) #checking to make sure currect number of rows and columns
str(data)
data$species<- factor(data$species, levels = c('Minuca', 'Sesarma'))
data$population<- factor(data$population)
data$temperature<- factor(data$temperature, levels=c('10','14','16','18','20','22','24','26'))
data %>% 
  mutate(population2=recode(population,
                            'Scituate'='Edge',
                            'Dennis'='Interior',
                            'SWD'='Interior',
                            'SPT'='Edge')) %>% 
  ggplot(aes(x=temperature, y=pld, color=species, shape=population2))+
  geom_point(alpha=0.4, position=position_jitter())+
  stat_summary_bin(fun.args = list(mult=5), fun.data = 'mean_se', geom='pointrange', size=0.85, position='jitter')+
  theme_classic()+
  ylab('Pelagic larval duration(days)')+
  xlab('Temperature Treatment (\u00B0C)')
#currently not sure if I trust the SEM bars

data$temperature<-as.integer(as.character(data$temperature))

##This one!!
data %>% 
  mutate(population2=recode(population,
                            'Scituate'='Edge',
                            'Dennis'='Interior',
                            'SWD'='Interior',
                            'SPT'='Edge')) %>% 
  ggplot(aes(x=temperature, y=pld, color=species, shape=population2))+
  geom_point(alpha=0.4, position=position_dodge(width=0.75))+
  stat_summary_bin(fun.args = list(mult=5), fun.data = 'mean_se', geom='pointrange', size=0.85, position=position_dodge(width = 0.75))+
  scale_x_continuous(breaks=c(18,20,22,24,26))+
  scale_color_manual(values = c('blue','green'))+
  theme_classic()+
  ylab('Pelagic larval duration (d)')+
  xlab('Temperature(\u00B0C)')+ 
  labs(shape='Population', color='Species')+
  theme(text=element_text(size=26))

data %>% 
  mutate(population2=recode(population,
                                   'Scituate'='Edge',
                                   'Dennis'='Interior',
                                   'SWD'='Interior',
                                   'SPT'='Edge')) %>% 
  group_by(temperature, species, population2) %>% 
  summarise(mean_pld=mean(pld), sem=std.error(pld)) %>% 
  ggplot(aes(x=temperature, y=mean_pld, color=species))+
  geom_line(aes(linetype=population2), size=1.2)+
  geom_point(aes(shape=population2), size=3.5)+
  geom_errorbar(aes(ymin=mean_pld-sem, ymax=mean_pld+sem), width=0.2)+
  scale_color_manual(values = c('blue','green'))+
  theme_classic()+
  ylab('Pelagic larval duration (d)')+
  xlab('Temperature(\u00B0C)')+ 
  theme(text=element_text(size=26), legend.position = 'none')
  

#extras
data %>% 
  ggplot(aes(x=temperature, y=pld, color=species))+
  geom_point(alpha=0.3, position=position_dodge(width=0.75))+
  stat_summary_bin(fun.args = list(mult=5), 
                   fun.data = 'mean_se', 
                   geom='pointrange', 
                   size=0.85, 
                   position=position_dodge(width=0.75), 
                   shape=17)+
  #geom_smooth(method = 'loess', se=FALSE)+
  scale_x_continuous(breaks=c(18,20,22,24,26))+
  scale_color_viridis(discrete = TRUE)+
  theme_classic()+
  ylab('Pelagic larval duration(days)')+
  xlab('Temperature Treatment (\u00B0C)')+
  labs(color='Species')+
  theme(text=element_text(size=26))

data %>% 
  group_by(temperature, species) %>% 
  summarise(mean_pld=mean(pld))

#plot
data %>% 
  ggplot(aes(x=temperature, y=pld, fill=species))+
  geom_boxplot()+
  xlab('Temperature treatment (\u00B0C)')+
  ylab('Pelagic larval duration (days)')+
  theme_classic()+
  theme(text=element_text(size=26))

#Stacked plot: Figure 4----------------------------------------------------------

#spawning data
spawn<- read.csv(here('PLD','Data','Uca_brooding_Sanford.csv'))
spawn<- spawn %>% 
  dplyr::select(site, sampling_start_date, ovig, total, percent_brooding) %>% 
  drop_na()

#temp data and current data
source(here('Buoy Analyses', 'BuoyA01_B01_datacleanup.R'))

#making mean dataframe for temp and current data
a01_mean<- a01 %>% #summarizes all variables by day
  group_by(date) %>% 
  summarize(mean_speed=mean(current_speed),
            mean_direction=mean(current_direction),
            mean_temp=mean(temp),
            mean_u=mean(current_u),
            mean_v=mean(current_v))
str(a01_mean)
a01_mean$date<- ymd(a01_mean$date) #again making sure R knows format of the date column

a01$year<- substring(a01$date,1,4)
a01_mean$year<-substring(a01_mean$date,1,4) #above code to make a01_mean got rid of year column, had to re-do it here
a01_mean$month<-substring(a01_mean$date,6,7)

a01_summer<- a01_mean %>% #trying to average all variables with only the summer months from each year
  group_by(month=month(date)) %>% 
  filter(month>=06) %>% 
  filter(month<=09) ## now only has the summer months (June-August) for each year
(levels(droplevels(as.factor(a01_summer$month)))) #checking to make sure that only summer months are kept
str(a01_summer)
a01_summer$year<-as.numeric(a01_summer$year) #changing year column to numeric because I want to use geom_smooth to quicly put an lm on my plot

#plotting temp climatology

a01_mean$month<-substring(a01_mean$date,6,7)

#Current data
a01_mean_reversal<- a01_mean %>% 
  filter(mean_v>0) #takes out all southward current data 

grid.arrange(a01_mean %>% 
  group_by(month) %>% 
  summarise(meantemp_month=mean(mean_temp)) %>% 
  ggplot(aes(x=month, y=meantemp_month))+
  geom_hline(yintercept = 18, linetype='dashed', color='red')+
  geom_point(size=2.5)+
  theme_classic()+
  theme(text=element_text(size=26), 
        plot.margin = unit(c(0,0,1,2),'cm'), 
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())+
  scale_y_continuous(limits = c(2,20))+
  ylab(expression(paste('Mean monthly \n SST (\u00B0C)')))+
  theme(axis.title.x=element_blank()),
a01_mean_reversal %>% 
  group_by(month, year) %>% 
  tally() %>% 
  summarise(month_mean=mean(n)) %>% 
  ggplot(aes(x=month, y=month_mean))+
  geom_point(size=2.5)+
  theme_classic()+
  scale_y_continuous(limits=c(2,15))+
  theme(text=element_text(size=26), 
        plot.margin = unit(c(0,0,1,2),'cm'),
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())+
  ylab(expression(paste('Reversal days \n(count)')))+
  theme(axis.title.x=element_blank()),
crab1 %>% 
  mutate(year=recode(sampling_start_date, '5/10/04'=5.10,
                        '5/24/04'=5.24,
                        '6/14/04'=6.14,
                        '6/28/04'=6.28,
                        '7/12/04'=7.12,
                        '8/10/04'=8.10,
                        '8/25/04'=8.25)) %>% 
  ggplot(aes(x=year, y=ovig, color=site))+
  geom_bar(stat = 'identity', aes(fill=site))+
  theme_classic()+
  theme(legend.position = 'none')+
  theme(text=element_text(size=26), plot.margin = unit(c(0,0,0,0.8),'cm'))+
  scale_x_continuous(breaks = c(01,02,03,04,05,06,07,08,09,10,11,12), limits=c(1,12))+
  ylab('Gravid \n female count')+
  xlab('Month')
)

temp<-a01_mean %>% 
  group_by(month) %>% 
  summarise(meantemp_month=mean(mean_temp)) %>% 
  ggplot(aes(x=month, y=meantemp_month))+
  geom_hline(yintercept = 18, linetype='dashed', color='red')+
  geom_point()+
  theme_classic()+
  theme(text=element_text(size=20), plot.margin = unit(c(0,0,0,2),'cm'))+
  ylab(expression(paste('Mean monthly \n temperature (\u00B0C)')))+
  theme(axis.title.x=element_blank())
current<-a01_mean_reversal %>% 
  group_by(month, year) %>% 
  tally() %>% 
  summarise(month_mean=mean(n)) %>% 
  ggplot(aes(x=month, y=month_mean))+
  geom_point()+
  theme_classic()+
  scale_y_continuous(limits=c(2,15))+
  theme(text=element_text(size=20), plot.margin = unit(c(0,0,0,2),'cm'))+
  ylab(expression(paste('Mean number \n of reversal days')))+
  theme(axis.title.x=element_blank())
spawn<-crab1 %>% 
  mutate(year=recode(sampling_start_date, '5/10/04'=5.10,
                     '5/24/04'=5.24,
                     '6/14/04'=6.14,
                     '6/28/04'=6.28,
                     '7/12/04'=7.12,
                     '8/10/04'=8.10,
                     '8/25/04'=8.25)) %>% 
  ggplot(aes(x=year, y=ovig, color=site))+
  geom_bar(stat = 'identity', aes(fill=site))+
  theme_classic()+
  theme(text=element_text(size=20), plot.margin = unit(c(0,0,0,1.1),'cm'))+
  scale_x_continuous(breaks = c(01,02,03,04,05,06,07,08,09,10,11,12), limits=c(1,12))+
  ylab('Number of \n ovig. females')+
  xlab('Month')
ggarrange(temp, current, spawn, nrow = 3, ncol = 1)
