#Graphs for Brian 3/4/20

require(here)
require(tidyr)
require(AICcmodavg)
require(glmmTMB)
require(dplyr)
require(lattice)
require(lme4)
require(ggplot2)
require(usmap)
require(raster)
require(maps)
require(mapdata)
require(viridis)


uca<-read.csv(here('PLD','Data','Uca Development Data.csv'))
uca.new<-read.csv(here('PLD','Data','Uca_Late spawn larvae count.csv'))
sites<-read.csv(here('PLD','Data','uca_collection_sites.csv'))
crab1<-read.csv(here('PLD','Data','sanford_barley_combined.csv'))
crab1$pop_mom_year<-paste(crab1$population,crab1$mom,crab1$year) #making column for the random effect
crab1$pop_mom_year<-factor(crab1$pop_mom_year) #making sure this column is a factor

data<-filter(crab1, population!='Duxbury')
data<-filter(data, population!='Gloucester')
data$population<-droplevels(data$population) #erases unused levels in the chosen variable
data$year<-factor(data$year, levels=c('2003','2004','2019'))
data$population<-factor(data$population, levels=c('Dennis','Harwich','Wellfleet','Scituate'))
str(data)
summary(data)

png('uca_bsc_umaine_f.png', height = 900, width = 900)
pld.comp<-ggplot(data, aes(x=population, y=pld, fill=year))
pld.comp+
  geom_boxplot(position =position_dodge())+
  scale_x_discrete(limits=rev(levels(data$population)))+
  scale_fill_grey(start = 0, end = 1)+
  theme_classic()+
  theme(text=element_text(size=26))+
  labs(y="Larval duration (days)", x="Population")
dev.off()



