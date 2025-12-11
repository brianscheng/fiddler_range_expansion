###Data Exploration of Uca development data
require(lattice)
require(ggplot2)
require(plotrix)

##set WD
uca<-read.csv(here('PLD','Data','Uca Development Data.csv'))
uca.new<-read.csv(here('PLD','Data','Uca_Late spawn larvae count.csv'))

####Beginning Stuff####
#frequency table
table(uca$Population)

#subset to figure out how many data points just have one
uca1<-subset(uca,uca$X..of.Megalopae=='1')
uca2<-subset(uca,uca$X..of.Megalopae=='2')
uca3<-subset(uca,uca$X..of.Megalopae=='3')
uca4<-subset(uca,uca$X..of.Megalopae=='4')
table(uca1$Population)
table(uca2$Population)
table(uca3$Population)
table(uca4$Population)

##making a histogram of number of live larvae left per population
histogram(uca$X..live.larvae.left~uca$Population)##not really what I want
uca.ugl<-subset(uca,uca$Population=='UGL')
hist(uca.ugl$X..live.larvae.left)
uca.uwd<-subset(uca,uca$Population=='UWD')
hist(uca.uwd$X..live.larvae.left)


####Separtaing out jars for settlement rate####

##sum all megalopae in each jar that settled
uca.sum<-aggregate(x=uca$X..of.Megalopae, by=list(uca$Population,uca$ID.Number), FUN=sum)
uca.sum$SR<-uca.sum[,3]/40
tot.mean<-mean(uca.sum$SR)

#average number of megalopae settled by population
uca.mean<-aggregate(x=uca.sum$x, by=list(uca.sum$Group.1), FUN=mean)
#Settlement rate by population
uca.mean$SR<-uca.mean[,2]/40
uca.mean$SRpercent<-uca.mean[,3]*100

#plot settlement rate
barplot(uca.mean$SRpercent, names.arg=c('Gloucester','Harwich','N. Scituate','W. Dennis',
        'Wellfleet'), xlab= 'Population', ylab= 'Settlement Rate (%)', ylim=c(0,25),
        cex.names=0.90)
text(0.650,20.5,18.75)
text(1.9, 16, 14.38)
text(3.05, 21.5, 20.00)
text(4.25,17, 15.50)
text(5.5, 22.75, 21.25)

#putting standard error bars on the graph
uca.plot<-barplot(height=uca.mean$SR, names.arg=c('Gloucester','Harwich','N. Scituate','W. Dennis',
       'Wellfleet'), xlab= 'Population', ylab= 'Settlement Rate',ylim=c(0,0.25),cex.names=0.90)
uca.mean$SD<-aggregate(uca.sum$SR, by=list(uca.sum$Group.1), FUN=sd)
uca.mean$SEM<-aggregate(uca.sum$SR, by=list(uca.sum$Group.1), FUN=std.error)
arrows(uca.plot, uca.mean$x-uca.mean$SD, lwd=1.5, angle=90, code=3)##not working

##ok fuck it lets use ggplot
#first I think I have to make a dateframe of the data
df1<-data.frame('Population'=c('UGL','UHA','UNS','UWD','UWT'),'Mean.Megalopae'=uca.mean$x,
               'SR'=uca.mean$SR, 'SR.Percent'=uca.mean$SRpercent, 'SEM'=c(0.04732424,0.07730823,0.15000000,0.04213075,0.05942432))
aplot<-ggplot(df1, aes(x=Population,y=SR)) + 
       geom_bar(stat = 'identity',color='black',position=position_dodge()) +
       geom_errorbar(aes(ymin=SR-SEM,ymax=SR+SEM), width=.2,position = position_dodge(.9))
print(aplot)
aplot + ylab('Settlement Rate') + xlab('Population') + ggtitle('Mean setllement rate per jar by population') #allows you to change the axis labels and title
#now has SEM istead of SD, ready to move over into the markdown



total.mean<-mean(uca.mean$SRpercent)
total.mean
total.sd<-sd(uca.mean$SRpercent)
total.sd





####Larval Duration####

uca$Larval.Duration<-as.Date(as.character(uca$Date), format = '%Y/%m/%d')-
              as.Date(as.character(uca$Experiment.Start.Date), format = ('%y/%m/%d')) ##this is currently not working

uca$Larval.Duration<-difftime(uca$Date, uca$Experiment.Start.Date, units = 'days') ##This works

#Larval duration by jar
pld.jar<-aggregate(uca$PLD, by=list(uca$Population), FUN=mean)
pld.jar
#larval duration by population
pld.pop<-aggregate(uca$Larval.Duration, by=list(uca$Population), FUN=mean)
pld.pop

#plot
#have to make a datafram first
pld.df<-data.frame('Population'=c('UGL','UHA','UNS','UWD','UWT'), 'PLD'=c(37.31579,38.20000,
                   38.22222,37.76471,38.42857))
pld.df
barplot(pld.df$PLD, names.arg=c('Gloucester','Harwich','N. Scituate','W. Dennis','Wellfleet'), 
        ylab='Pelagic Larval Duration (Days)',xlab='Population', 
        ylim=c(30,40),xpd=FALSE, axis.lty=1,cex.names=0.9)
text(0.65,37.8,37.32)
text(1.9, 38.7, 38.20)
text(3.05, 38.7, 38.22)
text(4.25,38.25, 37.76)
text(5.5, 38.9, 38.43)

#using ggplot


####survival rate of newer jars####
#Survival percentage by jar
uca.new$Survival.rate<-uca.new[, 3]/40
uca.new$Survival.rate.percent<-uca.new[, 3]/40*100
uca.new

#Survival rate by population
uca.newsurvival<-aggregate(uca.new$Survival.rate, by=list(uca.new$Jar.ID), FUN=mean)
uca.newsurvival
uca.newsurvival$Percentage<-uca.newsurvival$x*100
uca.newsurvival$SEM<-aggregate(uca.new$Survival.rate.percent, by=list(uca.new$Jar.ID), FUN=std.error)

dfsurvival<-data.frame('population'=c('UDU','UGL','UHA','UNS','UWD','UWT'), 'mean.survival'=c(uca.newsurvival$x),
                       'survival percent'=c(uca.newsurvival$Percentage), 'sem'=c(3.354102,17.629727,1.443376,2.423840,3.270236,3.750000))
bplot<-ggplot(dfsurvival, aes(x=pop))

aplot<-ggplot(df1, aes(x=Population,y=SR)) + 
  geom_bar(stat = 'identity',color='black',position=position_dodge()) +
  geom_errorbar(aes(ymin=SR-SEM,ymax=SR+SEM), width=.2,position = position_dodge(.9))
print(aplot)
aplot + ylab('Settlement Rate') + xlab('Population') + ggtitle('Mean setllement rate per jar by population') #allows you to change the axis labels and title
#now has SEM istead of SD, ready to move over into the markdown


####Plot settlement rate and survival rate####

#make a data frame for settlment rate
uca.df<-data.frame('Population'=c('UGL','UHA','UNS','UWD','UWT'), 'Settlement Rate'=uca.mean$SRpercent)
uca.df
#plot
barplot(uca.df$Settlement.Rate, names.arg = c('UGL','UHA','UNS','UWD','UWT'), 
        ylab ='Settlement Rate (%)', xlab = 'Population', ylim = c(0,25)) 

#make a data frame for survival rate of newer jars
uca.dfnew<-data.frame('Population'=c('UDU','UGL','UHA','UNS','URO','UWD'), 
                      'Survival Rate'=uca.newsurvival$Percentage)
#plot
barplot(uca.dfnew$Survival.Rate, names.arg=c('UDU','UGL','UHA','UNS','URO','UWD'),
        ylab='Current Survival Rate (%)', xlab='Population', ylim=c(0,50))


uca.mean.a<-table(uca.mean)
barplot(uca.mean.a)
hist(uca.mean.a)
ggplot()

####8.29.19 looking at the attrition rate of larvae from newer jars####
#want to look at the survival rate of each jar from 8/16 to 8/29

#how many died in each jar?
uca.new$died<-uca.new$X8.16.Live.Larvae.Count-uca.new$X8.29.Live.Larvae.Count

#average amount
died.mean<-mean(uca.new$died)
died.mean
hist(uca.new$died, ylim = c(0,20),xlab = 'Amount of dead larvae')

#by population
died.pop<-aggregate(uca.new$died, by=list(uca.new$Jar.ID), FUN=sum)
died.pop

#How many larvae are left in each jar
mean(uca.new$X8.29.Live.Larvae.Count)
#wait this has rows with 0s in it, so I am going to take those out to get an accurate mean
larvae<-uca.new$X8.29.Live.Larvae.Count
larvae
#mean with 0s
mean(larvae)
#mean without 0s
mean(larvae[larvae!=0])
larv<-larvae[larvae!=0]
hist(larv, ylim = c(0,13), xlab = 'Number of larvae left per jar')

#how many larvae are left in each population total
Larvae2<-aggregate(uca.new$X8.29.Live.Larvae.Count, by=list(uca.new$Jar.ID), FUN=sum)
Larvae2

##ok I need to figure out how many late larvae we started with, ie how many jars
Larvae2$Initial.Count<-c(240,120,120,200,240,40)
Larvae2$Percent.alive<-(Larvae2$x/Larvae2$Initial.Count)*100
Larvae2

barplot(Larvae2$Percent.alive, names.arg = c('Duxbury','Gloucester','Harwich','N. Scituate','Rowley',
        'W. Dennis'), xlab='Population', ylab = 'Percent of Initial Larvae Still Alive', ylim = c(0,100))

##Ok now lets look at the survival RATE of each jar and by population: 
uca.new$Survival.rate<-uca.new$X8.29.Live.Larvae.Count/40
uca.new$SR.Percent<-uca.new$Survival.rate*100
#get mean of survival rate by jar
sr.mean<-mean(uca.new$Survival.rate)
sr.mean
#get mean of survival rate by population
sr.pop<-aggregate(uca.new$SR.Percent, by=list(uca.new$Jar.ID), FUN=mean)
sr.pop
#plot survival rate by population
barplot(sr.pop$x, names.arg = c('Duxbury','Gloucester','Harwich','N. Scituate','Rowley',
       'W. Dennis'), ylab = 'Survival Rate (%)', xlab = 'Population', ylim = c(0,50))



