##running preliminary models on Uca Expanded Data

require(here)

crab1<-read.csv(here('PLD','Data','Uca Development Data with PLD EXPANDED 2019-09-17.csv'))
crab2<-read.csv(here('PLD','Data','sanford_barley_allexpanded.csv'))
#X: data point that was expanded
#date: date that the megalopa was found/taken out
#Experiment start date: date that the larvae hatched/jar was started
#population: source population
#ID.number: mother number by population ex. UWT1 or UGL2
#count: left over from when the data was not expanded and there was a count per jar of the number of megalopa each day
#larave remaining: number of larvae still alive in each jar that have not made it to megalopal stage yet
#PLD: pelagic larval duration of each larvae/megalopa

#make some histograms maybe
hist(uca$PLD) #normalish- kind of right skewed, mean around 36/37 days

####preliminary models with just 2019 data####
#k maybe lets fit some models: 
#lets start with normal distribution first
mod1<-glm(PLD~Population, uca, family='gaussian')
summary(mod1) #looks pretty good, residuals look ok
mod1.resid<-resid(mod1)
hist(mod1.resid) #hmm this looks pretty good

#what does a poisson look like?
mod2<-glm(PLD~Population, uca, family = 'poisson')
summary(mod2) #deviance looks OK, residual deviance is smaller than null, but only slightly
#Pearsons x2 statistic
dev<-summary(mod2)$deviance #deviance
d.o.f<-summary(mod2)$df.residual #residual deg. of freedom
#Chi-squared test (>0.05 mean good fitting model)
1-pchisq(dev,d.o.f)

####cleaning up both datasets so that I can use rbind() to make them one dataset####
str(crab1)#ok I need to make a year column for 2019
crab1$year<-factor('2019')
str(crab2) #ok I need to change the year column to be factors
crab2$year<-factor(crab2$year, levels = c('2003','2004'))
##crab1- 2019 data
#first renaming population names
crab1$Population<-revalue(crab1$Population, c('UWT'='Wellfleet', 'UGL'='Gloucester','UWD'='Dennis','UHA'='Harwich','UNS'='Scituate'))
str(crab1)
#next, renaming the columns to match 2003/2004 dataset
names(crab1)[names(crab1)=='ID.Number']<-c('mom')
names(crab1)[names(crab1)=='Date']<-c('date')
names(crab1)[names(crab1)=='Population']<-c('population')
names(crab1)[names(crab1)=='PLD']<-c('pld')
#getting rid of unneeded columns- date, experiment start date, larvae_remaining
crab1<-subset(crab1, select = c('date','population','mom','count','pld','year'))

##crab2-2003/2004 data
str(crab2)
#ok wait, looks like crab2 still has one wrong population name, need to change it to Dennis
crab2$population<-revalue(crab2$population, c('D2.18'='Dennis'))
#ok getting rid of unneeded columns to match the 2019 dataset
crab2<-subset(crab2, select = c('date','population','mom','count','pld','year'))
#yay! ok looks good, both datasets have the same column headings now, can use rbind() to combine them

uca<-rbind(crab2, crab1)
write.csv(uca, file = 'sanford_barley_combined.csv')
#date: date that that megalopa was obsesrved
#population: population the mom was collected from
#mom: ID number for each mom that spawned larvae that were used for experimentation; can have a mom1 for each population and for each year
#count: left over from when the dataset was not expanded
#pld: pelagic larval duration
#year: data collection year; 2003 and 2004 data was collected by Sanford et al. (2006), 2019 data collected by JMB

####ok lets run some models!!####
str(uca)
#first, make the colum 'mom' a factor
uca$mom<-factor(uca$mom, levels=c('1','2','3','4','5','6'))
str(uca)
summary(uca)
hist(uca$pld) #normal ish, has a left skew, mean around 38
#model with normal error distribution
mod1<-glm(uca$pld~uca$population+uca$year, family = 'gaussian')
summary(mod1)
mod1.resid<-summary(mod1$residuals)
par(mfrow=c(2,2))
plot(mod1)
hist(mod1.resid) #yikes, definitely should not use normal error model
#lol ok residuals, lets try a model with poisson error model
mod2<-glm(uca$pld~uca$population+uca$year, family = 'poisson')
summary(mod2)
#ok model validation for poisson error
dev<-summary(mod2)$deviance #deviance
d.o.f<-summary(mod2)$df.residual #residual deg. of freedom
#Chi-squared test (>0.05 mean good fitting model)
1-pchisq(dev,d.o.f) #yikes this is currently 1




