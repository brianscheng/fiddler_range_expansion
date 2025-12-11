##Running mixed models-Uca
require(here)
require(tidyr)
require(dplyr)
require(lme4)
require(AICcmodavg)
require(glmmTMB)

crab<-read.csv(here('PLD','Data','sanford_barley_combined.csv'))
head(crab)
hist(crab$pld) #wow thats pretty normalish with a skew or poisson. Looks great!

##11/5/19####
#already ran preliminary glms on another script, so we can just go right into glmms

##first, we need to create a separate column for each jar indentifyable
crab$pop_mom_year<-paste(crab$population,crab$mom,crab$year) #making column for the random effect
crab$pop_mom_year<-factor(crab$pop_mom_year) #making sure this column is a factor
str(crab)

##alright-let's get to it
mlist<-list(
  'null'=glmmTMB(pld~1, data=crab, family='poisson'),
  'mod1'=glmmTMB(pld~year+(1|pop_mom_year), data=crab, family = 'poisson'),
  'mod2'=glmmTMB(pld~population+(1|pop_mom_year), data=crab, family = 'poisson'),
  'mod3'=glmmTMB(pld~population+year+(1|pop_mom_year), data = crab, family = 'poisson'))
aictab(mlist)


##11/18/19####
#ok lets look at just 2019 data alone
crab19<-filter(crab, year=='2019')
crab19<-subset(crab, year=="2019")
crab19$populaion<-factor(crab19$population,
                         levels=c("Gloucester","Harwich","Scituate","Wellfleet","Dennis"))

#data exploration
hist(crab19$pld)
#models
mod19a<-glm(pld~1, data=crab19, family='poisson')
mod19b<-glm(pld~population, data=crab, family='poisson')
mlist19<-list(
  'null'=glm(pld~1, data=crab19, family='poisson'),
  'population'=glm(pld~population, data=crab, family='poisson'))
aictab(mlist19)
summary(mod19a)
summary(mod19b)

##ok these models look terrible, null is wayyy more than 2 AIC units better than population model

#lets fit a mixed model with poisson
mod19c<-glmmTMB(pld~1+(1|pop_mom_year), data=crab, family='poisson' )
mod19d<-glmmTMB(pld~population+(1|pop_mom_year), data=crab19, family = 'poisson')
mod19e<-glmmTMB(pld~population+(1|pop_mom_year), data=crab19, family = 'nbinom2')
summary(mod19e)
mlist19b<-list(
  'c'=glmmTMB(pld~1+(1|pop_mom_year), data=crab, family='poisson'),
  'd'=glmmTMB(pld~population+(1|pop_mom_year), data=crab, family = 'poisson'),
  'e'=glmmTMB(pld~population+(1|pop_mom_year), data=crab19, family = 'nbinom2'))
aictab(mlist19b)
#ok so apparantly need to use a mixed model for 2019 data, null is 7 AIC units worse than the population model
summary(glmmTMB(pld~population+(1|pop_mom_year), data=crab19, family = 'nbinom2'))

#alright lets compare 2019 data to 2004 data
crab0419<-filter(crab, year=='2004' | year=='2019')
#data exploration
hist(crab0419$pld) #still skewed
#fittin some models
mod1<-glm(pld~1, data=crab0419, family = 'poisson')
mod2<-glm(pld~population, data =crab0419, family = 'poisson')
mod3<-glm(pld~year, data =crab0419, family = 'poisson')
mod4<-glm(pld~population+year, data =crab0419, family = 'poisson')
mod5<-glm(pld~population*year, data =crab0419, family = 'poisson')
mlistbs<-list(
  'mod1'=glm(pld~1, data=crab0419, family = 'poisson'),
  'mod2'=glm(pld~population, data =crab0419, family = 'poisson'),
  'mod3'=glm(pld~year, data =crab0419, family = 'poisson'),
  'mod4'=glm(pld~population+year, data =crab0419, family = 'poisson'),
  'mod5'=glm(pld~population*year, data =crab0419, family = 'poisson'))

aictab(mlistbs)
summary(mod5) #this looks odd and off, like some of the estimates are NAs? and in intercept is not sig. diff. from 0

#lets try GLMM
mod1<-glmmTMB(pld~1+(1|pop_mom_year), data=crab0419, family = 'poisson')
mod2<-glmmTMB(pld~population+(1|pop_mom_year), data =crab0419, family = 'poisson')
mod3<-glmmTMB(pld~year+(1|pop_mom_year), data =crab0419, family = 'poisson') #over parameterized
mod4<-glmmTMB(pld~population+year+(1|pop_mom_year), data =crab0419, family = 'poisson') #over parameterized
mod5<-glmmTMB(pld~population*year+(1|pop_mom_year), data =crab0419, family = 'poisson') #over parameterized
#ok, not sure what to do here

#ok maybe lets try glmer()
mod3<-glmer(pld~year+(1|pop_mom_year), data =crab0419, family = 'poisson')
mod4<-glmer(pld~population+year+(1|pop_mom_year), data =crab0419, family = 'poisson')
mod5<-glmer(pld~population*year+(1|pop_mom_year), data =crab0419, family = 'poisson')
#ok this did not help, all of these are still over parameterized
#hmm ok maybe just glm for comparing 2004 and 2019 data?

#ok lets look at 2003, 2004, and 2019 data
crab.all<-filter(crab, population=='Dennis' | population=='Scituate')
hist(crab.all$pld) #still skewed obviously
str(crab.all)
summary(crab.all)

#ok lets fit a model 
mod1<-glm(pld~1, data=crab.all, family = 'poisson')
mod2<-glm(pld~population, data =crab.all, family = 'poisson')
mod3<-glm(pld~year, data =crab.all, family = 'poisson')
mod4<-glm(pld~population+year, data =crab.all, family = 'poisson')
mod5<-glm(pld~population*year, data =crab.all, family = 'poisson')
mlistbs2<-list(
  'mod1'=glm(pld~1, data=crab.all, family = 'poisson'),
  'mod2'=glm(pld~population, data =crab.all, family = 'poisson'),
  'mod3'=glm(pld~year, data =crab.all, family = 'poisson'),
  'mod4'=glm(pld~population+year, data =crab.all, family = 'poisson'),
  'mod5'=glm(pld~population*year, data =crab.all, family = 'poisson'))
aictab(mlistbs2)
summary(mod2)  
  
mod1<-glmmTMB(pld~1+(1|pop_mom_year), data=crab.all, family = 'poisson')
mod2<-glmmTMB(pld~population+(1|pop_mom_year), data =crab.all, family = 'poisson')
mod3<-glmmTMB(pld~year+(1|pop_mom_year), data =crab.all, family = 'poisson') #over parameterized
mod4<-glmmTMB(pld~population+year+(1|pop_mom_year), data =crab.all, family = 'poisson') #over parameterized
mod5<-glmmTMB(pld~population*year+(1|pop_mom_year), data =crab.all, family = 'poisson') #over parameterized
#AARGGHHH not sure what to do about this  
#12.3.19
mod.list.all<-list(
  null=glmmTMB(pld~1+(1|pop_mom_year), data=crab.all, family = 'poisson'),
  moda=glmmTMB(pld~population+(1|pop_mom_year), data =crab.all, family = 'poisson')
)
aictab(mod.list.all)
#ok, maybe we need to analyze the years separetely
#2003 first wait we already ran this model
#2004- just Scituate and Dennis
crab04.pop<-filter(crab04, population=='Scituate'|population=='Dennis')
#ok run model 
null<-glmmTMB(pld~1+(1|pop_mom_year), data=crab04.pop, family = 'poisson')
mod1<-glmmTMB(pld~population+(1|pop_mom_year), data=crab04.pop, family = 'poisson')
modlist<-list(
  null=glmmTMB(pld~1+(1|pop_mom_year), data=crab04.pop, family = 'poisson'),
  mod1=glmmTMB(pld~population+(1|pop_mom_year), data=crab04.pop, family = 'poisson')
) 
aictab(modlist) #this is wicked weird, null is coming out better than the population model
#2019-just Scituate and Dennis
sd19<-filter(crab, year=='2019', population=="Scituate"|population=='Dennis')
str(sd19)
summary(sd19)
null<-glmmTMB(pld~1+(1|pop_mom_year), data = sd19, family = 'poisson')
mod1<-glmmTMB(pld~population+(1|pop_mom_year), data = sd19, family = 'poisson')
mod2<-glmmTMB(pld~1+(1|pop_mom_year), data = sd19, family = 'nbinom2') #overparameterized
modlist19<-list(
  mull=glmmTMB(pld~1+(1|pop_mom_year), data = sd19, family = 'poisson'),
  mod1=glmmTMB(pld~population+(1|pop_mom_year), data = sd19, family = 'poisson')
)
aictab(modlist19)

##12/3/19####
#alright lets run models on just erics data(2003):
crab03<-filter(crab, year=='2003')
head(crab03)
str(crab03)
hist(crab03$pld)
#ok some models
crab03a<-glmmTMB(pld~1+(1|pop_mom_year), data=crab03, family = 'poisson')
crab03b<-glmmTMB(pld~population+(1|pop_mom_year), data=crab03, family = 'poisson')
crab03c<-glmmTMB(pld~1+(1|pop_mom_year), data=crab03, family ='nbinom2') #not including
crab03d<-glmmTMB(pld~population+(1|pop_mom_year), data=crab03, family ='nbinom2') #overparameterized
crab03mod.list<-list(
  crab03null=glmmTMB(pld~1+(1|pop_mom_year), data=crab03, family = 'poisson'),
  crab03b=glmmTMB(pld~population+(1|pop_mom_year), data=crab03, family = 'poisson')
)
aictab(crab03mod.list)
summary(crab03b)

#running models on Eric's 2004 data
crab04<-filter(crab, year=='2004')
head(crab04)
str(crab04)
hist(crab04$pld)

crab04null<-glmmTMB(pld~1+(1|pop_mom_year), data = crab04, family = 'poisson')
crab04a<-glmmTMB(pld~population+(1|pop_mom_year), data = crab04, family = 'poisson')
crab04b<-glmmTMB(pld~1+(1|pop_mom_year), data = crab04, family = 'nbinom2') #overparameterized
crab04c<-glmmTMB(pld~population+(1|pop_mom_year), data=crab04, family = 'nbinom2') #overparameterized
mod.list04<-list(
  crab04null=glmmTMB(pld~1+(1|pop_mom_year), data = crab04, family = 'poisson'),
  crab04a=glmmTMB(pld~population+(1|pop_mom_year), data = crab04, family = 'poisson')
)
aictab(mod.list04)
summary(crab04a)
crab04$population<-factor(crab04$population, 
  levels=c("Dennis","Harwich","Wellfleet",'Duxbury',"Scituate"))

#Is Harwich sig. diff in 2019 compared to 2004?
harwich<-filter(crab, population=='Harwich')
harwich$population<-droplevels(harwich$population)
harwich$pop_mom_year<-droplevels(harwich$pop_mom_year)
harwich$year<-factor(harwich$year, levels = c('2004','2019'))
summary(harwich)
str(harwich)
hist(harwich$pld)

harwich.null<-glmmTMB(pld~1+(1|pop_mom_year), data=harwich, family = 'poisson')
harwich.mod<-glmmTMB(pld~year+(1|pop_mom_year), data=harwich, family = 'poisson')
harwich.null2<-glmmTMB(pld~1+(1|pop_mom_year), data=harwich, family = 'nbinom2')
harwich.mod2<-glmmTMB(pld~year+(1|pop_mom_year), data=harwich, family = 'nbinom2')
harwich.milist<-list(
  null1=glmmTMB(pld~1+(1|pop_mom_year), data=harwich, family = 'poisson'),
  mod1=glmmTMB(pld~year+(1|pop_mom_year), data=harwich, family = 'poisson'),
  mod2=glmmTMB(pld~year+(1|pop_mom_year), data=harwich, family = 'nbinom2')
)
aictab(harwich.milist)
summary(harwich.mod)

