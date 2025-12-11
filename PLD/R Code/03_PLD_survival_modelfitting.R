###PLD analysis

require(here)
require(R2admb)
require(glmmTMB)
require(lubridate)
require(multcomp)
require(lme4)
require(performance)
require(see)
require(DHARMa)
require(optimx)
require(dfoptim)
require(blme)
require(survival)
require(ggsurvfit)
require(gtsummary)
require(AICcmodavg)
source(here('PLD','R Code','00_dataclean.R')) #calling environmental vars 

#Counter-gradient variation through space: 2022 MA-VA PLD comparison####
minuca22$jar_id<-as.factor(minuca22$jar_id)
minuca22$population<-as.factor(minuca22$population)
mod22<- glmer(pld~population+(1|jar_id), family='poisson', data = minuca22) #comes up with warning: boundary (singular) fit
summary(mod22)
ranef(mod22)

minuca22 %>% 
  ggplot(aes(x=jar_id, y=pld))+
  geom_point()

mod22_b<-glmmTMB(formula=pld~population+(1|population:jar_id), family='poisson', data=minuca22)
summary(mod22_b) #mod22 and mod22_b seem to have the exact same parameters, but this one doesn't say anything about singular fit

mod22_c<- glmmTMB(formula=pld~population+(1|jar_id), family='poisson', data=minuca22)
summary(mod22_c)
exp(3.6033-0.09150)
exp(0.09150)

#cut out PA7 and WD8
test<-minuca22 %>% 
  filter(jar_id!='PA7'|jar_id!='WD8')

test_mod<-glmmTMB(formula = pld~population+(1|population:jar_id), family = 'poisson', data = test)
summary(test_mod)

minuca22 %>% 
  group_by(population) %>% 
  summarise(mean=mean(pld)) %>% 
  print(n=33)

#try regular glm without random effect of jar?
summary(glm(pld~population, family = 'poisson', data = minuca22)) #this has the exact same parameters than the mixed model

#DHARMa workflow with mod22
testDispersion(mod22) #dispersion value of 0.32

simoutput<-simulateResiduals(fittedModel = mod22, plot = T)
plot(simoutput)
plotResiduals(simoutput) #shows non uniformity in within group residuals
check_overdispersion(mod22)

#is this the same for glmmTMB model?
testDispersion(mod22_b) #same dispersion factor
simoutput<-simulateResiduals(fittedModel = mod22_b, plot = T) #lol yes
check_overdispersion(mod22_b)
hist(simoutput)
resid<-residuals(mod22_b, type = 'pearson')
fitted<-fitted(mod22_c)
plot(resid~fitted, col = adjustcolor("black", alpha = 0.5))


#ok let's try with just the glm, no mixed effects
mod22_c<-glm(pld~population, family = 'poisson', data = minuca22)
testDispersion(mod22_c) #same dispersion factor
simoutput<-simulateResiduals(fittedModel = mod22_c, plot = T)
summary(mod22_c)
model_performance(mod22_c)


#what if I try normal just in case?
mod22_d<-glmmTMB(formula=pld~population+(1|jar_id), family='gaussian', data=minuca22)
simoutput<-simulateResiduals(fittedModel = mod22_d, plot = T)
plot(simoutput)
plotResiduals(simoutput) #this is better but I can't use this right?

mod22_e<-glm(pld~population, data = minuca22)
simoutput<-simulateResiduals(fittedModel = mod22_e, plot = T)



#ok maybe try the performance package
model_performance(mod22_c)
compare_performance(mod22, mod22_b, mod22_c, rank = T)
model_performance(mod22_b)
model_performance(mod22_c)
model_performance(mod22_d)
model_performance(mod22_e)#nar

r2(mod22)
r2(mod22_b)
r2(mod22_c)
r2(mod22_d)

check_model(mod22_c) #need to update R first to use this function

#Ben Bolker via this link (https://bbolker.github.io/mixedmodels-misc/glmmFAQ.html#what-methods-are-available-to-fit-estimate-glmms)
#said to try all available optimizers; if esimates are similar, model can be considered "good enough"

allFit(mod22) #checking all avaliable optimizers. All of them are singular, according to R

#therefore, need to check the diagonal elements of the variance/covariance matrix
theta <- getME(mod22,"theta")
diag.element <- getME(mod22,"lower")==0
any(theta[diag.element]<1e-5) #shows diagonal elements are very very small, basically 0

isSingular(mod22) #already knew this

#what if we use north/south comparison, would that increase variation and make models not singular?
minuca22<-minuca22 %>% 
  mutate(north_south=case_when(population=='painter'~'South',
                               population=='cushman'~'South',
                               population=='dennis'~'North',
                               population=='scituate'~'North'))
mod22_ns<-glmer(formula=pld~north_south+(1|jar_id), family='poisson', data=minuca22) #lol nope this is the same

#trying jar as a fixed effect
summary(glm(pld~jar_id, family = 'poisson', data = minuca22))
summary(glm(pld~population+jar_id, family = 'poisson', data = minuca22))

#ok what about bglmer- wrapper function to add weak priors to the mixed model to push the variance from 0
mod22_bays<-bglmer(pld~population + (1|jar_id), family='poisson', data=minuca22)
summary(mod22_bays)

model_performance(mod22_bays)
simoutput<-simulateResiduals(fittedModel = mod22_bays, plot = T) #spits out a warning that model class is not supported

#idealized poisson versus what your data can look like

x = 0:60
lambda = 34.5
y = dpois(x, lambda)
n = 200

r_pois_pts = rpois(n, lambda)
r_dens = density(r_pois_pts)

plot(x, y, type = "l")
points(r_dens$x, r_dens$y, type = "l", col = 2)

#graphs
minuca22 %>% 
  mutate(north_south=case_when(population=='cushman' ~ 'South', 
                               population=='painter' ~ 'South', 
                               population=='dennis' ~ 'North', 
                               population=='scituate' ~ 'North'), 
         population=fct_relevel(population, c('cushman', 'painter', 'dennis', 'scituate'))) %>% 
  ggplot(aes(x=population, y=pld, color=north_south))+
  geom_boxplot(outlier.shape = NA)+
  geom_point(data = minuca22 %>% 
               mutate(north_south=case_when(population=='cushman' ~ 'South', 
                                            population=='painter' ~ 'South', 
                                            population=='dennis' ~ 'North', 
                                            population=='scituate' ~ 'North'), 
                      population=fct_relevel(population, c('cushman', 'painter', 'dennis', 'scituate'))), 
             aes(x=population, y=pld, color=north_south), 
             position = position_jitter(width = 0.3), 
             alpha = 0.4)

str(minuca22)
#Counter-gradient variation through time: Dennis and Scituate comparison for 2003, 2004, 2019, 2022####
dennis<-data %>% 
  filter(population=='Dennis')
mod_dennis<-glmmTMB(formula=pld~year+(1|jar_id), family='poisson', data=dennis)
mod_dennis_b<-glmer(formula=pld~year+(1|jar_id), family='poisson', data=dennis) #same as above, singular fit
summary(mod_dennis)
check_overdispersion(mod_dennis)
simoutput<-simulateResiduals(mod_dennis)
plot(simoutput)


scituate<- data %>% 
  filter(population=='Scituate')
mod_scituate<-glmmTMB(formula=pld~year+(1|jar_id), family='poisson', data=scituate)
summary(mod_scituate) 
simoutput<-simulateResiduals(mod_scituate)

#graphs

data %>% 
  filter(population=='Dennis'|population=='Scituate') %>% 
  ggplot(aes(x=year, y=pld, color=population))+
  geom_boxplot(outlier.shape = NA)+
  geom_point(data = data %>% 
               filter(population=='Dennis'|population=='Scituate'), 
             aes(x=year, y=pld,color=population), 
             position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0.5), 
             alpha=0.5)




#Survival analysis####

#CnGv through space 2022 data
#package survival
s1<-survfit(Surv(pld, count)~1, data = minuca22)
str(s1)
survfit2(Surv(pld, count)~1, data = minuca22) %>% 
  ggsurvfit()+
  labs(x='PLD',
       y='Settlement Probability')+
  add_confidence_interval()

survfit2(Surv(pld, count)~population, data = minuca22) %>% 
  ggsurvfit()+
  labs(x='PLD',
       y='Settlement Probability')+
  add_confidence_interval()+
  theme(axis.text = element_text(size = 15), 
        axis.title = element_text(size=17), 
        legend.title = element_text(size = 15),
        legend.text = element_text(size = 15))

survfit2(Surv(pld, count)~north_south, data = minuca22) %>% 
  ggsurvfit()+
  labs(x='PLD',
       y='Settlement Probability')+
  add_confidence_interval()+
  theme(axis.text = element_text(size = 15), 
        axis.title = element_text(size=17), 
        legend.title = element_text(size = 15),
        legend.text = element_text(size = 15))

coxph(Surv(pld,count) ~ north_south, data = minuca22) 
coxph(Surv(pld,count) ~ population, data = minuca22)


#trying GLM with binomial error distribution

#have to create dataset with "trials" where each meg has a 0 for the days they did no settle

df.expanded <- minuca22[rep(row.names(minuca22), minuca22$pld), 1:8] #cool, this expanded dataset so now 
                                                                     #there are the same number of rows for each 
                                                                     #meg for its pld.

#wait, maybe we model the number of megs that settle on any given day from each population??

#need to do: create dataframe where pld starts at 1, #meg settled on each day from each jar + population
#think I can use larval survival dataset

str(larvae)
larvae$jar_ID<-as.factor(larvae$jar_ID)
larvae$population<-as.factor(larvae$population)
larvae<-larvae %>% 
  mutate(meg = ifelse(is.na(meg), 0, meg), #replace all NAs with 0
         sett_prop=meg/count)              #calculate proportion of larvae settled from that jar on that day

larvae$sett_prop[is.nan(larvae$sett_prop)]<-0


# need to make a column for cumulative settled for each jar for each day
larvae<-larvae %>% 
  group_by(jar_ID) %>% 
  mutate(csum=cumsum(meg), 
         failures=sum(meg)-csum, 
         total_meg=sum(meg), 
         sett_prop=csum/total_meg, 
         north_south=case_when(population=='painter'~'South',
                               population=='cushman'~'South',
                               population=='dennis'~'North',
                               population=='scituate'~'North'))

larvae$sett_prop[is.nan(larvae$sett_prop)]<-0
range(larvae$sett_prop)

larvae %>% 
  filter(jar_ID=='CU5') %>% 
  print(n=39)


##Try binomial model##
#intercept model: 
y<-cbind(larvae$csum,larvae$failures) #success: settlement, failure: not settling
int<-glm(y ~ 1, family = 'binomial')
summary(int)

m1<-glm(y ~ pld + population, data = larvae, family = 'binomial') #modeling the populations separately
summary(m1)

m2<-glm(y ~ pld + north_south, data = larvae, family = 'binomial')
summary(m2)

m3<-glm(y ~ pld * population, data = larvae, family = 'binomial')
summary(m3)
confint(m3)


aictab(list(int,m1,m2,m3),modnames=c("Null","population",'north/south','interaction'))

1/(1 + 1/(exp(-0.936725)))#???

larvae %>% 
  ggplot(aes(x=pld, y=sett_prop, color=population))+
  geom_point(alpha=0.5)
  
#predictions from m1
pld <- seq(from = 0, to = 60, by = 1)
response <- predict(m1, type = "response")
  
larvae %>% 
  ggplot(aes(x=pld, y=sett_prop, color=population))+
  geom_jitter(alpha=0.5, height = 0.01, width = 0.3)+
  geom_smooth(method = "glm", 
              method.args = list(family = "binomial"), 
              se = FALSE) +
  labs(x='Pelagic Larval Duration',
       y='Settlement Probability')+
  theme(axis.text = element_text(size = 15), 
        axis.title = element_text(size=17), 
        legend.title = element_text(size = 15),
        legend.text = element_text(size = 15))

larvae %>% 
  ggplot(aes(x=pld, y=sett_prop, color=north_south))+
  geom_jitter(alpha=0.5, height = 0.01, width = 0.3)+
  geom_smooth(method = "glm", 
              method.args = list(family = "binomial"), 
              se = FALSE) +
  labs(x='Pelagic Larval Duration',
       y='Settlement Probability')+
  theme(axis.text = element_text(size = 15), 
        axis.title = element_text(size=17), 
        legend.title = element_text(size = 15),
        legend.text = element_text(size = 15))

larvae %>% 
  ggplot(aes(x=pld, y=sett_prop, color=north_south, shape=population))+
  geom_jitter(alpha=0.5, height = 0.01, width = 0.3)+
  geom_smooth(method = "glm", 
              method.args = list(family = "binomial"), 
              se = FALSE) +
  labs(x='Pelagic Larval Duration',
       y='Settlement Probability')+
  theme(axis.text = element_text(size = 15), 
        axis.title = element_text(size=17), 
        legend.title = element_text(size = 15),
        legend.text = element_text(size = 15))



asdfasdfg
#early code####
#Preliminary PLD models###
data$jar_id<-as.factor(data$jar_id)

full.mod<-glmmadmb(formula=pld~population+year+(1|jar_id), family='truncpoiss', data=data) #takes a long time
full.mod_resid<-summary(full.mod)$residuals
full.mod_fitted<-summary(full.mod)$fitted
plot(full.mod_resid~full.mod_fitted)

hist(full.mod_resid)
qqnorm(full.mod_resid)
qqline(full.mod_resid) #looks like overdispersion?
summary(full.mod)
summary(full.mod)$deviance / summary(full.mod)$df.residual

#using glmmTMB package instead since there is better documentation for this package
full.mod_pos<-glmmTMB(formula=pld~population+year+(1|jar_id), family='truncated_poisson', data=data)
summary(full.mod_pos)
full.mod_pos_resid<-residuals(full.mod_pos)
full.mod_pos_fitted<-fitted(full.mod_pos)
hist(full.mod_pos_resid)
qqnorm(full.mod_pos_resid)
qqline(full.mod_pos_resid) #looks like overdispersion?

#trying zero-truncated negative binomial 1
full.mod_nb<-glmmTMB(formula=pld~population+year+(1|jar_id), family='truncated_nbinom1', data=data)
summary(full.mod_nb)
full.mod_nb_resid<-residuals(full.mod_nb)
full.mod_nb_fitted<-fitted(full.mod_nb)
plot(full.mod_nb_resid~full.mod_nb_fitted)
hist(full.mod_nb_resid)
qqnorm(full.mod_nb_resid)
qqline(full.mod_nb_resid)

#trying a zero-truncated negative binomial2 instead of poisson
full.mod_nb2<-glmmTMB(formula=pld~population+year+(1|jar_id), family='truncated_nbinom2', data=data)
summary(full.mod_nb2)
full.mod_nb2_resid<-residuals(full.mod_nb2)
full.mod_nb2_fitted<-fitted(full.mod_nb2)
plot(full.mod_nb2_resid~full.mod_nb2_fitted)
hist(full.mod_nb2_resid)
qqnorm(full.mod_nb2_resid)
qqline(full.mod_nb2_resid)

##just 2022
minuca22$jar_id<-as.factor(minuca22$jar_id)

mod22<-glmmTMB(formula=pld~population+(1|jar_id), family='truncated_poisson', data=minuca22)
summary(mod22)  
summary(glht(mod22, mcp(Site="Tukey"))) #not working
mod22_resid<-residuals(mod22)
mod22_fitted<-fitted(mod22)
plot(mod22_resid~mod22_fitted)
hist(mod22_resid)
qqnorm(mod22_resid)
qqline(mod22_resid)


#what if we look at northern vs. southern?
minuca22$population<-as.factor(minuca22$population)
minuca22<-minuca22 %>% 
  mutate(north_south=case_when(population=='painter'~'South',
                               population=='cushman'~'South',
                               population=='dennis'~'North',
                               population=='scituate'~'North'))
mod22b<-glmmadmb(formula=pld~north_south+(1|jar_id), family='truncpoiss', data=minuca22)
summary(mod22b)

#just Dennis
dennis<-data %>% 
  filter(population=='Dennis')
mod_dennis<-glmmadmb(formula=pld~year+(1|jar_id), family='truncpoiss', data=dennis)
summary(mod_dennis)
mod_dennis_resid<-residuals(mod_dennis)
mod_dennis_fitted<- fitted(mod_dennis)
plot(mod_dennis_resid~mod_dennis_fitted)
hist(mod_dennis_resid)
qqnorm(mod_dennis_resid)
qqline(mod_dennis_resid)

#just scituate 
scituate<- data %>% 
  filter(population=='Scituate')
mod_scituate<-glmmadmb(formula=pld~year+(1|jar_id), family='truncpoiss', data=scituate)
summary(mod_scituate) 





#Larval survival EDA and prelim model###
str(larvae)
larvae$population<-factor(larvae$population)
larvae<-larvae %>%  #dataset has some differences in what populations are named
  mutate(population=recode(population, Cushman='cushman',
                           painterainter='painter',
                           Scituate='scituate'), 
         jar=case_when(
           endsWith(jar_ID, '1') ~ '1', 
           endsWith(jar_ID, '2') ~ '2', 
           endsWith(jar_ID, '3') ~ '3', 
           endsWith(jar_ID, '4') ~ '4', 
           endsWith(jar_ID, '5') ~ '5', 
           endsWith(jar_ID, '6') ~ '6',
           endsWith(jar_ID, '7') ~ '7', 
           endsWith(jar_ID, '8') ~ '8', 
           endsWith(jar_ID, '9') ~ '9', 
           endsWith(jar_ID, '10')~'10', 
           endsWith(jar_ID, '11')~'11'))


#quick preliminary model
larvae$jar_ID<-as.factor(larvae$jar_ID)
l_mod<-glmmadmb(formula = count~population+(1|jar_ID), data = larvae, family = 'poisson')
summary(l_mod)











