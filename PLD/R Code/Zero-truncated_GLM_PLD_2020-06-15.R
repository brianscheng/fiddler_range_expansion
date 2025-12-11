##Zero-truncated GLM analysis
#Jordanna Barley
#2020-06-15

require(here)
require(tidyverse)
require(VGAM)
require(AICcmodavg)

#Purpose: We are interested in analyzing our PLD data for differences across population and time. 

uca<-read.csv(here('PLD','Data','sanford_barley_combined.csv'))

head(uca)
str(uca)
summary(uca)
hist(uca$pld)

#start with zero-truncated Poisson for full data set

mod1<-vglm(pld~population, data=uca, family = pospoisson())
mod2<-vglm(pld~year, data = uca, family = pospoisson())
mod3<-vglm(pld~population+year, data=uca, family = pospoisson())
aictab(list(mod1, mod2, mod3))

summary(mod1)
summary(mod3)

#Fitting models for just 2019 data- looking for evidence for CnGv

uca19<- uca %>% #filter 2019 data
  filter(year==2019)
hist(uca19$pld)

#fit models

mod4<-vglm(pld~population, data=uca19, family = pospoisson())
summary(mod4)
#looks like there is not significance amoung populations here

#running a negative binomal model to make sure the data are not overdispersed
mod5<-vglm(pld~population, data=uca19, family =posnegbinomial()) #model convergence issues, suggests fitting poisson instead

#Looking at Delta AIC anyways: 
aictab(list(mod4, mod5))
#mod5 is about 2 units away, which means that the extra parameter in the negative binomial model does not explain 
#anymore of the variation in the data than the Poisson model does. We can conclude that these data are not overdispersed (I think)







