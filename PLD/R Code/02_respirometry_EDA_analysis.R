#EDA and Anaylsis of O2 consumption data

require(here)
require(respR)
require(lubridate)
require(glmmTMB)
require(multcomp)
require(lme4)
require(agricolae)
source(here('PLD','R Code','00_dataclean.R')) #calling environmental vars 

#ggplot color pallete
cbPalette <- c("#999999", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

#code to run before resp rate calculations####
resp$meg_id<-factor(resp$meg_id)
str(resp)

resp$date_time<-as.POSIXct(paste(resp$Date, resp$Time), format="%Y-%m-%d %H:%M:%S")   #creating new date_time column to calculate delta_t
resp<- resp %>% 
  group_by(meg_id) %>% 
  mutate(time_0 = first(date_time)) %>%                           #create column for the first time stamp for each meg
  ungroup() %>% 
  mutate(delta = difftime(time1 = date_time, time2 = time_0, units = 'mins'))     #create new delta t column 
str(resp)

resp<-as.data.frame(resp)
resp$delta<-as.numeric(resp$delta)


#test<-resp %>% 
  #filter(population!='control') 
#test$mom_id<-droplevels(test$mom_id)         # there is a difference in number of meg_id levels

#setdiff(levels(test$mom_id), levels(meg$meg_id)) # gets the levels that is in test/resp but not meg
#WD2_c- did not get a weight on this one, could not find in the vial
##ABOVE CODE IS IN THE DATA_CLEAN SCRIPT##


#EDA####
#look at O2 concentration over time by population and meg
resp %>% 
  ggplot(aes(x=delta, y=Value, color=meg_id))+
  geom_jitter(height=1, width = 0.5, alpha=0.5)+
  geom_smooth(method = 'lm')+
  facet_wrap(~population, scales = 'free_x')+
  theme(legend.position = 'none')

#Meg wieght EDA
meg<-meg %>%                                           #adding a population column
  mutate(population = case_when(startsWith(meg_id, 'PA') ~ 'Painter', 
                                startsWith(meg_id, 'CU') ~ 'Cushman', 
                                startsWith(meg_id, 'SC') ~ 'Scituate', 
                                startsWith(meg_id, 'WD') ~ 'Dennis'))
meg$meg_id<-factor(meg$meg_id)
meg$population<- factor(meg$population)
levels(meg$meg_id)
str(resp)
resp$mom_id<-factor(resp$mom_id)

meg %>% 
  ggplot(aes(x=population, y=meg_weight, color=population))+
  geom_boxplot()+
  geom_jitter(width = 0.3, size=2)


#data reformating for respR and package exploration####

controls<-resp %>%                    #create a new dataframe with just the controls
  filter(population=='control', 
         delta <1400)

resp<-resp %>% 
  filter(meg_id!= 'WD2_c',             #getting rid of meg WD2_c- Meg was lost, and a weight could not be gathered
         population!='control')        #getting rid of controls now that they are in their own dataframe
  

resp<-left_join(resp, meg, by='meg_id')       #making new dataframe that has meg weights as well, but without controls
  
  
resp_wide<- resp %>%                          #respR needs the data to be in 'wide' format, making resp datagrame into wide format
  select(meg_id, delta, Value, meg_weight) %>% 
  pivot_wider(names_from = meg_id, 
              values_from = c(Value, meg_weight), 
              names_glue = '{meg_id}_{.value}') 
  
resp_wide<-as.data.frame(resp_wide)
str(resp_wide)
resp_wide$delta<-as.numeric(resp_wide$delta)

controls<- controls %>%                         #converting controls to wide format
  select(meg_id, delta, Value) %>% 
  mutate(row = row_number()) %>%
  pivot_wider(names_from = meg_id, 
              values_from = Value) %>% 
  select(-row)
controls<-as.data.frame(controls)
str(controls)
controls$delta<-as.numeric(controls$delta)

#trying to calculate respiration rate with first meg 
resp_test<-resp_wide %>% 
  select(1,2,44) %>% 
  drop_na() 

resp_test_calc<-resp_test %>% 
  calc_rate(from = 0, to = 1100, by = 'time') %>% 
  print() %>% 
  adjust_rate(calc_rate.bg(controls, time=1, oxygen = 2:13)) %>%
  print() %>% 
  convert_rate(oxy.unit = 'mgl-1', 
              time.unit = 'm', 
              output.unit = 'mg/s/kg', 
              volume= 7, 
              mass = resp_test[2,3])

summary(resp_test_calc)
rate_sum<-as.data.frame(do.call(cbind, summary(resp_test_calc)$summary))
rate_sum$meg_id<- colnames(resp_test)[2]
rate_sum$meg_id<- substr(rate_sum$meg_id, 1,5)                                  #making sure that meg_d data is not lost


#Base for loop code for resp rat4e calculation####
#I need to calculate the resp rate for the megs for each expirement date at a time, following code is used as a base for each day below

meg_resp_calc = rate_sum[0,]                                    #create new dataset


for (x in 2:43) {
  meg_resp<-resp_wide %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1,(x),(x+42)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(controls, time=1, oxygen = 2:13)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- colnames(meg_resp)[2]                         #putting mom ID into the summary stats so it is not lost
  rate_sum$meg_id<- substr(rate_sum$meg_id, 1,5)
  
  rate_sum$mass<- rate_sum[1,19]                                  #rename columns to general names without meg_id in them
  rate_sum$rate.m.spec<- rate_sum[1,22]
  rate_sum$rate.output<- rate_sum[1,25]
  
  rate_sum<- rate_sum %>% 
    select(-19, -22, -25)
  
  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}


#Calculate weight corrected repiration rates for all megs- data has been written into csv file: meg_resp_calc.csv####

#calcuated the rates separtely for each day, because controls were run on each day 
#and we need to adjust for backgroud respiration rates based on the controls run each day

meg_resp_calc = rate_sum[0,]                                    #create new dataset for all rates to go into

jul_20<-resp_wide %>% 
  select(delta, 
         CU3_a_Value,CU3_b_Value, SC3_a_Value, 
         SC3_b_Value, WD6_a_Value,  
         WD2_a_Value, PA4_a_Value, 
         PA4_b_Value, CU3_a_meg_weight,
         CU3_b_meg_weight,
         SC3_a_meg_weight, SC3_b_meg_weight, 
         WD6_a_meg_weight,WD2_a_meg_weight, 
         PA4_a_meg_weight, PA4_b_meg_weight)

jul_20_con<-controls %>% 
  select(delta, control_20a, control_20b)



for (x in 2:9) {
  meg_resp<-jul_20 %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1, (x), (x+8)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(jul_20_con, time=1, oxygen = 2:3)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- substr(colnames(meg_resp)[2],1,5)             #putting mom ID into the summary stats so it is not lost
  
  
  #rate_sum$mass<- rate_sum[1,19]                                  #rename columns to general names without meg_id in them
  #rate_sum$rate.m.spec<- rate_sum[1,22]
  #rate_sum$rate.output<- rate_sum[1,25]
  
  #rate_sum<- rate_sum %>% 
    #select(-19, -22, -25)
  
  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}


jul_21<-resp_wide %>% 
  select(delta, WD2_b_Value, SC5_a_Value, 
         SC6_a_Value, CU5_a_Value, 
         PA1_a_Value, WD2_b_meg_weight,
         SC5_a_meg_weight, SC6_a_meg_weight, 
         CU5_a_meg_weight, PA1_a_meg_weight)
jul_21_con<- controls %>% 
  select(delta, control_21a, control_21b)


for (x in 2:6) {
  meg_resp<-jul_21 %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1, (x),(x+5)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(jul_21_con, time=1, oxygen = 2:3)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- substr(colnames(meg_resp)[2],1,5)                         #putting mom ID into the summary stats so it is not lost

  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}


jul_25<-resp_wide %>% 
  select(delta, WD11_a_Value, WD11_b_Value, 
         SC3_c_Value, SC9_a_Value, 
         PA1_b_Value, CU3_c_Value, 
         SC4_a_Value, WD11_a_meg_weight, 
         WD11_b_meg_weight, SC3_c_meg_weight, 
         SC9_a_meg_weight, PA1_b_meg_weight, 
         CU3_c_meg_weight, SC4_a_meg_weight)

jul_25_con<- controls %>% 
  select(delta, control_25a, control_25b) 

for (x in 2:8) {
  meg_resp<-jul_25 %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1, (x),(x+7)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(jul_25_con, time=1, oxygen = 2:3)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- substr(colnames(meg_resp)[2],1,5)             #putting meg ID into the summary stats so it is not lost
  
  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}


jul_26 <-resp_wide %>% 
  select(delta, CU1_a_Value, CU8_a_Value, 
         PA4_c_Value, PA2_a_Value, 
         WD6_b_Value, WD6_c_Value, 
         WD11_c_Value,  WD9_a_Value,
         CU1_a_meg_weight, CU8_a_meg_weight, 
         PA4_c_meg_weight, PA2_a_meg_weight, 
         WD6_b_meg_weight, WD6_c_meg_weight, 
         WD11_c_meg_weight, WD9_a_meg_weight) %>% 
  filter(delta<1400)                                    #I apparantly did not change the day on the Presens machine before collecting data for the next day so values were much higher than previous values for every vial

jul_26_con<- controls %>% 
  select(delta, control_26a, control_26b)

for (x in 2:9) {
  meg_resp<-jul_26 %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1, (x),(x+8)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(jul_26_con, time=1, oxygen = 2:3)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- substr(colnames(meg_resp)[2],1,5)                         #putting mom ID into the summary stats so it is not lost
  
  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}


jul_27<- resp_wide %>% 
  select(delta, CU4_a_Value, CU2_a_Value, 
         CU1_b_Value, WD11_d_Value, 
         SC3_d_Value, SC5_b_Value, 
         SC6_b_Value, PA4_d_Value, 
         CU4_a_meg_weight, CU2_a_meg_weight, 
         CU1_b_meg_weight, WD11_d_meg_weight, 
         SC3_d_meg_weight, SC5_b_meg_weight, 
         SC6_b_meg_weight, PA4_d_meg_weight)
jul_27_con<-controls %>% 
  select(delta, control_27a, control_27b)

for (x in 2:9) {
  meg_resp<-jul_27 %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1, (x),(x+8)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(jul_27_con, time=1, oxygen = 2:3)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- substr(colnames(meg_resp)[2],1,5)                         #putting mom ID into the summary stats so it is not lost
  
  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}


jul_28<-resp_wide %>% 
  select(delta, SC2_a_Value, 
         WD11_e_Value, WD10_a_Value, 
         CU5_b_Value, SC10_a_Value, 
         SC10_b_Value, SC2_a_meg_weight, 
         WD11_e_meg_weight, WD10_a_meg_weight, 
         CU5_b_meg_weight, SC10_a_meg_weight, 
         SC10_b_meg_weight)

jul_28_con<- controls %>% 
  select(delta, control_28a, control_28b)

for (x in 2:7) {
  meg_resp<-jul_28 %>%                                              #start by selecting the row for every individual so that the NAs can be dropped
    select(1, (x),(x+6)) %>% 
    drop_na()
  
  meg_resp_rate<-meg_resp %>% 
    calc_rate(from = 0, to=4000, by='time') %>%                   #chose 0-4000 minuts because I didn't want to have to change for each iteration
    print() %>% 
    adjust_rate(calc_rate.bg(jul_28_con, time=1, oxygen = 2:3)) %>%   #this computes the mean of all of the controls and then adjusts the individual rates with the mean
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', 
                 time.unit = 'm', 
                 output.unit = 'mg/s/kg', 
                 volume= 7, 
                 mass = meg_resp[2,3])
  
  rate_sum<-as.data.frame(do.call(cbind, summary(meg_resp_rate)$summary))  #extracting rate and other summary numbers
  
  rate_sum$meg_id<- substr(colnames(meg_resp)[2],1,5)                         #putting mom ID into the summary stats so it is not lost
  
  meg_resp_calc<-rbind(meg_resp_calc, rate_sum)                   #sticking these data in our data frame
}

meg_resp_calc<- meg_resp_calc %>% 
  select(meg_id, rate, rsq, adjustment, rate.adjusted, mass, rate.output, output.unit) %>%   # selecting only the columns that are relevent
  mutate(population= case_when(startsWith(meg_id,'CU') ~ 'Cushman',                          #creating a population column
                               startsWith(meg_id, 'PA') ~ 'Painter', 
                               startsWith(meg_id,'SC') ~ 'Scituate', 
                               startsWith(meg_id,'WD') ~ 'Dennis'))

#respR functions seem to spit out factors instead of numerical vectors, changing columns to right type of object below
str(meg_resp_calc)

#write meg_resp_calc to an excel file
write.csv(meg_resp_calc, 'Respirometry/Data/meg_resp_calc.csv', row.names = TRUE)


#EDA and Analysis####
#EDA on meg_resp_calc- rate.output is the final rate after adjusting for background resp rate and weight of the meg
str(meg_resp_calc)

range(meg_resp_calc$rate.output) ##all negative!
meg_resp_calc %>% 
  ggplot(aes(x=rate.output))+
  geom_histogram(bins = 17)


#rate.output
meg_resp_calc %>%                                               #boxplot of rate.output by population
  ggplot(aes(x=population, y=rate.output, color=population))+
  geom_boxplot()+
  geom_jitter(width=0.3, alpha=0.6)+
  labs(x='Population', 
       y='Respiration rate (mgO2/sec/kg)')+
  theme_classic()+
  theme(legend.position = 'none')


meg_resp_calc %>%                                               #Boxplot of rate.output by experiment date
  ggplot(aes(x=exp_date, y=rate.output, color=exp_date))+
  geom_boxplot()+
  geom_jitter(data = meg_resp_calc, aes(x=exp_date, y=rate.output, color=exp_date), width = 0.3)+
  labs(x='Experiment Date', 
       y='Respiration rate (mgO2/sec/kg)')+
  theme_classic()+
  theme(legend.position = 'none')

meg_resp_calc %>%                                               #faceted scatter plot of rate.output byt population and exp. date
  ggplot(aes(x=population, y=rate.output, color=population))+
  geom_jitter(data = meg_resp_calc, aes(x=population, y=rate.output), width = 0.3)+
  facet_grid(population~exp_date, scales = 'free_x')+
  theme_bw()+
  theme(axis.title.x = element_blank(), 
        axis.text.x = element_blank(), 
        legend.position = 'none')+
  ylab('Respiration rate (mgO2/sec/kg)')

meg_resp_calc %>%                                               #same as above except faceted the opposite way
  ggplot(aes(x=population, y=rate.output, color=population))+
  geom_jitter(data = meg_resp_calc, aes(x=population, y=rate.output), width = 0.3, size=2)+
  facet_grid(exp_date~population, scales = 'free_x')+
  theme_bw()+
  labs(y='Respiration rate (mgO2/sec/kg)')+
  theme(axis.title.x = element_blank(), 
        axis.text.x = element_blank(), 
        legend.position = 'none')

#r2 values
meg_resp_calc %>%                                               #scatter plot of R squared values for each meg by meg_id
  ggplot(aes(x=meg_id, y=rsq, color=population))+
  geom_point()+
  facet_wrap(~population, scales = 'free_x')+
  labs(x= 'Individual megalopae', 
       y='R squared of linear equation of raw O2 data')+
  theme_bw()+
  theme(axis.text.x=element_text(angle=45), 
        legend.position = 'none')
  

meg_resp_calc %>%                                               #scatter plot of R squared values by population and exp. start date
  ggplot(aes(x=population, y=rsq, color=population))+           #seems like something is going on for Jul 26 experiment
  geom_jitter(width = 0.3, alpha=0.6)+
  facet_grid(population~exp_date)+
  labs(x='Population', 
       y='R squared of linear equation of raw O2 data')+
  theme_bw()+
  theme(axis.text.x = element_blank(), 
        axis.title.x = element_blank(), 
        legend.position = 'none')

#adjustment rate (background respiration rate)

meg_resp_calc %>% 
  ggplot(aes(x=adjustment))+
  geom_histogram()

meg_resp_calc %>% 
  group_by(exp_date) %>% 
  ggplot(aes(x=exp_date, y=adjustment, color='#999999'))+
  geom_jitter(width=0.3, alpha=0.6, size=2)+
  #geom_jitter(data = meg_resp_calc, aes(x=exp_date, y=rate.adjusted, color="#E69F00"), width=0.3, alpha=0.6)+
  geom_jitter(data = meg_resp_calc, aes(x=exp_date, y=rate.output, color="#F0E442"), width=0.3, alpha=0.6, size=2)+
  scale_color_discrete(labels=c('Background respiration rate (mgO2/sec)', 'Weight adjusted rate (mgO2/sec/kg)'))+
  guides(color=guide_legend(title="Legend"))+
  facet_grid(~exp_date)+
  theme_bw()+
  theme(axis.text.x = element_blank(), 
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14), 
        axis.text.y = element_text(size=14),
        strip.text.x = element_text(size = 14),
        legend.position = 'none')+
  ylab('Respiration rate')

#rate (rate without background rate and weight factored in)

meg_resp_calc %>%                             #rate by population
  ggplot(aes(x=population, y=rate))+
  geom_boxplot()+
  geom_jitter(data=meg_resp_calc, aes(x=population, y=rate), width=0.3)

meg_resp_calc %>%                             #histogram of rate
  ggplot(aes(x=rate))+
  geom_histogram(bins=20)

meg_resp_calc %>%                             #histogram of rate by population
  ggplot(aes(x=rate))+
  geom_histogram(bins = 20)+
  facet_wrap(~population, ncol=1)

meg_resp_calc %>%                             #rate by experiment date
  ggplot(aes(x=exp_date, y=rate, color=exp_date))+
  geom_boxplot()+
  geom_jitter(data=meg_resp_calc, aes(x=exp_date, y=rate, color=exp_date))
  
#testing indiidual meg rates with excel rates
#CU1_a- excel calculation is -0.0008
meg_resp_calc %>% 
  filter(meg_id=='CU1_a') %>%     #respR calc is -0.000760946
  select(rate)

resp_wide %>%                     #checking to make sure detla_t is the same
  select(delta, CU1_a_Value) %>% 
  drop_na()

#PA4_a- excel calculation is -0.0008
meg_resp_calc %>% 
  filter(meg_id=='PA4_a')         #respR calc is -0.000814864
resp_wide %>% 
  select(delta, PA4_a_Value) %>% 
  drop_na()

#WD11_d- excel calc is -0.0008
meg_resp_calc %>% 
  filter(meg_id=='WD11_d')        #respR calc is -0.000817294
resp_wide %>% 
  select(delta, WD11_d_Value) %>% 
  drop_na()

#WD11_a- excel calc is -0.0011
meg_resp_calc %>% 
  filter(meg_id=='WD11_a')        #respR calc is -0.001118013

##SC6_b- excel calc is -0.0008
meg_resp_calc %>% 
  filter(meg_id=='SC6_b')         #respR rate is -0.000805963
resp_wide %>% 
  select(delta, SC6_b_Value) %>% 
  drop_na()

#Mass
meg_resp_calc %>% 
  ggplot(aes(x=population, y=mass, color=population))+
  geom_boxplot()+
  geom_jitter(data = meg_resp_calc, aes(x=population, y=mass, color=population), width=0.3)+
  theme_classic()+
  theme(legend.position = 'none')+
  labs(y='Weight (mg)', 
       x='Population')
  

meg_resp_calc %>% 
  ggplot(aes(x=exp_date, y=mass, color=exp_date))+
  geom_boxplot()+
  geom_jitter(data = meg_resp_calc, aes(x=exp_date, y=mass, color=exp_date), width=0.3)+
  theme_classic()+
  theme(legend.position = 'none')+
  labs(x='Experiment Date', 
       y='Weight (mg)')
#quickly, glm to test if population or experiment date have an effect on meg weight
meg_resp_calc %>% 
  ggplot(aes(x=mass))+
  geom_histogram(bins = 20)+
  theme_bw()+
  labs(x='Weight (mg)', 
       y='Count')
weight_mod1<- lm(formula=mass~population, data = meg_resp_calc)
summary(weight_mod1)
weight_anov<-aov(weight_mod1)
summary(weight_anov)
weight_tukey <- TukeyHSD(weight_anov)
weight_tukey



#exploration of July 26 data- this was the problem child with really low R2 values
jul_26_con %>% 
  ggplot(aes(x=delta, y=control_26a))+
  geom_point()

jul_26_con %>% 
  select(delta, control_26a) %>% 
  drop_na()

jul_26 %>%
  select(-ends_with('t')) %>%
  pivot_longer(!delta, names_to = 'meg_id', 
               values_to = 'value') %>%
  ggplot(aes(x=delta, y=value))+
  geom_point()+
    facet_wrap(~meg_id)



summary(glm(rate.output~population, data=meg_resp_calc, family = 'gaussian'))

summary(glmmTMB(rate.output~population+(1|exp_date), data = meg_resp_calc, family = 'gaussian'))

summary(glm(rate.output~exp_date, data = meg_resp_calc, family = 'gaussian'))
summary(glm(rate.output~exp_date+population, data = meg_resp_calc, family = 'gaussian'))  
  
#Model validation####

mod<- glmmTMB(rate.output~population+(1|exp_date), data = meg_resp_calc, family = 'gaussian')

mod_resid<-residuals(mod, type = 'response')
mod_fitted<- fitted.values(mod)
plot(mod_resid~mod_fitted)
hist(mod_resid)
qqnorm(mod_resid)
qqline(mod_resid)

#Urchin example####


#Sea urchin data#
urchins.rd %>% 
  inspect(time = 1, oxygen=14) %>% 
  calc_rate(from= 0, to=45, by='time') %>% 
  print() %>% 
  adjust_rate(
    calc_rate.bg(urchins.rd, time = 1, oxygen = 18:19)) %>% 
  print() %>% 
  convert_rate(oxy.unit = 'mgl-1', time.unit = 'm', 
               output.unit = 'mg/s/kg', volume= 1.09, mass = 0.19) %>% 
  summary()
#seems like you have to calculate rate for each individual at a time??
summary(calc_rate(urchins.rd, from = 0, to = 45, by = 'time')) 


rate_summary<- data.frame()
for(x in 2:17) {
  rate<- urchins.rd %>% 
    inspect(time = 1, oxygen=(2)) %>% 
    calc_rate(from= 0, to=45, by='time') %>% 
    adjust_rate(
      calc_rate.bg(urchins.rd, time = 1, oxygen = 18:19)) %>% 
    convert_rate(oxy.unit = 'mgl-1', time.unit = 'm', 
                 output.unit = 'mg/s/kg', volume= 1.09, mass = 0.19)
  
  rate_sum<-unlist(summary(rate))
  as.numeric(unlist(rate_sum))
  rbind()
  
} #column numbers of the oxygen concentrations

#Trial code with urchin data#
urchins.rd %>% 
  inspect(time = 1, oxygen=14) %>% 
  calc_rate(from= 0, to=45, by='time') %>% 
  print() %>% 
  adjust_rate(
    calc_rate.bg(urchins.rd, time = 1, oxygen = 18:19)) %>% 
  print() %>% 
  convert_rate(oxy.unit = 'mgl-1', time.unit = 'm', 
               output.unit = 'mg/s/kg', volume= 1.09, mass = 0.19) %>% 
  summary()
#seems like you have to calculate rate for each individual at a time??
calc_rate(urchins.rd, from = 0, to = 45, by = 'time') 

##creating for loop to calculate O2 consumption rate
#have to start with one individual because we need to have the summary data object to make an empty one for rates to be put into

rate<-urchins.rd %>%                                           #calculate rate of oxygen consumption:
  inspect(time = 1, oxygen=14) %>%                             #makes an inspect object that feeds into the calc_rate function
  calc_rate(from= 0, to=45, by='time') %>%                     #calculate rate for individual urchin
  print() %>% 
  adjust_rate(                                                 #adjust rate by background oxygen consumption from controls
    calc_rate.bg(urchins.rd, time = 1, oxygen = 18:19)) %>% 
  print() %>% 
  convert_rate(oxy.unit = 'mgl-1', time.unit = 'm',            #make sure rate is in the right units
               output.unit = 'mg/s/kg', volume= 1.09, mass = 0.19)

rate_sum<-as.data.frame(do.call(cbind, summary(rate)$summary)) #the summary object that comes from a convert_rate object is 
#a nested list, so I need to call just the summary numbers

urchin_resp = rate_sum[0,]                                        #create new dataframe for all of the rate data to go into

#for loop for calculating all rates of individuals in the dataset

for (x in 2:17) {
  
  rate<-urchins.rd %>%                                           #calculate rate of oxygen consumption:
    inspect(time = 1, oxygen=(x)) %>%                            #makes an inspect object that feeds into the calc_rate function
    calc_rate(from= 0, to=45, by='time') %>%                     #calculate rate for individual urchin
    print() %>% 
    adjust_rate(                                                 #adjust rate by background oxygen consumption from controls
      calc_rate.bg(urchins.rd, time = 1, oxygen = 18:19)) %>% 
    print() %>% 
    convert_rate(oxy.unit = 'mgl-1', time.unit = 'm',            #make sure rate is in the right units
                 output.unit = 'mg/s/kg', volume= 1.09, mass = 0.19)
  
  rate_sum<-as.data.frame(do.call(cbind, summary(rate)$summary)) #extract rate data from summary table
  
  urchin_resp=rbind(urchin_resp, rate_sum)                       #make sure all rates are saved together in one object
}



#Extra Code####
#Converting resp data to long format for respR
control_20a<-resp %>% 
  select(delta_t,Value, mom_id) %>%
  pivot_wider(names_from = mom_id, 
              values_from = Value)
control_20a %>% 
  inspect() %>% 
  calc_rate(from=0, to= 4000, by= 'time') 
#currently not working, not sure why

#can do this in tidyverse insteasd of creating many new objects
resp_wide<- resp %>% 
  select(delta_t,Value, mom_id) %>%
  pivot_wider(names_from = mom_id, 
              values_from = Value)


resp_wide %>% 
  inspect(1,2) %>% 
  calc_rate(from = 0, to = 2700, by = 'time')



