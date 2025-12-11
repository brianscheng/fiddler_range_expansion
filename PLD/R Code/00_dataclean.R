### Minuca data clean up and expansion
### Source of environmental vairables for rest of code

# Data were collected by counting the number of megalopae that settled from each dar each day.
# However, for analysis we need the data to have a different row for each megalopa, so it needs to be expanded
# Data are separated by the year that they were collected

require(here)
require(readxl)
require(tidyverse)
require(lubridate)

#2003 data (Sanford et al. 2006)####
data03 = read_excel(path = here("PLD/Data/erics data/Uca_megalopae_2003_Sanford-1.xls"), sheet = "Sheet1")
str(data03)
data03 = data03[,c(1:30)] #retain first 30 columns only, right of this are summary stats
data03[3,5]<-NA         #remove some text in original data
data03[4,5]<-NA         #remove some text in original data
data03$C3.18...5<-as.numeric(data03$C3.18...5) #convert character string to numeric
str(data03)

#convert from wide format to long
data03<-gather(data03,mother,count,C1.18...3:D4.26...30)

#data2 is now in long format
str(data03)

#rename variables
data03<- data03%>%
  rename(pld = day...1)  %>%
  rename(date = date...2)

#ditch the nas
data03<-na.omit(data03)

#make sure only 18degC data is included
data03<- data03 %>% 
  separate(mother, c('mom', 'treatment', 'meg')) %>% #separate mother column into, mom ID, treatment, and meg number
  filter(treatment=='18')                            #filter out all data other than 18degC treatment


#expand frequency counts to individual plds
dataset<-data03 #first clone your dataframe and call it 'dataset' so you don't have to rename stuff

dataset.expanded = dataset[0,] #create new dataframe
for (i in 1:length(dataset$count))
{
  if(dataset$count[i]>0)
  {
    dataset.add.succ = dataset[rep(i,dataset$count[i]),]
    dataset.add.succ$count=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
}
#check work
str(dataset.expanded) #190 rows/megs
sum(data03$count) #190 megs

#make sure to name dataset a new name
minuca03<-dataset.expanded

#tidying data
str(minuca03)
minuca03$mom<-as.character(minuca03$mom)
minuca03<-minuca03 %>% 
  mutate(population=case_when(                      #make new population column
    startsWith(mom, 'C') ~ 'Scituate',     
    startsWith(mom, 'D') ~ 'Dennis')) %>% 
  mutate(year='2003',
    jar_id=mom,
    jar = case_when(endsWith(mom, '1') ~ '1',  #make new jar ID column
                         endsWith(mom, '2') ~ '2', 
                         endsWith(mom, '3') ~ '3',
                         endsWith(mom, '4') ~ '4')) 
  
  

#2004 data (Sanford et al. 2006)####
data04<-read.csv(here('PLD','Data','erics data','2004_sanford_barley.csv'))
dataset<-data04 #so I don't have to rename things in the following code
dataset.expanded = dataset[0,] #create new dataframe
for (i in 1:length(dataset$count)) #expand data
{
  if(dataset$count[i]>0)
  {
    dataset.add.succ = dataset[rep(i,dataset$count[i]),]
    dataset.add.succ$count=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
}

#check work
str(dataset.expanded) #678 rows/megs
sum(data04$count) #678 megs

#saving expanded data in another object
minuca04<-dataset.expanded

#2019 data####
data19<-read.csv(here('PLD','Data','Uca Development Data.csv'))
dataset<-data19 #first clone your dataframe and call it 'dataset' so you don't have to rename stuff

dataset.expanded = dataset[0,] #create new dataframe
for (i in 1:length(dataset$X..of.Megalopae)) #expand data
{
  if(dataset$X..of.Megalopae[i]>0)
  {
    dataset.add.succ = dataset[rep(i,dataset$X..of.Megalopae[i]),]
    dataset.add.succ$count=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
}

#check work
str(dataset.expanded) #151 rows/megs
sum(data19$X..of.Megalopae) #151 megs

#saving expanded data in another object
minuca19<- dataset.expanded
minuca19<- minuca19 %>% #renaming variables for convenience
  mutate(count=X..of.Megalopae, 
         larvae_left= X..live.larvae.left) %>% 
  select(-X..of.Megalopae, -X..live.larvae.left)


#2022 data####
data22<-read_xlsx(here('PLD','Data','Summer_22_Megalopae_tracking_sheet.xlsx'))

dataset<-data22
dataset.expanded = dataset[0,]
for (i in 1:length(dataset$count))
{
  if(dataset$count[i]>0)
  {
    dataset.add.succ = dataset[rep(i,dataset$count[i]),]
    dataset.add.succ$count=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
}

#check work
str(dataset.expanded) #443 rows/megs
sum(data22$count) #443 megs

minuca22<-dataset.expanded #saving data in another object
minuca22<-minuca22 %>% 
  mutate(north_south=case_when(population=='painter'~'South',
                               population=='cushman'~'South',
                               population=='dennis'~'North',
                               population=='scituate'~'North'))

#Combing all data into one dataset####
str(minuca03)
str(minuca04)
str(minuca19)
str(minuca22)

#2003
minuca_03<-minuca03 %>% 
  select(year, population, pld, jar, jar_id)

#2004
minuca04$population<-as.character(minuca04$population)

minuca_04<-minuca04 %>% 
  mutate(year='2004') %>% 
  mutate(jar=mom) %>%                   #renaming 'mom' for consistance across datasets
  unite(col = jar_id, population, mom, sep = '', remove = FALSE) %>% 
  mutate(population=recode(population,
                C='Scituate',
                D='Dennis',
                DX='Duxbury',
                H='Harwich',
                W='Wellfleet')) %>%
  select(year, population, pld, jar, jar_id)
  
#2019
minuca19$Population<-as.character(minuca19$Population)
minuca_19<-minuca19 %>% 
  mutate(year='2019',
    jar=ID.Number,   #rename for consistency 
    pld=PLD, 
    population=recode(Population,
      UGL='Gloucester',
      UHA='Harwich',
      UNS='Scituate',
      UWD='Dennis',
      UWT='Wellfleet'
    )) %>% 
  unite(col = jar_id, Population, ID.Number, sep = '') %>% 
  select(year, population, pld, jar, jar_id)

#2022
minuca_22<-minuca22 %>% 
  mutate(year='2022',
    jar=case_when(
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
    endsWith(jar_id, '11')~'11'),
    population=recode(population, 
                      scituate='Scituate',
                      dennis='Dennis',
                      painter='Painter',
                      cushman='Cushman')) %>% 
  select(year, population, pld, jar, jar_id)

#combining all of the datasets

data<-rbind(minuca_03, minuca_04, minuca_19, minuca_22)
  
#Survival data- 2022####
larvae<-read_xlsx(here('PLD', 'Data', 'Larvae survival tracking sheet_2022.xlsx'))

#Respirometry data####
#reading in all of the data
resp<-read_xlsx(here('Respirometry', 'Data', 'meg_respirometry_data_2022.xlsx'))
resp$date_time<-as.POSIXct(paste(resp$Date, resp$Time), format="%Y-%m-%d %H:%M:%S")
resp$Date<-as.POSIXct(resp$Date, format="%Y-%m-%d")
resp<-resp %>% 
  filter(Date!='2022-07-18', Date!='2022-07-19') %>%  #filtering out experiment started on July 18 because it was a trial run
  select(Date, Time, date_time, SensorID, SensorName, meg_id, population, delta_t, Value)

#Megalopae weight data
meg<- read_excel(here('Respirometry','Data','resp_meg_weights.xlsx'))

#respirometry calculation data
meg_resp_calc<- read.csv(here('Respirometry', 'Data', 'meg_resp_calc.csv'))

meg_resp_calc$meg_id<-as.character(meg_resp_calc$meg_id)                              #meg_id: ID of individual meg
meg_resp_calc$rate<- as.numeric(as.character(meg_resp_calc$rate))                     #rate: raw 02 consumption rate of meg
meg_resp_calc$rsq<- as.numeric(as.character(meg_resp_calc$rsq))                       #rsq: R2 value for the linear model calculating the above resp rate
meg_resp_calc$adjustment<- as.numeric(as.character(meg_resp_calc$adjustment))         #adjustment: background resp rate subtracted from raw 02 consumption rate
meg_resp_calc$rate.adjusted<- as.numeric(as.character(meg_resp_calc$rate.adjusted))   #rate.adjusted: 02 consumption corrected for the background 02 consumption
meg_resp_calc$mass<- as.numeric(as.character(meg_resp_calc$mass))                     #mass: weight in mg of the individual meg
meg_resp_calc$rate.output<- as.numeric(as.character(meg_resp_calc$rate.output))       #rate.output: rate.adjusted corrected for the weight of the meg
meg_resp_calc$output.unit<- factor(meg_resp_calc$output.unit)                         #output.unit: unit of rate.output
meg_resp_calc$population<- factor(meg_resp_calc$population)                           #population: population the indiidual meg came from 


#cleaning up environmental variables####
rm(data03)
rm(data04) 
rm(data19)
rm(data22) 
rm(dataset)
rm(dataset.add.succ)
rm(dataset.expanded)

