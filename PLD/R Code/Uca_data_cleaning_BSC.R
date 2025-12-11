#this code cleans Eric's data

library(readxl)
library(tidyr)
library(tidyverse)
library(here)

data = read_excel(path = here("PLD/Data/erics data/Uca_megalopae_2003_Sanford-1.xls"), sheet = "Sheet1")
str(data)
data = data[,c(1:30)] #retain first 30 columns only, right of this are summary stats
data[3,5]<-NA         #remove some text in original data
data[4,5]<-NA         #remove some text in original data
data$C3.18...5<-as.numeric(data$C3.18...5) #convert character string to numeric
str(data)

#convert from wide format to long
data2<-gather(data,mother,count,C1.18...3:D4.26...30)

#data2 is now in long format
str(data2)

#rename variables for convenience
data2<- data2%>%
  rename(pld = day...1)  %>%
  rename(date = date...2)

#ditch the nas
data3<-na.omit(data2)

#expand frequency counts to individual plds

dataset<-data3 #first clone your dataframe and call it 'dataset' so you don't have to rename stuff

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
rm(dataset.add.succ) #cleanup after code

#dataset.expanded is now in long format
str(dataset.expanded)
sum(data3$count)             #916 megalopae finished the 2003 experiments
length(dataset.expanded$pld) #916 megalopae in expanded dataframe

#now creating the experimental metadata from the column names
dataset.expanded$site<-factor(substring(dataset.expanded$mother,1,1)) #extract first character, create new variable
dataset.expanded$site<-recode(dataset.expanded$site, C = "Scituate", D = "Dennis") #rename 
dataset.expanded$mother.ID<-as.integer(substring(dataset.expanded$mother,2,2))
dataset.expanded$temperature<-as.numeric(substring(dataset.expanded$mother,4,5))
dataset.expanded$mother <- NULL #drop this column which is no longer needed
dataset.expanded$count  <- NULL #drop this column which is no longer needed

#check that all looks good
unique(dataset.expanded$site)
unique(dataset.expanded$mother.ID)
unique(dataset.expanded$temperature)
str(dataset.expanded)
summary(dataset.expanded)

#write dataframe
write.csv(x = dataset.expanded, file = here("PLD/Data/erics data/Sanford_Uca_2003_long_format.csv"))
