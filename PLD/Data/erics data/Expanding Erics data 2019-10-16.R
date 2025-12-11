## expanding Erics data
require(here)
require(tidyverse)
require(ggplot2)


crab03<-read.csv(here('PLD','Data','erics data','2003_sanford_barley.csv'))
crab04<-read.csv(here('PLD','Data','erics data','2004_sanford_barley.csv'))
str(crab03)
str(crab04)

####Expanding 2003 data####
#elongate the data
dataset.expanded = crab03[0,]                   #first create new dataframe with headers only, no rows but all columns)
for (i in 1:length(crab03$count))               #constrain the for loop space
{
  if(crab03$count[i]>0)                         #if the "count" is positive, proceed as is, if 0, then nothing
  {
    dataset.add.count = crab03[rep(i,crab03$count[i]),]  #create a new dataset, based on the number of counts, using "rep"
    dataset.add.count$count=1                              #creates a variable called count, gives it a 1
    dataset.expanded=rbind(dataset.expanded, dataset.add.count) #row bind of the empty dataframe with headers alone and the new repeated dataframe
  }
}

#check your work
dataset.add.count           #displays the last dataframe, the last one, because it was looping across all rows
sum(crab03$count)          #returns the total sum of counts
sum(dataset.expanded$count) #returns the total sum of counts in the expanded dataframe, should equal the line above
str(dataset.expanded)
summary(dataset.expanded)
crab03.ex<-dataset.expanded #changing the name
write.csv(crab03.ex, file = '2003_sanford_barley_expanded.csv') #looks good to me!

####Expanding 2004 data####
dataset.expanded = crab04[0,]                   #first create new dataframe with headers only, no rows but all columns)
for (i in 1:length(crab04$count))               #constrain the for loop space
{
  if(crab04$count[i]>0)                         #if the "count" is positive, proceed as is, if 0, then nothing
  {
    dataset.add.count = crab04[rep(i,crab04$count[i]),]  #create a new dataset, based on the number of counts, using "rep"
    dataset.add.count$count=1                              #creates a variable called count, gives it a 1
    dataset.expanded=rbind(dataset.expanded, dataset.add.count) #row bind of the empty dataframe with headers alone and the new repeated dataframe
  }
}

#check your work
dataset.add.count           #displays the last dataframe, the last one, because it was looping across all rows
sum(crab04$count)          #returns the total sum of counts
sum(dataset.expanded$count) #returns the total sum of counts in the expanded dataframe, should equal the line above
str(dataset.expanded)
summary(dataset.expanded)
crab04.ex<-dataset.expanded

####Changing population names 2004 data####
str(crab04.ex)
levels(crab04.ex$population)
crab04.ex$population<-revalue(crab04.ex$population, c('C'='Scituate','D'='Dennis','DX'='Duxbury','H'='Harwich','W'='Wellfleet'))
##now I can write the csv because population names are right
write.csv(crab04.ex, file = '2004_sanford_barley_expanded.csv')

#combine datasets?####
crab<-rbind(crab03.ex, crab04.ex)
write.csv(crab, file = 'sanford_barley_allexpanded.csv')




