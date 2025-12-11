#project crab and elongate data script 2019-09-17
require(here)
require(dplyr)
require(ggplot2)

####ELONGATE####
#first, create the dataframe
replicate<-seq(1:10)                             #a sequence of numbers so we can index the data
random<-sample(1:10, size = 10, replace = T)     #random metadata, analogous to populations or PLD
count<-sample(1:4,size = 10, replace = T)        #random integers constrained between 1 and 4, analogous to counts of megalopae
dataset<-data.frame(replicate, random, count)    #stich the data together to a dataframe
str(dataset)                                     #peek at the new dataframe

#now elongate the data
dataset.expanded = dataset[0,]                   #first create new dataframe with headers only, no rows but all columns)
for (i in 1:length(dataset$count))               #constrain the for loop space
{
  if(dataset$count[i]>0)                         #if the "count" is positive, proceed as is, if 0, then nothing
  {
    dataset.add.count = dataset[rep(i,dataset$count[i]),]  #create a new dataset, based on the number of counts, using "rep"
    dataset.add.count$count=1                              #creates a variable called count, gives it a 1
    dataset.expanded=rbind(dataset.expanded, dataset.add.count) #row bind of the empty dataframe with headers alone and the new repeated dataframe
  }
}

#check your work
dataset.add.count           #displays the last dataframe, the tenth one, because it was looping across all rows
sum(dataset$count)          #returns the total sum of counts
sum(dataset.expanded$count) #returns the total sum of counts in the expanded dataframe, should equal the line above

####INBOUND crab data####

dataset<-read.csv(here('PLD','Data',"Uca Development Data.csv"))
#Note, Brian created a "PLD" column in the data file by substracting Date with Experiment Start Date in Excel
str(dataset)

#never start your column headers with numbers or symbols, R behaves oddly
names(dataset)[names(dataset)=="X..of.Megalopae"]<-c("count") #rename the dataframe columns
names(dataset)[names(dataset)=="X..live.larvae.left"]<-c("larvae_remaining") #rename the dataframe columns

#elongate the data
dataset.expanded = dataset[0,]                   #first create new dataframe with headers only, no rows but all columns)
for (i in 1:length(dataset$count))               #constrain the for loop space
{
  if(dataset$count[i]>0)                         #if the "count" is positive, proceed as is, if 0, then nothing
  {
    dataset.add.count = dataset[rep(i,dataset$count[i]),]  #create a new dataset, based on the number of counts, using "rep"
    dataset.add.count$count=1                              #creates a variable called count, gives it a 1
    dataset.expanded=rbind(dataset.expanded, dataset.add.count) #row bind of the empty dataframe with headers alone and the new repeated dataframe
  }
}

#check your work
dataset.add.count           #displays the last dataframe, the last one, because it was looping across all rows
sum(dataset$count)          #returns the total sum of counts
sum(dataset.expanded$count) #returns the total sum of counts in the expanded dataframe, should equal the line above
str(dataset.expanded)
summary(dataset.expanded)

#eda to check
hist(dataset.expanded$PLD)
range(dataset.expanded$PLD)

library(ggplot2)
ggplot(data=dataset.expanded, aes(x=PLD))+geom_histogram()
ggplot(data=dataset.expanded, aes(x=PLD))+geom_histogram(bins=11)+facet_grid(Population~.)

#looks alright, write datafile
write.csv(dataset.expanded, file = "Uca Development Data with PLD EXPANDED 2019-09-17.csv")

####EDA on crab PLD ####

#now for summary stats, calculate mean PLD by population and mother
library(tidyr)
str(dataset.expanded)
dataset.expanded$ID.Number<-factor(dataset.expanded$ID.Number)
table(dataset.expanded$PLD,dataset.expanded$Population)

PLD.mean<-tapply(dataset.expanded$PLD,list(dataset.expanded$ID.Number,dataset.expanded$Population), mean)
data.summary<-data.frame(PLD.mean)
data.summary$mother<-row.names(data.summary)
data.summary$year<-2019
data.summary
data.summary.long<-gather(data.summary, population, PLD, UGL:UWT)

PLD.n<-tapply(dataset.expanded$PLD,list(dataset.expanded$ID.Number,dataset.expanded$Population),length)
PLD.sd<-tapply(dataset.expanded$PLD,list(dataset.expanded$ID.Number,dataset.expanded$Population), sd)
PLD.sem<-PLD.sd/sqrt(PLD.n)
data.summary2<-data.frame(PLD.sem)
data.summary2$mother<-row.names(data.summary2)
data.summary2$year<-2019
data.summary2
data.summary.long2<-gather(data.summary2, population, SEM, UGL:UWT)

data.summary3<-data.frame(PLD.n)
data.summary3$mother<-row.names(data.summary3)
data.summary.long3<-gather(data.summary3, population, N, UGL:UWT)

summary<-merge(x=data.summary.long, y=data.summary.long2)
summary2<-merge(x=summary,y=data.summary.long3)
write.csv(summary2,file="PLD summary means 2019-09-17.csv")

str(summary)
summary$population<-factor(summary$population)
summary$mother<-factor(summary$mother)
str(summary)
ggplot(summary, aes(x=population,y=PLD, color=mother))+geom_point()

ggplot(summary, aes(x=population,y=PLD, color=mother))+geom_point(position  = position_dodge(width=.3))
ggplot(summary, aes(x=population,y=PLD, color=mother))+geom_point(position  = position_dodge(width=.3))+
  geom_errorbar(aes(ymin=PLD-SEM,ymax=PLD+SEM),width=0, position = position_dodge(width=.3))

write.csv(summary,file="PLD summary means.csv")

###START HERE
ggplot(summary, aes(x=population,y=PLD))+geom_point(pch=21)

p<-ggplot(data=summary, aes(x=population,y=PLD))
p+geom_boxplot(aes(color=mother))

geom_errorbar(aes(ymin=PLD-SEM, ymax=PLD+SEM), width=0, position=position_jitterdodge())

ggplot(summary, aes(x=population,y=PLD))+geom_point()+  
  geom_errorbar(aes(ymin=PLD-SEM, ymax=PLD+SEM), width=0)

data.summary$Site<-row.names(data.summary)
data.summary
data.summary$Site[1]<-"Gloucester"
data.summary$Site[2]<-"Harwich"
data.summary$Site[3]<-"Scituate"
data.summary$Site[4]<-"Dennis"
data.summary$Site[5]<-"Wellfleet"
data.summary

#now eric's data
#merged within Excel
#changed site names from codes to towns, Cohasset = Scituate
crab<-read.csv("PLD summary means 2019-09-17 plus Sanfords data.csv")
str(crab)
summary(crab)
crab$year<-factor(crab$year)
crab.scituate<-filter(crab,population == "UNS")
crab.2019<-filter(crab, year == "2019")
crab.2019$population<-factor(x = crab.2019$population,levels =c('UGL','UNS','UWT','UHA','UWD'), labels = c("Gloucester", "Scituate","Wellfleet", "Harwich", "Dennis"))


crab$population<-factor(x = crab$population,levels =c('UGL','UNS','UDU','UWT','UHA','UWD'), labels = c("Gloucester", "Scituate","Duxbury","Wellfleet", "Harwich", "Dennis"))
crab$year<-factor(x = crab$year, levels = c("2019","2004","2003"))

ggplot(crab.scituate,aes(x=year,y=PLD))+geom_point() #2003 was a really short year for PLD, was it cold?

ggplot(crab,aes(x=population,y=PLD,color=year))+geom_point()

ggplot(crab, aes(x=population,y=PLD, color=year))+geom_point(position  = position_dodge(width=.3))

ggplot(crab, aes(x=population,y=PLD, fill=year))+geom_boxplot(position  = position_dodge())

ggplot(crab, aes(x=population,y=PLD, fill=year))+geom_boxplot(position  = position_dodge())+coord_flip()
ggplot(crab, aes(x=population,y=PLD, fill=year))+geom_boxplot(position  = position_dodge())+coord_flip()+
  scale_x_discrete(limits=rev(levels(crab$population)))+labs(y="Larval duration (days)", x="Population")

ggplot(crab.2019, aes(x=population, y=N))+geom_bar(stat="identity")+coord_flip()+
  scale_x_discrete(limits=rev(levels(crab.2019$population)))+labs(y="Sample size (megalopal count)", x="Population")
