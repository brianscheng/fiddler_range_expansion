##Data clean up and expansion
#Initial data entry format was not right for analysis

require(here)

uca<-read.csv(here('PLD','Data','Uca Development Data.csv'))

#Create Expanded Dataframe-Brian ####

dataset<-data2
dataset$fails<-dataset$initial-dataset$survivors #add "failures" as a new column Jori- not needed
names(dataset)[names(dataset)=="survivors"]<-c("success")#rename the dataframe columns so the for loops work correctly
names(dataset)[names(dataset)=="fails"]<-c("failure") #Jori- don't think I need this or line above
dataset.expanded = dataset[0,]
for (i in 1:length(dataset$success))
{
  if(dataset$success[i]>0)
  {
    dataset.add.succ = dataset[rep(i,dataset$success[i]),]
    dataset.add.succ$success=1
    dataset.add.succ$failure=0
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
  if(dataset$failure[i]>0)
  {
    dataset.add.fail = dataset[rep(i,dataset$failure[i]),]
    dataset.add.fail$success=0
    dataset.add.fail$failure=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.fail)
  }
}
str(dataset.expanded) #check your work, the number of rows should equal the number of trials
#### Create expanded dataframe- Jori####
dataset<-uca
dataset.expanded = dataset[0,]
for (i in 1:length(dataset$X..of.Megalopae))
{
  if(dataset$X..of.Megalopae[i]>1)
  {
    dataset.add.succ = dataset[rep(i,dataset$success[i]),]
    dataset.add.succ$success=1
    dataset.add.succ$failure=0
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
  if(dataset$failure[i]>0)
  {
    dataset.add.fail = dataset[rep(i,dataset$failure[i]),]
    dataset.add.fail$success=0
    dataset.add.fail$failure=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.fail)
  }
}
str(dataset.expanded) #check your work, the number of rows should equal the number of trials



#Summer 2022####
#### Create expanded dataframe- Jori####
uca<-read_xlsx('Megalopae_tracking_sheet.xlsx')

dataset<-uca
dataset.expanded = dataset[0,]
for (i in 1:length(dataset$num_meg))
{
  if(dataset$num_meg[i]>1)
  {
    dataset.add.succ = dataset[rep(i,dataset$num_meg[i]),]
    dataset.add.succ$num_meg=1
    dataset.expanded=rbind(dataset.expanded, dataset.add.succ)
  }
}
str(dataset.expanded) #check your work, the number of rows should equal the number of trials

