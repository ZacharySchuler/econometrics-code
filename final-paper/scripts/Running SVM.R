#Running SVM

library(OCAPIS)
library(readxl)
library(varhandle)

#inputting the trainingdata
trainingdata <- read_excel("Research paper/trainingdata.xlsx")

#Data Cleaning for training data

trainingdata <- trainingdata[-1] #removes student ID
trainingdata$FirstGen[is.na(trainingdata$FirstGen)] <- 0
trainingdata$IFAF_P_AGI <- gsub(",", "", trainingdata$IFAF_P_AGI)
trainingdata$IFAF_P_AGI <- as.numeric(trainingdata$IFAF_P_AGI) 
trainingdata$GENDER <- gsub("m", "M", trainingdata$GENDER)
trainingdata$GENDER <- gsub("f", "F", trainingdata$GENDER)
trainingdata$RACE_ETHNIC_DESC <- gsub("Two or more races", "Two or More Races", trainingdata$RACE_ETHNIC_DESC)
trainingdata$RACE_ETHNIC_DESC <- gsub("Non-resident alien", "Non-Resident Alien", trainingdata$RACE_ETHNIC_DESC)
trainingdata$STS <- as.numeric(trainingdata$STS) 
trainingdata <-subset(trainingdata, RACE_ETHNIC_DESC!="Non-Resident Alien")
trainingdata <-na.omit(trainingdata)#omits all blanks from trainingdata (need this to run the algorihtm)

traininglabels <- c(trainingdata$LAT)#creates a vector of traininglabels

#creates dummy variablles for all catagorical variables
DummyRace <-to.dummy(trainingdata$RACE_ETHNIC_DESC, "Race")
DummyGender <- to.dummy(trainingdata$GENDER, "Gender")
DummyCohort <-to.dummy(trainingdata$STA_FED_COHORT_GROUP, "Cohort")


 #reconstruct the trainingdata using dummy variables
TrainSet = data.frame("2016F" = DummyCohort[,2],
                      "2017F" = DummyCohort[,3],
                      "2018F" = DummyCohort[,4],
                      FirstGen = trainingdata[2],
                      IFAF_P_AGI=trainingdata[,3],
                      GENDER= DummyGender[,2],
                      Race.NativeAmerican=DummyRace[,1],
                      Race.Asain= DummyRace[,2],
                      Race.Black = DummyRace[,3], 
                      Race.Hawaiian = DummyRace[,4],
                      Race.Hispanic = DummyRace[,5],
                      Race.Two = DummyRace[,7],
                      Race.Unknown = DummyRace[,6]+DummyRace[,8],
                      STS = trainingdata[6])

#Inputting testing data
testingdata <- read_excel("Research paper/testingdata.xlsx")

#Data Cleaning for training data
testingdata <- testingdata[-1]#removes id
testingdata$FirstGen[is.na(testingdata$FirstGen)] <- 0
testingdata$IFAF_P_AGI <- gsub(",", "", testingdata$IFAF_P_AGI)
testingdata$IFAF_P_AGI <- as.numeric(testingdata$IFAF_P_AGI) 
testingdata$GENDER <- gsub("m", "M", testingdata$GENDER)
testingdata$GENDER <- gsub("f", "F", testingdata$GENDER)
testingdata$RACE_ETHNIC_DESC <- gsub("Two or more races", "Two or More Races", testingdata$RACE_ETHNIC_DESC)
testingdata$RACE_ETHNIC_DESC <- gsub("Non-resident alien", "Non-Resident Alien", testingdata$RACE_ETHNIC_DESC)
testingdata$STS <- as.numeric(testingdata$STS) 
testingdata <-subset(testingdata, RACE_ETHNIC_DESC!="Non-Resident Alien")
testingdata <-na.omit(testingdata)

testinglabels <- c(testingdata$LAT)#creates a vector of testinglabels

#Dummy variables for testing data
DummyRaceTest <-to.dummy(testingdata$RACE_ETHNIC_DESC, "Race")
DummyGenderTest <- to.dummy(testingdata$GENDER, "Gender")
DummyCohortTest <-to.dummy(testingdata$STA_FED_COHORT_GROUP, "Cohort")

#recreates testingdata using dummy variables
TestSet = data.frame("2016F" = DummyCohortTest[,2],
                      "2017F" = DummyCohortTest[,3],
                      "2018F" = DummyCohortTest[,4],
                      FirstGen = testingdata[2],
                      IFAF_P_AGI=testingdata[,3],
                      GENDER= DummyGenderTest[,2],
                      Race.NativeAmerican=DummyRaceTest[,1],
                      Race.Asain= DummyRaceTest[,2],
                      Race.Black = DummyRaceTest[,3], 
                      Race.Hawaiian = DummyRaceTest[,4],
                      Race.Hispanic = DummyRaceTest[,5],
                      Race.Two = DummyRaceTest[,6],
                      Race.Unknown = DummyRaceTest[,7],
                      STS = testingdata[6])

#trains the model. 
Model <-svmofit(TrainSet,traininglabels,TRUE,.1,.1)

PredictedLabels <-svmopredict(Model, TestSet)


#From the documentation, how the function is supposed to be run
'
# Classifying using SVMOP using weights perinstance, cost=0.1 and gamma=0.1
modelstrain<-svmofit(traindata,trainlabels,TRUE,.1,20.1)
predictions<-svmopredict(modelstrain,testdata)
sum(predictions[[2]]==testlabels)/nrow(dattest)
'



