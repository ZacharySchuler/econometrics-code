library(OCAPIS)
library(readxl)
library(varhandle)

trainingdata <- read_excel("Research paper/trainingdata.xlsx")

    #Data Cleaning for training data
    trainingdata <- trainingdata[-1] #removes student ID
    #trainingdata <- trainingdata[-1] #removes cohort
    trainingdata$FirstGen[is.na(trainingdata$FirstGen)] <- 0
    trainingdata$IFAF_P_AGI <- gsub(",", "", trainingdata$IFAF_P_AGI)
    trainingdata$IFAF_P_AGI <- as.numeric(trainingdata$IFAF_P_AGI) 
    trainingdata$GENDER <- gsub("m", "M", trainingdata$GENDER)
    trainingdata$GENDER <- gsub("f", "F", trainingdata$GENDER)
    trainingdata$RACE_ETHNIC_DESC <- gsub("Two or more races", "Two or More Races", trainingdata$RACE_ETHNIC_DESC)
    trainingdata$RACE_ETHNIC_DESC <- gsub("Non-resident alien", "Non-Resident Alien", trainingdata$RACE_ETHNIC_DESC)
    #trainingdata$RACE_ETHNIC_DESC <- gsub(" ", "", trainingdata$RACE_ETHNIC_DESC)
    trainingdata$STS <- as.numeric(trainingdata$STS) 
    trainingdata <-subset(trainingdata, RACE_ETHNIC_DESC!="Non-Resident Alien")
     #removes transfers
    trainingdata<-trainingdata[(trainingdata$STA_FED_COHORT_GROUP=="2015F" |trainingdata$STA_FED_COHORT_GROUP=="2016F" | trainingdata$STA_FED_COHORT_GROUP=="2017F" | trainingdata$STA_FED_COHORT_GROUP=="2018F" ),]
    
    
    DummyGenderTrain <-to.dummy(trainingdata$GENDER, "Gender")
    DummyCohortTrain <- to.dummy(trainingdata$STA_FED_COHORT_GROUP, "Cohort")
    DummyRaceTrain <- to.dummy(trainingdata$RACE_ETHNIC_DESC, "Race")
    
    
#idk why but this prevents an error in 
traininglabels <- c(trainingdata$LAT)

TrainSet = data.frame("2016F" = DummyCohortTrain[,2],
                      "2017F" = DummyCohortTrain[,3],
                      "2018F" = DummyCohortTrain[,4],
                      FirstGen = trainingdata[2],
                      IFAF_P_AGI=trainingdata[,3],
                      GENDER= DummyGenderTrain[,2],
                      Race.NativeAmerican=DummyRaceTrain[,1],
                      Race.Asain= DummyRaceTrain[,2],
                      Race.Black = DummyRaceTrain[,3], 
                      Race.Hawaiian = DummyRaceTrain[,4],
                      Race.Hispanic = DummyRaceTrain[,5],
                      Race.Two = DummyRaceTrain[,6],
                      Race.Unknown = DummyRaceTrain[,7],
                      STS = trainingdata[6])


#fit<-pomfit(dattrain[,-ncol(dattrain)],as.factor(dattrain[,ncol(dattrain)]),"logistic")
fit<-pomfit(TrainSet, as.factor(traininglabels),"logistic")

testingdata <- read_excel("Research paper/testingdata.xlsx")

#Data Cleaning for training data
testingdata <- testingdata[-1]#removes id
#testingdata <- testingdata[-1]#removes cohort
testingdata$FirstGen[is.na(testingdata$FirstGen)] <- 0
testingdata$IFAF_P_AGI <- gsub(",", "", testingdata$IFAF_P_AGI)
testingdata$IFAF_P_AGI <- as.numeric(testingdata$IFAF_P_AGI) 
testingdata$GENDER <- gsub("m", "M", testingdata$GENDER)
testingdata$GENDER <- gsub("f", "F", testingdata$GENDER)
testingdata$RACE_ETHNIC_DESC <- gsub("Two or more races", "Two or More Races", testingdata$RACE_ETHNIC_DESC)
testingdata$RACE_ETHNIC_DESC <- gsub("Non-resident alien", "Non-Resident Alien", testingdata$RACE_ETHNIC_DESC)
testingdata$STS <- as.numeric(testingdata$STS) 
testingdata <-subset(testingdata, RACE_ETHNIC_DESC!="Non-Resident Alien")

#making shit binary



DummyRace <-to.dummy(testingdata$RACE_ETHNIC_DESC, "Race")
DummyGender <- to.dummy(testingdata$GENDER, "Gender")
DummyCohort <-to.dummy(testingdata$STA_FED_COHORT_GROUP, "Cohort")

#testing the model


TestSet = data.frame("STA_FED_COHORT_GROUP2016F" = DummyCohort[2],
                     "STA_FED_COHORT_GROUP2017F" = DummyCohort[3],
                     "STA_FED_COHORT_GROUP2018F" = DummyCohort[4],
                     "FirstGen" = testingdata[2],
                     "IFAF_P_AGI"=testingdata[3],
                     "GENDERM"= DummyGender[2],
                     "RACE_ETHNIC_DESCAsain" = DummyRace[,2],
                     "RACE_ETHNIC_DESCBlack or African American" = DummyRace[,3], 
                     "RACE_ETHNIC_DESCHawaiian/Pacific Islander" = DummyRace[,4],
                     "RACE_ETHNIC_DESCHispanic/Latino" = DummyRace[,5],
                     "RACE_ETHNIC_DESCTwo or More Races" = DummyRace[,6],
                     "RACE_ETHNIC_DESCUnknown" = DummyRace[,7],
                     "RACE_ETHNIC_DESCWhite" = DummyRace[,8],
                     "STS" = testingdata[6]
                     )

#PredictedLabel <-predict(fit,testingdata)
PredictedLabel <-pompredict(fit,TestSet)



