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
trainingdata$STS <- as.numeric(trainingdata$STS) 
trainingdata <-subset(trainingdata, RACE_ETHNIC_DESC!="Non-Resident Alien")

DummyRace <-to.dummy(trainingdata$RACE_ETHNIC_DESC, "Race")
DummyGender <- to.dummy(trainingdata$GENDER, "Gender")
DummyCohort <-to.dummy(trainingdata$STA_FED_COHORT_GROUP, "Cohort")

TrainSet = data.frame("2015F" = DummyCohort[,1],
                      "2015T" = DummyCohort[,2],
                      "2016F" = DummyCohort[,3],
                      "2016ST" = DummyCohort[,4],
                      "2016T" = DummyCohort[,5],
                      "2017F" = DummyCohort[,6],
                      "2017ST" = DummyCohort[,7],
                      "2017T" = DummyCohort[,8],
                      "2018F" = DummyCohort[,9],
                      "2018ST" = DummyCohort[,10],
                      "2018T" = DummyCohort[,11],
                     FirstGen = trainingdata[2],
                     IFAF_P_AGI=trainingdata[,3],
                     GENDER= DummyGender[,2],
                     Race.NativeAmerican=DummyRace[,1],
                     Race.Asain= DummyRace[,2],
                     Race.Black = DummyRace[,3], 
                     Race.Hawaiian = DummyRace[,4],
                     Race.Hispanic = DummyRace[,5],
                     Race.Two = DummyRace[,6],
                     Race.Unknown = DummyRace[,7],
                     Race.White = DummyRace[,8],
                     STS = trainingdata[6]  )

traininglabels <- c(trainingdata$LAT)


fit<-pomfit(TrainSet,as.factor(traininglabels),"logistic")
