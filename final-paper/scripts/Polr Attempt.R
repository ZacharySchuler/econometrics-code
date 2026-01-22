library(OCAPIS)
library(readxl)
library(varhandle)
library(MASS)
library(brant)
library(Matrix)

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

DummyRace <-to.dummy(trainingdata$RACE_ETHNIC_DESC, "Race")
DummyGender <- to.dummy(trainingdata$GENDER, "Gender")
DummyCohort <-to.dummy(trainingdata$STA_FED_COHORT_GROUP, "Cohort")

TrainSet = data.frame("2015F" = DummyCohort[,1],
                      "2016F" = DummyCohort[,2],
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
                      Race.Two = DummyRace[,6],
                      Race.Unknown = DummyRace[,7],
                      Race.White = DummyRace[,8],
                      STS = trainingdata[6],
                      LAT = trainingdata[7])

traininglabels <- c(trainingdata$LAT)


Reg1 <- polr(as.factor(LAT) ~ STA_FED_COHORT_GROUP + FirstGen + IFAF_P_AGI + GENDER + RACE_ETHNIC_DESC + STS , data = trainingdata, Hess=TRUE, method = "logistic")

Reg2 <- polr(as.factor(LAT)~ X2016F + X2017F + X2018F + FirstGen + IFAF_P_AGI+ GENDER+Race.Asain+ Race.Black+Race.Hawaiian+ Race.Hispanic+Race.Unknown+ Race.Two+ STS,Hess = TRUE, data=TrainSet)

Reg2 <- polr(as.factor(LAT)~ X2016F + X2017F + X2018F + FirstGen + IFAF_P_AGI+ GENDER+ Race.NativeAmerican+Race.Asain+ Race.Black+Race.Hawaiian+ Race.Hispanic+Race.Unknown+ Race.Two+STS,Hess = TRUE, data=TrainSet)



brant(Reg2)



