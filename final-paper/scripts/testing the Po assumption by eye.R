library(readxl)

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

#Regression 1 will tell if LAT is 0 or 1 and greater
Reg1Data <- trainingdata
Reg1Data$LAT[Reg1Data$LAT== 2 |3] <- 1
Reg1 <- glm(formula = LAT ~STA_FED_COHORT_GROUP +FirstGen+IFAF_P_AGI+GENDER+RACE_ETHNIC_DESC+STS, family=binomial(link ="logit" ),  maxit = 100, data = Reg1Data)


#Regression 2 will tell if LAT is 1 (or less) or 2 and greater
Reg2Data <-trainingdata
Reg2Data$LAT[Reg2Data$LAT == 1] <- 0
Reg2Data$LAT[Reg2Data$LAT== 2 |3] <- 1
Reg2 <- glm(formula = LAT ~STA_FED_COHORT_GROUP +FirstGen+IFAF_P_AGI+GENDER+RACE_ETHNIC_DESC+STS, family=binomial(link ="logit" ),  maxit = 100, data = Reg2Data)

#Regression 3 will tell if LAT is 2 (or less) or 3 
Reg3Data <-trainingdata
Reg3Data$LAT[Reg3Data$LAT == 1 |2 ] <- 0
Reg3Data$LAT[Reg3Data$LAT== 3] <- 1
Reg3 <- glm(formula = LAT ~STA_FED_COHORT_GROUP +FirstGen+IFAF_P_AGI+GENDER+RACE_ETHNIC_DESC+STS, family=binomial(link ="logit" ),  maxit = 100, data = Reg3Data)


matrix <- matrix(c(Reg1$coefficients,Reg2$coefficients,Reg3$coefficients),nrow=3,ncol=15)
matrix[1,] <-Reg1$coefficients