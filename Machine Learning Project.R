#Prelimnary Steps for using the dataset
library(MASS)
library(tidyverse)
UsedCars <- read_csv("us-dealers-used.csv")
UsedCars

UsedCars <- as_tibble(UsedCars)
UsedCars

UsedCars2 <- UsedCars %>% rename(resp=price) %>% relocate(resp)
UsedCars2

Orig <- UsedCars2

#- Check for N/A in data. Remove if there's any.
summary(Orig)
sum(is.na(Orig))
# If there is N/A in the data, run below
dim(Orig)
Orig <- Orig %>% na.omit()
dim(Orig)


#Initial Graphs for Response Variable
attach(Orig)
plot(resp)
hist(resp)

#Regression Model
attach(Orig)
Reg <- lm(CCS ~. , data = Orig)
summary(Reg)

Fit01 = lm(resp ~. , data=Train.set)
summary(Fit01)

# get training / validation fit
Train.fitted = predict(Fit01, newdata = Train.set)
Test.pred    = predict(Fit01, newdata = Test.set)

library(caret)          
OLS <- data.frame(
  RMSE.tr      = caret::RMSE(Train.fitted, as.matrix(Train.resp)),
  Rsquare.tr   = caret::R2(  Train.fitted,           Train.resp),
  RMSE.test    = caret::RMSE(Test.pred,    as.matrix(Test.resp)),
  Rsquare.test = caret::R2(  Test.pred,              Test.resp)
)
OLS

