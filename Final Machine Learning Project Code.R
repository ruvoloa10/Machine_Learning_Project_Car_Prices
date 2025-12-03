#Alex Ruvolo
#-------------------------------------------------------------------------------
#A. Introduction
#-------------------------------------------------------------------------------
#Preliminary Steps for using the dataset
#Prelimnary Steps for using the dataset
library(MASS)
library(tidyverse)
library(dplyr)
UsedCars <- read_csv("ca-dealers-used.csv")
UsedCars

UsedCars <- as_tibble(UsedCars)
UsedCars

#remove variables
UsedCars = select(UsedCars, -id, -vin, -stock_no, -make, -model, -trim, -body_type, -fuel_type, -seller_name, -street, -city, -state, -zip)
UsedCars

#UsedCarsScale = select(UsedCars, -id, -vin, -stock_no, -make, -model, -trim, -body_type, -fuel_type, -seller_name, -street, -city, -state, -zip, -vehicle_type, -drivetrain, -transmission, -engine_block )
#UsedCarsScale

UsedCarsScale <- UsedCarsScale %>% rename(resp=price) %>% relocate(resp)


#Data Separation 

# Load the file from my website
source("https://nmimoto.github.io/R/ML-00.txt")   # load CreateCV()


# Use this function to create CV dataset
CreateCV(Orig, numFolds=5, seed=3231)
my.seed = 3231

#scale
UsedCar.means <- colMeans(UsedCarsScale)
UsedCar.SDs <- apply(UsedCarsScale, 2, sd)
UsedCar6 <- as_tibble(scale(UsedCarsScale))
UsedCar6

Orig <- UsedCar6

#- Check for N/A in data. Remove if there's any.
summary(Orig)
sum(is.na(Orig))
# If there is na in the data, run below
dim(Orig)
Orig <- Orig %>% na.omit()
dim(Orig)

Orig




UsedCars <- as_tibble(UsedCars)
UsedCars



UsedCars2 <- UsedCars %>% rename(resp=price) %>% relocate(resp) %>%
mutate(vehicle_type=as.factor(vehicle_type),
       drivetrain=as.factor(drivetrain),
       transmission=as.factor(transmission),
       engine_block=as.factor(engine_block))
UsedCars2

Orig <- UsedCars2

#- Check for N/A in data. Remove if there's any.
summary(Orig)
sum(is.na(Orig))
# If there is N/A in the data, run below
dim(Orig)
Orig <- Orig %>% na.omit()
dim(Orig)
summary(Orig)

#Initial Graphs for Response Variable
attach(Orig)
plot(resp)
hist(resp)        
hist(resp, breaks = 50, xlim = c(0, 150000))                    
#Fix Plot


#-------------------------------------------------------------------------------
#B. Base Model Fit
#-------------------------------------------------------------------------------
#Regression Model
attach(Orig)
Reg <- lm(resp ~ miles + year + vehicle_type + drivetrain + transmission + engine_size + engine_block, data = Orig)
summary(Reg)

CreateCV(Orig, numFolds=5, seed=7303) #unscaled
my.seed = 7303

Fit01 = lm(resp ~  miles + year + vehicle_type + drivetrain + transmission + engine_size + engine_block, data=Train.set)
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

c(MSE.train, MSE.test)
c(Av.MSE.train, Av.MSE.valid)


#-------------------------------------------------------------------------------
#C. ML Models
#-------------------------------------------------------------------------------
#Poly Regression
dev.off()

deg.poly = 2
MSE.train <- MSE.valid <- matrix(0, 5, 10)

for (k in 1:5) {
  
  Fit01 <- lm(resp ~ poly(miles, deg.poly) + poly(year, deg.poly) + poly(drivetrain, deg.poly) + poly(engine_size, deg.poly) + poly(engine_block, deg.poly), data=CV.train[[k]])
  summary(Fit01)
  
  
  MSE.train[k, deg.poly] <- mean(Fit01$residuals^2)
  
  
  Fit01.pred<- predict(Fit01, newdata=CV.valid[[k]])
  MSE.valid[k, deg.poly] <- mean((CV.valid[[k]]$resp - Fit01.pred)^2)
}

MSE.train
MSE.valid

MSE.train <- MSE.valid <- matrix(0, 5, 10)
for (deg.poly in 1:10) {
  for (k in 1:5) {
    
    Fit01 <- lm(resp ~ poly(miles, deg.poly) + poly(year, deg.poly) + poly(engine_size, deg.poly), data=CV.train[[k]])
    summary(Fit01)
    
    MSE.train[k, deg.poly] <- mean(Fit01$residuals^2)
    
    Fit01.pred<- predict(Fit01, newdata=CV.valid[[k]])
    MSE.valid[k, deg.poly] <- mean((CV.valid[[k]]$resp - Fit01.pred)^2)
  }
}
MSE.train
MSE.valid

Av.MSE.train = apply(MSE.train, 2, mean)
Av.MSE.valid = apply(MSE.valid, 2, mean)

plot(Av.MSE.train, type="o", ylab="MSE")

lines(Av.MSE.valid, type="o", col="red")

legend(7, 240, lty=1, c("Av. Train MSE","Av. Valid MSE"), col=c("black", "red"))

deg.poly = 3
Fit2 <- lm( resp ~ poly(miles, deg.poly) + poly(year, deg.poly) + poly(engine_size, deg.poly), data=CV.train[[k]])
summary(Fit2)

MSE.train <- mean(Fit2$residuals^2)

pred<- predict(Fit2, newdata=Test.set)
MSE.test <- mean((Test.set$resp - pred)^2)

c(MSE.train, MSE.test)

c(Av.MSE.train[4], Av.MSE.valid[4]) 


#-------------------------------------------------------------------------------
#Regression Tree Grow Only 
library(rpart)         # install.packages('rpart', repos='https://cran.case.edu/')
library(rpart.plot)    # install.packages('rpart.plot', repos='https://cran.case.edu/')
tree00<- rpart(resp~ miles + year + vehicle_type + drivetrain + transmission + engine_size + engine_block, data=Train.set)
summary(tree00)

rpart.plot(tree00)     # now you can plot in color

plot(tree00)           # old way of plotting
text(tree00)

library(tree)     # install.packages('tree', repos='https://cran.case.edu/')
tree1 = tree(resp~ miles + year + vehicle_type + drivetrain + transmission + engine_size + engine_block, Train.set)
summary(tree1)
tree1

plot(tree1)
text(tree1, pretty=0, cex=1)

# Check the training fit and test prediction
Train.fitted = predict(tree1, type="vector")
Test.pred    = predict(tree1, Test.set, type="vector")

# Training fit and Test pred plot
plot(Train.fitted, as.matrix(Train.resp), xlab="Fitted", ylab="Actual")
lines(Test.pred, as.matrix(Test.resp), type="p", col="red", pch=19)
abline(0,1, col="red")

GrowOnly <- data.frame(
  tr.RMSE      = caret::RMSE(Train.fitted, as.matrix(Train.resp)),
  tr.Rsquare   = caret::R2(Train.fitted, Train.resp),
  test.RMSE    = caret::RMSE(Test.pred, as.matrix(Test.resp)),
  test.Rsquare = caret::R2(Test.pred, Test.resp)
)
GrowOnly


#-------------------------------------------------------------------------------
#Regression Tree Grow and Prune
set.seed(my.seed)
cv.for.pruning = cv.tree(tree1, FUN=prune.tree, K=5)   #5-fold CV
names(cv.for.pruning)

plot(cv.for.pruning$size, cv.for.pruning$dev, type="b")
plot(cv.for.pruning$k,    cv.for.pruning$dev, type="b")
# size is the number of terminal nodes
# dev is the Av. CV error rate
# k is the pruning parameter (alpha)
cv.for.pruning

# In this case, it's probably better not to prune.  If you want to prune, use below.
pruned2 = prune.tree(tree1, best=8)  # prune to 8-node tree
plot(pruned2)
text(pruned2, pretty=0, cex=1)


# For pruned tree, check the training fit and test prediction
Train.fitted = predict(pruned2, type="vector")
Test.pred    = predict(pruned2, Test.set, type="vector")

# Training fit and Test pred plot
plot(Train.fitted, as.matrix(Train.resp), xlab="Fitted", ylab="Actual")
lines(Test.pred, as.matrix(Test.resp), type="p", col="red", pch=19)
abline(0,1, col="red")


GrowAndPrune <- data.frame(
  tr.RMSE      = caret::RMSE(Train.fitted, as.matrix(Train.resp)),
  tr.Rsquare   = caret::R2(Train.fitted, Train.resp),
  test.RMSE    = caret::RMSE(Test.pred, as.matrix(Test.resp)),
  test.Rsquare = caret::R2(Test.pred, Test.resp)
)
GrowAndPrune #Comparison of the two

GrowOnly

#-------------------------------------------------------------------------------
#Neural Network

UsedCars <- na.omit(UsedCars)  # remove rows with NA

# Randomly select rows to make the data smaller
set.seed(7303)
rowsToKeep = sample(1:nrow(UsedCars), 5000, replace=FALSE)
UsedCars = UsedCars %>% slice(rowsToKeep)
UsedCars    # Now the data has 5,000 row


# Check levels of some variables
table(UsedCars$transmission)   # Automatic, Manual
table(UsedCars$engine_block)   # H, I, V
table(UsedCars$vehicle_type)   # Car, Truck
table(UsedCars$drivetrain)     # 4WD, FWD, RWD


# Select variables to be used in the model
UsedCarsScale = select(UsedCars)
UsedCarsScale <- UsedCars
names(UsedCarsScale) # col names

# Define response
UsedCarsScale <- UsedCarsScale %>% rename(resp=price) %>% relocate(resp)


# Turn some variables into factor, then into dummy variables
UsedCarsScale <- UsedCarsScale %>%
  mutate(transmission=as.factor(transmission)) %>%
  mutate(transmission=ifelse(transmission=="Automatic", 1, 0)) %>%
  mutate(engine_block_H=ifelse(engine_block=="H", 1, 0)) %>%
  mutate(engine_block_I=ifelse(engine_block=="I", 1, 0)) %>%
  mutate(engine_block_V=ifelse(engine_block=="V", 1, 0)) %>%
  select(-engine_block) %>%
  mutate(vehicle_type=as.factor(vehicle_type)) %>% 
  mutate(vehicle_type=ifelse(vehicle_type=="Car", 1, 0)) %>%
  mutate(drivetrain_4WD=ifelse(drivetrain=="4WD", 1, 0)) %>%
  mutate(drivetrain_FWD=ifelse(drivetrain=="FWD", 1, 0)) %>%
  mutate(drivetrain_RWD=ifelse(drivetrain=="RWD", 1, 0)) %>%
  select(-drivetrain)
UsedCarsScale


# Scale columns
UsedCar.means <- colMeans(UsedCarsScale)
UsedCar.SDs <- apply(UsedCarsScale, 2, sd)
UsedCar6 <- as_tibble(scale(UsedCarsScale))
UsedCar6

Orig <- UsedCar6

#- Check for N/A in data. Remove if there's any.
summary(Orig)
sum(is.na(Orig))
# If there is na in the data, run below
dim(Orig)
Orig <- Orig %>% na.omit()
dim(Orig)

Orig

# Data Separation

# Load the file from my website
source("https://nmimoto.github.io/R/ML-00.txt")   # load CreateCV()

# Use this function to create CV dataset
CreateCV(Orig, numFolds=5, seed=7303)
my.seed = 7303


#--------------------------
# Fitting NN

library(neuralnet)            # install.packages('neuralnet', repos='https://cran.case.edu/')
sigmoid <- function(x) 1 / (1 + exp(-x))


layout(matrix(1:6, 2, 3, byrow=TRUE))    # to plot 5 in 1 page
CVFitDiagnosis <- numeric(0)
for (k in 1:5) {
  print(k)
  print(date())
  
  set.seed(my.seed)
  Fit00 = neuralnet::neuralnet(resp ~.,            # <===== Try using different set of columns here
                               CV.train[[k]],
                               hidden=4,             # <===== Try different num of nodes here
                               learningrate=1e-5,    # <===== For numerical problem try changing number here
                               act.fct=sigmoid,
                               stepmax=1e+12,
                               linear.output=FALSE)   # This should be TRUE for regression
  # linear.output FALSE means activation function is applied to output node
  
  # summary(Fit00)
  # plot(Fit00)  # Use only if NN is small enough (hidden <10)
  
  #--- Get training / validation fit
  Train.fitted = predict(Fit00, newdata=CV.train[[k]], type="vector")
  Valid.fitted = predict(Fit00, newdata=CV.valid[[k]], type="vector")
  
  
  #--- Plot Y vs Yhat
  plot( Train.fitted, as.matrix(CV.train[[k]]$resp), xlab="Fitted", ylab="Actual",main=paste("K=",k))
  lines(Valid.fitted, as.matrix(CV.valid[[k]]$resp), type="p", xlab="Fitted", ylab="Actual", col="red", pch=20)
  abline(0,1)
  
  library(caret)            # install.packages("caret")
  CVFitDiagnosis1 <- data.frame(
    tr.RMSE   = caret::RMSE(Train.fitted, as.matrix(CV.train[[k]]$resp)),
    tr.Rsquare  = caret::R2(Train.fitted,           CV.train[[k]]$resp),
    val.RMSE  = caret::RMSE(Valid.fitted, as.matrix(CV.valid[[k]]$resp)),
    val.Rsquare = caret::R2(Valid.fitted,           CV.valid[[k]]$resp)
  )
  CVFitDiagnosis <- rbind(CVFitDiagnosis, CVFitDiagnosis1)
}
layout(1)

CVFitDiagnosis
Av.CVFitDiagnosis = apply(CVFitDiagnosis, 2, mean)
Av.CVFitDiagnosis

# 1 hidden  tr.RMSE     tr.Rsquare  val.RMSE    val.Rsquare 
#           0.8087414   0.3797319   0.7769401   0.4260811 
# 2 hidden  tr.RMSE     tr.Rsquare  val.RMSE    val.Rsquare 
#           0.8055514   0.4005069   0.7774897   0.4353223 
# 3 hidden  tr.RMSE     tr.Rsquare  val.RMSE    val.Rsquare 
#           0.8017892   0.4049473   0.7742704   0.4335367 
# 4 hidden  tr.RMSE     tr.Rsquare  val.RMSE    val.Rsquare 
#           0.7966632   0.4175639   0.7660614   0.4580800 

