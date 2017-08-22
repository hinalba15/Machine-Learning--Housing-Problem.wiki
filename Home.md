Welcome to the Machine-Learning--Housing-Problem wiki!
1.Problem Statement:
Ask a home buyer to describe their dream house, and they probably won't begin with the height of the basement ceiling or the proximity to an east-west railroad. But this playground competition's dataset proves that much more influences price negotiations than the number of bedrooms or a white-picket fence.

With 79 explanatory variables describing (almost) every aspect of residential homes in Ames, Iowa, this competition challenges you to predict the final price of each home.

As this is my second Kaggle competition participation I used advanced Regression Method : Random Forest Technique and Gradian Boosting Method .

2. Data Import 
Kaggle.com gives two data set Train Data & Test Data

setwd("***********\\Kaggle")
train<- read.csv("train.csv")
test <- read.csv("test.csv")
3. Data Treatment
View data and combine Train & Test Data for data treatment After that i remove some column and did missing value treatment.
#summarized Data
colSums(is.na(train))
colSums(is.na(test))
summary(train)

# Delet column which contain either over 70% missiong value or cantain same value 
train <- train[,-c(1,6,7,10,13,59,74,75,76)]
test <- test[,-c(1,6,7,10,13,59,74,75,76)]

# Combined train and test data
combined =  bind_rows(train, test)
colSums(is.na(combined))
colnames(combined) 

#  missing value treatment
imputedFrontage <- combined %>%
  group_by(LotConfig) %>%
  summarize(medianFront = median(na.omit(LotFrontage)))
combined <- combined %>%
  left_join(imputedFrontage, by = c("LotConfig")) %>%
  mutate(LotFrontage = ifelse(is.na(LotFrontage), medianFront, LotFrontage)) %>%
  select(-medianFront)
combined$LotFrontage<- ifelse(is.na(combined$LotFrontage),69,combined$LotFrontage)
combined$MSZoning <- ifelse(is.na(combined$MSZoning), "RL", combined$MSZoning)
combined$Exterior1st <- ifelse(is.na(combined$Exterior1st), "VinylSd", combined$Exterior1st)
combined$Exterior2nd <- ifelse(is.na(combined$Exterior2nd), "VinylSd", combined$Exterior2nd)
combined$MasVnrType <- ifelse(is.na(combined$MasVnrType), "None", combined$MasVnrType)
combined$MasVnrArea <- ifelse(is.na(combined$MasVnrArea), 0, combined$MasVnrArea)
combined$BsmtQual <- ifelse(is.na(combined$BsmtQual), "None", combined$BsmtQual)
combined$BsmtCond <- ifelse(is.na(combined$BsmtCond), "None", combined$BsmtCond)
combined$BsmtExposure <- ifelse(is.na(combined$BsmtExposure), "None", combined$BsmtExposure)
combined$BsmtFinType1 <- ifelse(is.na(combined$BsmtFinType1), "None", combined$BsmtFinType1)
combined$BsmtFinSF1 <- ifelse(is.na(combined$BsmtFinSF1), 0, combined$BsmtFinSF1)
combined$BsmtFinType2 <- ifelse(is.na(combined$BsmtFinType2), "None", combined$BsmtFinType2)
combined$BsmtFinSF2 <- ifelse(is.na(combined$BsmtFinSF2), 0, combined$BsmtFinSF2)
combined$BsmtUnfSF <- ifelse(is.na(combined$BsmtUnfSF), 0, combined$BsmtUnfSF)
combined$TotalBsmtSF <- ifelse(is.na(combined$TotalBsmtSF), 0, combined$TotalBsmtSF)
combined$BsmtFullBath <- ifelse(is.na(combined$BsmtFullBath), 0, combined$BsmtFullBath)
combined$BsmtHalfBath <- ifelse(is.na(combined$BsmtHalfBath), 0, combined$BsmtHalfBath)
combined$Electrical <- ifelse(is.na(combined$Electrical), "FuseA", combined$Electrical)
combined$KitchenQual <- ifelse(is.na(combined$KitchenQual), "TA", combined$KitchenQual)
combined$Functional <- ifelse(is.na(combined$Functional), "Typ", combined$Functional)
combined$GarageType <- ifelse(is.na(combined$GarageType), "None", combined$GarageType)
combined$GarageYrBlt <- ifelse(is.na(combined$GarageYrBlt), 0, combined$GarageYrBlt)
combined$GarageFinish <- ifelse(is.na(combined$GarageFinish), "None", combined$GarageFinish)
combined$GarageCars <- ifelse(is.na(combined$GarageCars), 0, combined$GarageCars)
combined$GarageArea <- ifelse(is.na(combined$GarageArea), 0, combined$GarageArea)
combined$GarageQual <- ifelse(is.na(combined$GarageQual), "None", combined$GarageQual)
combined$GarageCond <- ifelse(is.na(combined$GarageCond), "None", combined$GarageCond)
combined$SaleType <- ifelse(is.na(combined$SaleType), "WD", combined$SaleType)
combined$Neighborhood_Dummy<-ifelse(is.na(combined$Neighborhood_Dummy),"Mitchel",combined$Neighborhood_Dummy)
colSums(is.na(combined))
summary(combined)

# bivariate analysis

library(ggplot2)
ggplot(data=train) + geom_point(mapping = aes(x = YearRemodAdd, y = SalePrice, color = Neighborhood_Dummy))
ggplot(data=train) + geom_point(mapping = aes(x = TotalBsmtSF, y = SalePrice, color = Neighborhood_Dummy))
plot(train$SalePrice~ train$MSZoning, col='blue', main = "price by MSZoning", xlab='MSZoning', ylab = 'price')
ggplot(data=train) + geom_point(mapping = aes(x= YearRemodAdd, y = SalePrice, color = Neighborhood_Dummy))
plot(train$SalePrice ~ train$OverallQual, col = 'green', main = "Price by OverallQual", xlab='OverallQual', ylab='Price')

#finding correlation
correlation1<- cor(combined,combined)
write.csv(correlation1,"correlation1.csv")


4. Model Building 
For the model building i used Random Forest Technique and Gradian Boosting Method.
# divide data into train and test data set
train1 <- combined[1:1460,]
test1 <- combined[1461:2919,]

library('Boruta')
set.seed(1113)
#Finding important variable through Boruta function 
bor<- Boruta(SalePrice ~  MSSubClass +  MSZoning + LotFrontage
             + LotArea + LotShape + LandContour + LotConfig
             +LandSlope + Condition1 + Condition2 +  BldgType
             +HouseStyle + OverallQual +  OverallCond + YearBuilt
             +YearRemodAdd + RoofStyle + RoofMatl +  Exterior1st
             +Exterior2nd + MasVnrArea + ExterQual
             +ExterCond + Foundation +  BsmtFinSF1
             + BsmtFinSF2 + BsmtUnfSF + TotalBsmtSF 
             +Heating + HeatingQC+ CentralAir  + X1stFlrSF + X2ndFlrSF       
             +LowQualFinSF + GrLivArea +  BsmtFullBath + BsmtHalfBath
             +FullBath + HalfBath + BedroomAbvGr + KitchenAbvGr +KitchenQual
             + TotRmsAbvGrd + Functional + Fireplaces + GarageYrBlt 
             + GarageCars + GarageArea +PavedDrive + WoodDeckSF
             + OpenPorchSF +  EnclosedPorch + X3SsnPorch
             + ScreenPorch + PoolArea + MiscVal 
             +  MoSold + YrSold +  SaleType + SaleCondition, data=train1, doTrace=2)

plot(bor)
attStats(bor)
trainBoruta <- getSelectedAttributes(bor)
# Random Forest Technique
library('randomForest')
install.packages
set.seed(12345)
colSums(is.na(train1))
rf_model <- randomForest(SalePrice ~ MSSubClass + LotFrontage
                         + LotArea + LotShape + LandContour
                         +LandSlope + Condition1  +  BldgType
                         +HouseStyle + OverallQual +  OverallCond + YearBuilt
                         +YearRemodAdd + RoofStyle + RoofMatl +  Exterior1st
                         +Exterior2nd + MasVnrArea + ExterQual
                         +ExterCond + Foundation +  BsmtFinSF1
                         + BsmtFinSF2 + BsmtUnfSF + TotalBsmtSF 
                         + HeatingQC+ CentralAir  + X1stFlrSF + X2ndFlrSF       
                         + GrLivArea +  BsmtFullBath 
                         +FullBath + HalfBath + BedroomAbvGr + KitchenAbvGr +KitchenQual
                         + TotRmsAbvGrd  + Fireplaces + GarageYrBlt 
                         + GarageCars + GarageArea +PavedDrive + WoodDeckSF
                         + OpenPorchSF +  EnclosedPorch 
                         + ScreenPorch ,data = train1, method="class")
rf_model


varImpPlot(rf_model, main="rf_model")
prediction_1<-predict(rf_model, test1 ,type = "response")
prediction_1
submit_1 <- data.frame(PassengerId = test1$Id,SalePrice = prediction_1)
write.csv(prediction_1, file = "HousingPrice_rm1.csv", row.names = FALSE)
#GRADIENT BOOSTING MACHINE MODEL
install.packages('gbm')
library(gbm)
gbm_model <- gbm(SalePrice ~  MSSubClass +  MSZoning + LotFrontage
                 + LotArea + LotShape + LandContour + LotConfig
                 +LandSlope + Condition1 + Condition2 +  BldgType
                 +HouseStyle + OverallQual +  OverallCond + YearBuilt
                 +YearRemodAdd + RoofStyle + RoofMatl +  Exterior1st
                 +Exterior2nd + MasVnrArea + ExterQual
                 +ExterCond + Foundation +  BsmtFinSF1
                 + BsmtFinSF2 + BsmtUnfSF + TotalBsmtSF 
                 +Heating + HeatingQC+ CentralAir  + X1stFlrSF + X2ndFlrSF       
                 +LowQualFinSF + GrLivArea +  BsmtFullBath + BsmtHalfBath
                 +FullBath + HalfBath + BedroomAbvGr + KitchenAbvGr +KitchenQual
                 + TotRmsAbvGrd + Functional + Fireplaces + GarageYrBlt 
                 + GarageCars + GarageArea +PavedDrive + WoodDeckSF
                 + OpenPorchSF +  EnclosedPorch + X3SsnPorch
                 + ScreenPorch + PoolArea + MiscVal 
                 +  MoSold + YrSold +  SaleType + SaleCondition
                   , data =train1,
                 shrinkage = 0.05,
                 interaction.depth = 5,
                 bag.fraction = 0.66,
                 n.minobsinnode = 1,
                 cv.folds = 100,
                 keep.data = F,
                 verbose = F,
                 n.trees = 300)

gbm.perf(gbm_model)
gbm_model

predict <- predict(gbm_model, test1, n.trees=300)
predict

submit_1 <- data.frame(PassengerId = test$PassengerId, Survived = prediction4)
write.csv(predict, file = "housing_predict.csv", row.names = FALSE)
# Save the solution to a dataframe with two columns: PassengerId and Survived (prediction)
solution <- data.frame(Id = test1$Id, SalePrice = predict)

# Write the solution to file
write.csv(solution, file = 'housesubmission.csv', row.names = F)
